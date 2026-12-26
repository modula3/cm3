(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: LoopholeExpr.m3                                           *)
(* Last Modified On Tue May 23 15:33:47 PDT 1995 By kalsow     *)
(*      Modified On Sun Dec 23 08:07:22 1990 By muller         *)

MODULE LoopholeExpr;

IMPORT M3Buf, Expr, ExprRep, Type, Error, OpenArrayType;
IMPORT M3, M3RT, Target, TInt, Fmt;
IMPORT CaptureAnalysis, Module;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType;

TYPE
  Kind = {
    Noop,    (* code generator cannot tell the difference *)
    D_to_A,  (* designator -> open array *)
    S_to_A,  (* structure -> open array *)
    V_to_A,  (* value -> open array *)
    D_to_S,  (* designator -> structure *)
    S_to_S,  (* structure -> structure *)
    V_to_S,  (* value -> structure *)
    D_to_V,  (* designator -> value *)
    S_to_V,  (* structure -> value *)
    V_to_V   (* value -> value *)
  };

TYPE
  P = Expr.T BRANDED "LoopholeExpr" OBJECT
        kind    : Kind;
        expr    : Expr.T;
        tipe    : Type.T;
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := RepTypeOf;
        check        := Check;
        need_addr    := NeedsAddress;
        evaluate     := Fold;
        isEqual      := EqCheck;
        getBounds    := Bounder;
        isWritable   := IsWritable;
        isDesignator := IsDesignator;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := GenFPLiteral;
        note_write   := NoteWrites;
        exprAlign    := LoopholeExprAlign;
        capture      := Capture;
        captureLV    := CaptureLV;
        compile           := CompileWide;
        compileLV := CompileLV;
        bitLoc            := BitLoc;
      END;

(*EXPORTED:*)
PROCEDURE New (a: Expr.T;  t: Type.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.origin    := a.origin;
    p.expr      := a;
    p.tipe      := t;
    p.type      := t;
    p.repType   := Type.StripPacked(t);
    RETURN p;
  END New;

(*EXPORTED:*)
PROCEDURE Operand (e: Expr.T): Expr.T =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN NIL;
    | P(p) => RETURN p.expr;
    ELSE      RETURN e;
    END;
  END Operand;

(* Dynamically dispatched-to: *)
PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR
    src, dest, elt: Type.T;  sz0, sz1: INTEGER;
    open_array_out, desig_in, struct_in, struct_out: BOOLEAN;
    align_in, align_out: INTEGER;
    dest_info, src_info, elt_info: Type.Info;
  BEGIN
    Expr.TypeCheck (p.expr, cs);
    p.tipe := Type.CheckInfo (p.tipe, dest_info);

    src        := Type.CheckInfo (Expr.TypeOf (p.expr), src_info);
    dest       := p.tipe;
    (* the module now sees a value of src as a dest (O25) *)
    Module.NotePun (src);
    Module.NotePun (dest);
    desig_in   := Expr.IsDesignator (p.expr);
    struct_in  := Type.IsStructured (src);
    struct_out := Type.IsStructured (dest);
    open_array_out  := OpenArrayType.Split (dest, elt);
    align_in   := src_info.alignment;
    align_out  := dest_info.alignment;

    (* check to see that the value is legal *)
    IF (src_info.class = Type.Class.OpenArray) THEN
      Error.Msg
        ("LOOPHOLE: first argument cannot be an open array (2.7).");
    END;
    sz0 := src_info.size;

    (* check to see that the destination type is legal *)
    IF open_array_out THEN
      (* open array type *)
      elt := Type.CheckInfo (elt, elt_info);
      IF (elt_info.class = Type.Class.OpenArray) THEN
        Error.Msg
          ("Cannot LOOPHOLE to a multidimensional open array type (2.7).");
      END;
      sz1 := elt_info.size;
      IF (sz1 <= 0) OR ((sz0 MOD sz1) # 0) THEN
        Error.Msg
          ("LOOPHOLE: expression's size ("
            & Fmt.Int (sz0) & ") is not a multiple of open array type's ("
            & Fmt.Int (sz1) & ") (2.7).");
      END;
      align_out := elt_info.alignment;
    ELSE
      (* fixed size type *)
      sz1 := dest_info.size;
      IF (sz0 # sz1) THEN
        Error.Msg
          ("LOOPHOLE: expression's size ("
            & Fmt.Int (sz0) & ") differs from type's ("
            & Fmt.Int (sz1) & ") (2.7).");
      END;
    END;

    (* check for alignment problems *)
    IF (align_in < align_out) OR (align_in MOD align_out # 0) THEN
      Error.Warn(1,"LOOPHOLE: expression's alignment may differ from type's");
    END;

    (* classify the type of LOOPHOLE operation *)

    IF open_array_out THEN
      IF desig_in THEN
        p.kind := Kind.D_to_A;
      ELSIF struct_in THEN
        p.kind := Kind.S_to_A;
      ELSE
        p.kind := Kind.V_to_A;
      END;
    ELSIF (src_info.stk_type = dest_info.stk_type)
      AND (struct_in = struct_out) THEN
      (* A structure and a scalar are never the same to the code generator,
         whatever their stack types: a structure is on the stack as its
         address, so with an address-like scalar (ADDRESS, a reference, a
         procedure) both are Addr, and taking the one for the other gave a
         record's address for its bits, and a pointer's target for its
         bits. *)
      p.kind := Kind.Noop;
    ELSIF struct_out THEN
      IF desig_in THEN
        p.kind := Kind.D_to_S;
      ELSIF struct_in THEN
        p.kind := Kind.S_to_S;
      ELSE
        p.kind := Kind.V_to_S;
      END;
    ELSIF struct_in THEN
      p.kind := Kind.S_to_V;
    ELSIF desig_in THEN
      p.kind := Kind.D_to_V;
    ELSE
      p.kind := Kind.V_to_V;
    END;

    IF (p.kind = Kind.D_to_A) OR (p.kind = Kind.D_to_S) THEN
      (* we're going to take the address of this value *)
      Expr.NeedsAddress (p.expr);
    END;
  END Check;

(* Dynamically dispatched-to: *)
PROCEDURE EqCheck (a: P;  e: Expr.T;  x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(b) => RETURN Type.IsEqual (a.tipe, b.tipe, x)
                 AND Expr.IsEqual (a.expr, b.expr, x);
    ELSE      RETURN FALSE;
    END;
  END EqCheck;

(* Dynamically dispatched-to: *)
PROCEDURE NeedsAddress (p: P) =
  BEGIN
    CASE p.kind OF
    | Kind.Noop,
      Kind.D_to_S,
      Kind.S_to_S,
      Kind.D_to_V,
      Kind.S_to_V,
      Kind.V_to_V =>
        Expr.NeedsAddress (p.expr);

    | Kind.D_to_A,
      Kind.S_to_A,
      Kind.V_to_A,
      Kind.V_to_S =>
        (* ok, because we build a temporary *)
    END;
  END NeedsAddress;

(* Dynamically dispatched-to: *)
PROCEDURE LoopholeExprAlign (p: P): Type.BitAlignT =
  VAR type: Type.T;
  VAR typeInfo: Type.Info; 
  BEGIN
    type := Type.StripPacked (p.tipe);
    type := Type.CheckInfo (type, typeInfo);
    RETURN typeInfo.alignment;
  END LoopholeExprAlign;

(* Dynamically dispatched-to: *)
PROCEDURE Fold (p: P): Expr.T =
  VAR e: Expr.T;
  BEGIN
    e := Expr.ConstValue (p.expr);
    IF (e = NIL) THEN RETURN NIL END;
    p.expr := e;
    RETURN p;
  END Fold;

(* Dynamically dispatched-to: *)
PROCEDURE Bounder (p: P;  VAR min, max: Target.Int) =
  VAR min1, max1: Target.Int;
  BEGIN
    Expr.GetBounds (p.expr, min, max);
    EVAL Type.GetBounds (p.tipe, min1, max1);
    IF TInt.LT (min, min1) THEN min := min1 END;
    IF TInt.LT (max1, max) THEN max := max1 END;
  END Bounder;

(* EXPORTED: *)
PROCEDURE RepType (a: Expr.T;  t: Type.T): Type.T =
  VAR u, s: Type.T;  u_info, s_info: Type.Info;
  BEGIN
    TYPECASE a OF
    | NULL =>
    | P(p) => a := p.expr;
    ELSE
    END;
    s := Type.StripPacked (t);
    (* Until a is checked whether it is a designator is not known; the
       LOOPHOLE's check computes its representation again. *)
    IF a # NIL AND a.checked AND Expr.IsDesignator (a) THEN
      u := Expr.RepTypeOf (a);
      IF u # NIL THEN
        EVAL Type.CheckInfo (u, u_info);
        EVAL Type.CheckInfo (s, s_info);
        IF u_info.size < s_info.size THEN RETURN t END;
      END;
    END;
    RETURN s;
  END RepType;

(* Dynamically dispatched-to: *)
PROCEDURE RepTypeOf (p: P): Type.T =
  BEGIN
    RETURN RepType (p.expr, p.tipe);
  END RepTypeOf;

(* Dynamically dispatched-to: *)
PROCEDURE IsDesignator (p: P;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsDesignator (p.expr);
  END IsDesignator;

(* Dynamically dispatched-to: *)
PROCEDURE IsWritable (p: P;  lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsWritable (p.expr, lhs);
  END IsWritable;

(* Dynamically dispatched-to: *)
PROCEDURE GenFPLiteral (p: P;  buf: M3Buf.T) =
  BEGIN
    Expr.GenFPLiteral (p.expr, buf);
  END GenFPLiteral;

(* Dynamically dispatched-to: *)
PROCEDURE NoteWrites (p: P) =
  BEGIN
    Expr.NoteWrite (p.expr);
  END NoteWrites;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (p.expr, ca);
  END Capture;

(* LOOPHOLE of a designator is a designator: a store through it stores
   into its operand. *)
PROCEDURE CaptureLV (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.CaptureLV (p.expr, ca);
  END CaptureLV;

(* MSIR: rvalue LOOPHOLE *)
PROCEDURE BitLoc (p: P;  VAR loc: MSIRBitLoc.T): BOOLEAN =
(* bitLoc: a LOOPHOLE of a designator that has no byte address (a
   sub-byte field or element) is the same bits seen as p.tipe.  Without
   this, a WITH alias or an assignment through the LOOPHOLE worked on a
   copy, and the write was lost. *)
  VAR info: Type.Info;
  BEGIN
    IF NOT Expr.BitLoc (p.expr, loc) THEN RETURN FALSE END;
    EVAL Type.CheckInfo (p.tipe, info);
    IF info.size # loc.width THEN
      MSIRBuilder.Abandon ("LOOPHOLE of a packed designator: size differs");
      RETURN FALSE;
    END;
    loc.type := p.tipe;
    RETURN TRUE;
  END BitLoc;

PROCEDURE CompileWide (p: P): MSIR.Value =
  (* An ordinal LOOPHOLE yields its value at the destination's compute width
     (MSIRType.ComputeType), as every other ordinal expression does: the
     bits are taken at the destination's storage width (Translate, which
     fixes the signedness) and then extended.  Loading a designator at its
     own width gave LOOPHOLE (cstr^, CHAR) an 8-bit value that a comparison
     with '\000' (machine width) rejected (B37). *)
  VAR v := Compile (p);  st, zt, vt: MSIR.T;  blk: MSIR.Block;
  BEGIN
    IF v = NIL OR NOT Type.IsOrdinal (p.tipe) THEN RETURN v END;
    st := MSIRType.Translate (p.tipe);
    zt := MSIRType.ComputeType (p.tipe);
    vt := MSIR.ValueType (v);
    IF st = NIL OR zt = NIL OR MSIR.Equal (vt, zt) THEN RETURN v END;
    IF MSIR.Kind (st) = MSIR.TypeKind.Enum THEN
      st := MSIR.TW (MSIR.BitWidth (st));
    END;
    IF MSIR.Kind (st) < MSIR.TypeKind.I1 OR MSIR.Kind (st) > MSIR.TypeKind.W64
       OR MSIR.Kind (vt) < MSIR.TypeKind.I1 OR MSIR.Kind (vt) > MSIR.TypeKind.W64
       OR MSIR.BitWidth (vt) # MSIR.BitWidth (st) THEN
      RETURN v;
    END;
    blk := MSIRBuilder.CurrentBlock ();
    (* By kind, not by MSIR.Equal, which takes integers of one width to be
       the same whatever their sign: the bits of a BITS 8 FOR [-128 .. 127]
       taken as a BITS 8 FOR [0 .. 255] were left typed as the first, and
       extended as it is, so -2 stayed -2 and was not 254 (p403). *)
    IF MSIR.Kind (vt) # MSIR.Kind (st) THEN v := MSIR.RetypeValue (v, st) END;
    RETURN MSIRBuilder.CoerceToMSIR (blk, v, zt);
  END CompileWide;

PROCEDURE StructBits (p: P;  dstT: MSIR.T): MSIR.Value =
(* p.expr is a structure and dstT a scalar type of its size: the
   structure's bits as a dstT, loaded from where it is, or from a
   temporary if it has no address. *)
  VAR blk: MSIR.Block;  addr, v, slot: MSIR.Value;
  BEGIN
    IF dstT = NIL THEN RETURN NIL END;
    IF Expr.IsDesignator (p.expr) THEN
      addr := Expr.CompileLValue (p.expr);
      IF addr = NIL THEN RETURN NIL END;
      (* the operand's checks or calls may have moved emission on *)
      blk := MSIRBuilder.CurrentBlock ();
      RETURN MSIR.BuildLoad (blk, "", dstT,
                             MSIR.RetypeValue (addr, MSIR.TPtr (dstT)));
    END;
    v := Expr.Compile (p.expr);
    IF v = NIL THEN RETURN NIL END;
    blk  := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (blk, "", MSIR.ValueType (v));
    MSIR.BuildStore (blk, v, slot);
    RETURN MSIR.BuildLoad (blk, "", dstT,
                           MSIR.RetypeValue (slot, MSIR.TPtr (dstT)));
  END StructBits;

(* The value v of p.expr at its type's storage width, to be stored in a
   temporary and seen as another type, as CG stores it there (Prep, at
   the source's size): an ordinal comes at its computation width
   (MSIRType.ComputeType), and stored at that width its bytes are not the
   source's on a big-endian target, where its high-order bytes come first.
   Swap.FindByteOrder's LOOPHOLE of an Int32 to a record of four bytes saw
   the zero high half of a 64-bit word on S390X_LINUX. *)
PROCEDURE SourceValue (p: P;  v: MSIR.Value): MSIR.Value =
  VAR srcT := MSIRType.Translate (Expr.TypeOf (p.expr));
  BEGIN
    IF v = NIL OR srcT = NIL THEN RETURN v END;
    RETURN MSIRBuilder.FitToSlot (MSIRBuilder.CurrentBlock (), v, srcT);
  END SourceValue;

PROCEDURE Compile (p: P): MSIR.Value =
  VAR dstT := MSIRType.Translate (p.tipe);
      blk  : MSIR.Block;
  BEGIN
    CASE p.kind OF
    | Kind.Noop =>
        (* Same stk_type — retag value with destination MSIR type.
           For scalar types (iN, ptr, float) RetypeValue is safe because
           the LLVM IR type is the same bit pattern.  For struct/array types
           the LLVM struct types may differ (e.g. { i32,i32 } vs { [8xi8] }),
           so RetypeValue would produce a name collision; use an alloca-based
           reinterpretation instead. *)
        blk := MSIRBuilder.CurrentBlock ();
        IF dstT # NIL AND
           (MSIR.Kind (dstT) = MSIR.TypeKind.Struct OR
            MSIR.Kind (dstT) = MSIR.TypeKind.FixedArray) THEN
          IF Expr.IsDesignator (p.expr) THEN
            VAR addr := Expr.CompileLValue (p.expr); BEGIN
              IF addr = NIL THEN RETURN NIL END;
              blk := MSIRBuilder.CurrentBlock ();  (* re-fetch after potential invoke *)
              VAR typedAddr := MSIR.RetypeValue (addr, MSIR.TPtr (dstT)); BEGIN
                RETURN MSIR.BuildLoad (blk, "", dstT, typedAddr);
              END;
            END;
          ELSE
            VAR v := Expr.Compile (p.expr); BEGIN
              IF v = NIL THEN RETURN NIL END;
              (* Re-fetch current block: an invoke inside p.expr may have moved us
                 to a new basic block; blk from before Compile is stale. *)
              blk := MSIRBuilder.CurrentBlock ();
              VAR srcT := MSIR.ValueType (v);
                  slot := MSIR.BuildAlloca (blk, "", srcT);
              BEGIN
                MSIR.BuildStore (blk, v, slot);
                VAR dstSlot := MSIR.RetypeValue (slot, MSIR.TPtr (dstT)); BEGIN
                  RETURN MSIR.BuildLoad (blk, "", dstT, dstSlot);
                END;
              END;
            END;
          END;
        ELSIF Type.IsStructured (Expr.TypeOf (p.expr)) THEN
          (* A structure seen as a scalar of its size (a one-word record as
             an ADDRESS): CG holds both as addresses, so this is its Noop,
             and it yields the structure's address.  The value is the
             structure's bits. *)
          RETURN StructBits (p, dstT);
        ELSE
          VAR v := Expr.Compile (p.expr); BEGIN
            IF v = NIL THEN RETURN NIL END;
            (* RetypeValue is only valid when the LLVM IR type is unchanged.
               If Variable.Load widened the value (e.g. i8→i64), RetypeValue
               would mislabel the i64 SSA name with the narrow type → LLVM
               error.
               Apply Trunc/ZExt first when bit widths differ. *)
            blk := MSIRBuilder.CurrentBlock ();
            VAR srcT := MSIR.ValueType (v);
                srcW := MSIR.BitWidth (srcT);
                dstW := MSIR.BitWidth (dstT);
            BEGIN
              IF srcW > 0 AND dstW > 0 AND srcW # dstW THEN
                IF srcW > dstW
                  THEN RETURN MSIR.BuildINarrow (blk, "", v, dstT)
                  ELSE RETURN MSIR.BuildZExt  (blk, "", v, dstT)
                END;
              END;
              RETURN MSIR.RetypeValue (v, dstT);
            END;
          END;
        END;
    | Kind.D_to_V =>
        (* Designator reinterpreted as scalar.
           Load with the pointer's element type (srcT) then convert to dstT.
           This keeps MSIR type-consistent.  If srcT is a struct/array that
           cannot be represented as a register value, fall back to a direct
           load of dstT (memory reinterpretation; MSIR verify may flag it). *)
        VAR addr := Expr.CompileLValue (p.expr); BEGIN
          IF addr = NIL THEN RETURN NIL END;
          blk := MSIRBuilder.CurrentBlock ();
          VAR srcT := MSIR.EltType (MSIR.ValueType (addr));
              srcK : MSIR.TypeKind;
          BEGIN
            IF srcT # NIL THEN srcK := MSIR.Kind (srcT) END;
            IF srcT = NIL
               OR srcK = MSIR.TypeKind.Void
               OR srcK = MSIR.TypeKind.Struct
               OR srcK = MSIR.TypeKind.FixedArray
               OR srcK = MSIR.TypeKind.OpenArray THEN
              (* Non-scalar source: reinterpret the memory as dstT.  Retype the
                 pointer to ptr(dstT) so the load's pointee type matches its
                 result type (else the MSIR verifier flags "load result type
                 does not match pointer element type").  e.g. RealFloat.NextAfter
                 RETURN LOOPHOLE(xx, REAL) where xx is the IEEE bitfield record. *)
              RETURN MSIR.BuildLoad (blk, "", dstT,
                                     MSIR.RetypeValue (addr, MSIR.TPtr (dstT)));
            END;
            VAR v := MSIR.BuildLoad (blk, "", srcT, addr); BEGIN
              IF MSIR.Equal (srcT, dstT) THEN RETURN v END;
              RETURN MSIR.BuildConvert (blk, "", v, dstT);
            END;
          END;
        END;
    | Kind.S_to_V =>
        RETURN StructBits (p, dstT);
    | Kind.V_to_V =>
        (* Different stk_types, same size: emit ptrtoint/inttoptr/bitcast. *)
        VAR v := Expr.Compile (p.expr); BEGIN
          IF v = NIL THEN RETURN NIL END;
          blk := MSIRBuilder.CurrentBlock ();
          RETURN MSIR.BuildConvert (blk, "", v, dstT);
        END;
    | Kind.D_to_S =>
        (* Designator reinterpreted as struct: load dstT from address.
           Retype addr to ptr(dstT) so the verifier sees a matching element type. *)
        IF dstT = NIL THEN
          MSIRBuilder.Abandon ("LOOPHOLE D_to_S: dest type not translatable in MSIR");
          RETURN NIL;
        END;
        VAR addr := Expr.CompileLValue (p.expr); BEGIN
          IF addr = NIL THEN RETURN NIL END;
          blk := MSIRBuilder.CurrentBlock ();
          VAR typedAddr := MSIR.RetypeValue (addr, MSIR.TPtr (dstT)); BEGIN
            RETURN MSIR.BuildLoad (blk, "", dstT, typedAddr);
          END;
        END;
    | Kind.S_to_S =>
        (* Struct rvalue reinterpreted as different struct: get address, load dstT.
           Retype addr to ptr(dstT) so the verifier sees a matching element type. *)
        IF dstT = NIL THEN
          MSIRBuilder.Abandon ("LOOPHOLE S_to_S: dest type not translatable in MSIR");
          RETURN NIL;
        END;
        VAR addr := Expr.CompileLValue (p.expr); BEGIN
          IF addr = NIL THEN RETURN NIL END;
          blk := MSIRBuilder.CurrentBlock ();
          VAR typedAddr := MSIR.RetypeValue (addr, MSIR.TPtr (dstT)); BEGIN
            RETURN MSIR.BuildLoad (blk, "", dstT, typedAddr);
          END;
        END;
    | Kind.V_to_S =>
        (* Scalar value reinterpreted as struct: store to a srcT alloca,
           then load dstT from the same memory (bit-cast via stack slot). *)
        IF dstT = NIL THEN
          MSIRBuilder.Abandon ("LOOPHOLE V_to_S: dest type not translatable in MSIR");
          RETURN NIL;
        END;
        VAR v := SourceValue (p, Expr.Compile (p.expr)); BEGIN
          IF v = NIL THEN RETURN NIL END;
          blk := MSIRBuilder.CurrentBlock ();
          VAR srcT := MSIR.ValueType (v);
              slot := MSIR.BuildAlloca (blk, "", srcT);
          BEGIN
            MSIR.BuildStore (blk, v, slot);
            VAR dstSlot := MSIR.RetypeValue (slot, MSIR.TPtr (dstT)); BEGIN
              RETURN MSIR.BuildLoad (blk, "", dstT, dstSlot);
            END;
          END;
        END;
    | Kind.D_to_A, Kind.S_to_A, Kind.V_to_A =>
        (* As an open array value: the dope CompileLV builds over the
           operand's storage. *)
        VAR cont: MSIR.Value;  dope := CompileLV (p, cont);
        BEGIN
          IF dope = NIL THEN RETURN NIL END;
          RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "",
                                 MSIR.EltType (MSIR.ValueType (dope)), dope);
        END;
    ELSE
        MSIRBuilder.Abandon ("LOOPHOLE: unhandled kind in MSIR");
        RETURN NIL;
    END;
  END Compile;

(* MSIR: lvalue LOOPHOLE — the inner designator through a different type *)
PROCEDURE CompileLV (p: P;  VAR container: MSIR.Value): MSIR.Value =
  VAR
    blk   : MSIR.Block;
    src   : Type.T;
    elt   : Type.T;
    src_info, elt_info: Type.Info;
    eltMsirT : MSIR.T;
    elemPtr, dopeA: MSIR.Value;
    shapeB   : INTEGER;
    intT  : MSIR.T;
    count : INTEGER;
  BEGIN
    CASE p.kind OF
    | Kind.Noop,
      Kind.D_to_S, Kind.S_to_S,
      Kind.D_to_V, Kind.S_to_V, Kind.V_to_V =>
        (* LOOPHOLE(e, T) as an lvalue has type T, so the address it yields must
           have pointee type T — e.g. subscripting LOOPHOLE(t, ARRAY OF Int32)
           must see [N x i32], not t's own storage type ([M x i8] when t is a
           packed byte array).  The source lvalue is typed for e, so retype it
           to ptr(T).  Compile already does this on the load path (D_to_S /
           S_to_S); CompileLV must match or packed/reinterpreted subscripts
           abandon in SubscriptExpr.  For a scalar T where the source pointee
           already matches, RetypeValue is a harmless relabel.  Only pointer
           addresses are retyped; a GcSlot source keeps its slot (a loophole
           preserving ref-ness). *)
        VAR addr := Expr.HeapLValue (p.expr, container);
            dstT := MSIRType.Translate (p.tipe);
        BEGIN
          IF addr = NIL THEN RETURN NIL END;
          IF dstT # NIL
             AND MSIR.Kind (MSIR.ValueType (addr)) = MSIR.TypeKind.Ptr THEN
            RETURN MSIR.RetypeValue (addr, MSIR.TPtr (dstT));
          END;
          RETURN addr;
        END;
    | Kind.D_to_A, Kind.S_to_A, Kind.V_to_A =>
        (* Build an open-array dope vector on the MSIR stack:
           { elemPtr, count } where count = src_size / elt_size. *)
        src := Type.CheckInfo (Expr.TypeOf (p.expr), src_info);
        elt := OpenArrayType.NonopenEltType (p.tipe);
        elt := Type.CheckInfo (elt, elt_info);
        IF elt_info.size <= 0 OR src_info.size MOD elt_info.size # 0 THEN
          MSIRBuilder.Abandon ("LOOPHOLE to open array: non-integer count");
          RETURN NIL;
        END;
        count    := src_info.size DIV elt_info.size;
        eltMsirT := MSIRType.Translate (elt);
        IF eltMsirT = NIL THEN
          MSIRBuilder.Abandon ("LOOPHOLE to open array: unsupported element type");
          RETURN NIL;
        END;
        shapeB  := M3RT.OA_sizes DIV Target.Byte;
        intT := MSIR.TI (Target.Integer.size);
        blk  := MSIRBuilder.CurrentBlock ();
        IF p.kind = Kind.D_to_A THEN
          elemPtr := Expr.HeapLValue (p.expr, container);
        ELSE
          (* S_to_A / V_to_A: spill the value into a temp to obtain an address. *)
          VAR srcMsirT := MSIRType.Translate (src);
              slot     : MSIR.Value;
              v        : MSIR.Value;
          BEGIN
            IF srcMsirT = NIL THEN
              MSIRBuilder.Abandon ("LOOPHOLE to open array: unsupported source type");
              RETURN NIL;
            END;
            blk  := MSIRBuilder.CurrentBlock ();
            slot := MSIR.BuildAlloca (blk, "", srcMsirT);
            v    := SourceValue (p, Expr.Compile (p.expr));
            IF v = NIL THEN RETURN NIL END;
            blk  := MSIRBuilder.CurrentBlock ();
            MSIR.BuildStore (blk, v, slot);
            elemPtr := slot;
          END;
        END;
        IF elemPtr = NIL THEN RETURN NIL END;
        blk   := MSIRBuilder.CurrentBlock ();
        dopeA := MSIR.BuildAlloca (blk, "", MSIR.TOpenArray (1, eltMsirT));
        MSIR.BuildStore (blk, elemPtr,
                         MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, 0));
        MSIR.BuildStore (blk, MSIR.ConstInt (intT, count),
                         MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, shapeB));
        RETURN dopeA;
    | Kind.V_to_S =>
        (* A value seen as a structure, to select from (LOOPHOLE (F (), R).a):
           it has no address, so it goes in a temporary. *)
        VAR dstT := MSIRType.Translate (p.tipe);  v, slot: MSIR.Value;
        BEGIN
          IF dstT = NIL THEN
            MSIRBuilder.Abandon ("LOOPHOLE V_to_S: dest type not translatable in MSIR");
            RETURN NIL;
          END;
          v := SourceValue (p, Expr.Compile (p.expr));
          IF v = NIL THEN RETURN NIL END;
          blk  := MSIRBuilder.CurrentBlock ();
          slot := MSIR.BuildAlloca (blk, "", MSIR.ValueType (v));
          MSIR.BuildStore (blk, v, slot);
          container := NIL;
          RETURN MSIR.RetypeValue (slot, MSIR.TPtr (dstT));
        END;
    ELSE
        MSIRBuilder.Abandon ("LOOPHOLE lvalue: unhandled kind in MSIR");
        RETURN NIL;
    END;
  END CompileLV;

BEGIN
END LoopholeExpr.
