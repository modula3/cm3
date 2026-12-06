(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: LoopholeExpr.m3                                           *)
(* Last Modified On Tue May 23 15:33:47 PDT 1995 By kalsow     *)
(*      Modified On Sun Dec 23 08:07:22 1990 By muller         *)

MODULE LoopholeExpr;

IMPORT M3Buf, CG, Expr, ExprRep, Type, Error, OpenArrayType;
IMPORT M3, M3ID, M3RT, Target, TargetMap, TInt, Fmt;
IMPORT CaptureAnalysis;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType;
FROM Target IMPORT FloatType;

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
        tmp     : CG.Var;
        tmp_cnt : INTEGER;
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := Check;
        need_addr    := NeedsAddress;
        prep         := Prep;
        compile      := Compile;
        prepLV       := PrepLV;
        compileLV    := CompileLV;
        prepBR       := ExprRep.PrepNoBranch;
        compileBR    := ExprRep.NoBranch;
        evaluate     := Fold;
        isEqual      := EqCheck;
        getBounds    := Bounder;
        isWritable   := IsWritable;
        isDesignator := IsDesignator;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := GenFPLiteral;
        prepLiteral  := ExprRep.NoPrepLiteral;
        genLiteral   := ExprRep.NoLiteral;
        note_write   := NoteWrites;
        exprAlign    := LoopholeExprAlign;
        capture      := Capture;
        captureLV    := CaptureLV;
        compileMSIR       := CompileMSIRWide;
        compileLValueMSIR := LValueMSIR;
        bitLocMSIR        := BitLocMSIR;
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
    p.tmp       := NIL;
    p.tmp_cnt   := 0;
    RETURN p;
  END New;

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
PROCEDURE Prep (p: P) =
  VAR
    e  := p.expr;
    u  := Expr.TypeOf (e);
    t  := p.tipe;
    t1 : CG.Var;
    sz, t_align, u_align, z_align: INTEGER;
    u_info, t_info: Type.Info;
  BEGIN
    IF (p.tmp_cnt > 0) THEN  INC (p.tmp_cnt);  RETURN;  END;
    u := Type.CheckInfo (u, u_info);
    t := Type.CheckInfo (t, t_info);
    t_align := t_info.alignment;
    u_align := u_info.alignment;
    sz := u_info.size;
    Type.Compile (t);
    Type.Compile (u);
    z_align := MAX (t_align, u_align);

    CASE p.kind OF
    | Kind.Noop =>
        Expr.Prep (e);
    | Kind.D_to_A =>
        INC (p.tmp_cnt);
        Expr.PrepLValue (e, traced := FALSE);
        Expr.CompileAddress (e, traced := FALSE);
        p.tmp := BuildArray (p, sz);
    | Kind.S_to_A =>
        INC (p.tmp_cnt);
        Expr.Prep (e);
        Expr.Compile (e);
        p.tmp := BuildArray (p, sz);
    | Kind.V_to_A =>
        (* copy the value to a temporary *)
        INC (p.tmp_cnt);
        Expr.Prep (e);
        t1 := CG.Declare_local (M3ID.NoID, sz, z_align, CG.Type.Struct,
                                Type.GlobalUID (u),
                                in_memory := TRUE, up_level := FALSE,
                                f := CG.Never);
        Expr.Compile (e);
        CG.Store (t1, 0, sz, z_align, u_info.stk_type);
        CG.Load_addr_of (t1, 0, z_align);
        p.tmp := BuildArray (p, sz);
    | Kind.D_to_S =>
        Expr.PrepLValue (e, traced := FALSE);
    | Kind.S_to_S =>
        Expr.Prep (e);
    | Kind.V_to_S =>
        INC (p.tmp_cnt);
        Expr.Prep (e);
        p.tmp := CG.Declare_temp (sz, z_align, CG.Type.Struct, in_memory := TRUE);
        Expr.Compile (e);
        CG.Store (p.tmp, 0, sz, z_align, u_info.stk_type);
    | Kind.D_to_V =>
        Expr.Prep (e);
    | Kind.S_to_V =>
        Expr.Prep (e);
    | Kind.V_to_V =>
        Expr.Prep (e);
    END;
  END Prep;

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
PROCEDURE Compile (p: P; <*UNUSED*> StaticOnly: BOOLEAN) =
  VAR
    e  := p.expr;
    u  := Expr.TypeOf (e);
    t  := p.tipe;
    sz, t_align, u_align, z_align: INTEGER;
    t_stk_type: CG.Type;
    u_info, t_info: Type.Info;
  BEGIN
    u := Type.CheckInfo (u, u_info);
    t := Type.CheckInfo (t, t_info);
    t_stk_type := t_info.stk_type;  t_align := t_info.alignment;
    u_align := u_info.alignment;
    sz := u_info.size;
    Type.Compile (t);
    Type.Compile (u);
    z_align := MAX (t_align, u_align);

    CASE p.kind OF
    | Kind.Noop =>
        Expr.Compile (e);
        CG.Boost_addr_alignment (t_align);
    | Kind.D_to_A,
      Kind.S_to_A,
      Kind.V_to_A =>
        PushTmp (p, z_align);
    | Kind.D_to_S =>
        Expr.CompileAddress (e, traced := FALSE);
        CG.Boost_addr_alignment (t_align);
    | Kind.S_to_S =>
        Expr.Compile (e);
        CG.Boost_addr_alignment (t_align);
    | Kind.V_to_S =>
        PushTmp (p, z_align);
    | Kind.D_to_V =>
        Expr.Compile (e);
        LoopholeValue (u_info, t_info, sz, IsSigned (t));
        (*** back-ends have problems with this because floating-point
           variables may be in floating-point registers...
        Expr.PrepLValue (e);
        Expr.CompileLValue (e);
        CG.Boost_addr_alignment (t_align);
        CG.Load_indirect (t_stk_type, 0, sz, t_align);
        ******)
    | Kind.S_to_V =>
        Expr.Compile (e);
        CG.Boost_addr_alignment (t_align);
        CG.Load_indirect (t_stk_type, 0, sz, t_align);
    | Kind.V_to_V =>
        Expr.Compile (e);
        LoopholeValue (u_info, t_info, sz, IsSigned (t));
    END;
  END Compile;

(* Reinterpret the sz-bit value on the stack, of type u, as a t.  The back
   ends reinterpret the bits between a float and an integer only when the
   two are the same size, and otherwise convert the value.  An integer of
   sz bits may have a wider stack type (a BITS 32 FOR subrange of INTEGER
   is an Int64 on a 64-bit target), so go through its memory type. *)
PROCEDURE LoopholeValue (READONLY u_info, t_info: Type.Info;  sz: INTEGER;
                         t_signed: BOOLEAN) =
  VAR u := u_info.stk_type;  t := t_info.stk_type;
  BEGIN
    IF IsFloat (u) AND NOT IsFloat (t) AND TargetMap.CG_Size[t] # sz
       AND TargetMap.CG_Size[t_info.mem_type] = sz THEN
      CG.Loophole (u, t_info.mem_type);
      CG.Loophole (t_info.mem_type, t);
    ELSIF IsFloat (t) AND NOT IsFloat (u) AND TargetMap.CG_Size[u] # sz
       AND TargetMap.CG_Size[u_info.mem_type] = sz THEN
      CG.Loophole (u, u_info.mem_type);
      CG.Loophole (u_info.mem_type, t);
    ELSIF IsInt (u) AND IsInt (t) AND sz < TargetMap.CG_Size[t] THEN
      (* An integer of fewer bits than its stack type is on the stack
         extended as its own type extends it: a BITS 8 FOR [-128 .. 127]
         that is -2 has ones above its eight bits, and a BITS 8 FOR
         [0 .. 255] that is 254, the same eight bits, has zeros.  Taken as
         it stood, the one LOOPHOLEd to the other was -2, which the type
         does not have.  The result is those sz bits, extended as t is. *)
      CG.Loophole (u, t);
      CG.Extract_mn (t, t_signed, 0, sz);
    ELSE
      CG.Loophole (u, t);
    END;
  END LoopholeValue;

PROCEDURE IsInt (t: CG.Type): BOOLEAN =
  BEGIN
    RETURN t IN SET OF CG.Type {CG.Type.Word8, CG.Type.Int8,
                                CG.Type.Word16, CG.Type.Int16,
                                CG.Type.Word32, CG.Type.Int32,
                                CG.Type.Word64, CG.Type.Int64};
  END IsInt;

PROCEDURE IsSigned (t: Type.T): BOOLEAN =
  (* whether t is an ordinal type that has negative values *)
  VAR min, max: Target.Int;
  BEGIN
    RETURN Type.GetBounds (t, min, max) AND TInt.LT (min, TInt.Zero);
  END IsSigned;

PROCEDURE IsFloat (t: CG.Type): BOOLEAN =
  BEGIN
    RETURN t IN SET OF CG.Type {CG.Type.Reel, CG.Type.LReel, CG.Type.XReel};
  END IsFloat;

PROCEDURE PushTmp (p: P;  align: INTEGER) =
  BEGIN
    DEC (p.tmp_cnt);
    IF (p.tmp_cnt <= 0) THEN
      CG.Load_addr_of_temp (p.tmp, 0, align);
      p.tmp := NIL;
    ELSE
      CG.Load_addr_of (p.tmp, 0, align);
    END;
  END PushTmp;

PROCEDURE BuildArray (p: P;  src_size: INTEGER): CG.Var =
  (* PRE: Address of elements is on top of CG stack. *)
  VAR
    array : CG.Var;
    elt_type   := OpenArrayType.NonopenEltType (p.tipe);
    elt_info: Type.Info;
  BEGIN
    elt_type := Type.CheckInfo (elt_type, elt_info);
    (** CG.Check_byte_aligned (); **)
    array := OpenArrayType.DeclareDopeTemp (p.tipe);
    CG.Store_addr (array, M3RT.OA_elt_ptr);
    CG.Load_intt (src_size DIV elt_info.size);
    CG.Store_int (Target.Integer.cg_type, array, M3RT.OA_size_0);
    RETURN array;
  END BuildArray;

(* Dynamically dispatched-to: *)
PROCEDURE PrepLV (p: P; traced: BOOLEAN) =
  VAR
    e  := p.expr;
    u  := Expr.TypeOf (e);
    t  := p.tipe;
    sz, t_align, u_align, z_align: INTEGER;
    t1 : CG.Var;
    u_info, t_info: Type.Info;
  BEGIN
    IF (p.tmp_cnt > 0) THEN  INC (p.tmp_cnt);  RETURN;  END;
    u := Type.CheckInfo (u, u_info);
    t := Type.CheckInfo (t, t_info);
    t_align := t_info.alignment;
    u_align := u_info.alignment;
    z_align := MAX (t_align, u_align);
    sz := u_info.size;
    Type.Compile (t);
    Type.Compile (u);

    CASE p.kind OF
    | Kind.Noop,
      Kind.D_to_S,
      Kind.S_to_S,
      Kind.D_to_V,
      Kind.S_to_V,
      Kind.V_to_V =>
        Expr.PrepLValue (p.expr, traced);

    | Kind.D_to_A =>
        INC (p.tmp_cnt);
        Expr.PrepLValue (e, traced);
        Expr.CompileLValue (e, traced);
        p.tmp := BuildArray (p, sz);
    | Kind.S_to_A =>
        INC (p.tmp_cnt);
        Expr.Prep (e);
        Expr.Compile (e);
        p.tmp := BuildArray (p, sz);
    | Kind.V_to_A =>
        (* copy the value to a temporary *)
        INC (p.tmp_cnt);
        Expr.Prep (e);
        t1 := CG.Declare_local (M3ID.NoID, sz, z_align, CG.Type.Struct,
                                Type.GlobalUID (u),
                                in_memory := TRUE, up_level := FALSE,
                                f := CG.Never);
        Expr.Compile (e);
        CG.Store (t1, 0, sz, z_align, u_info.stk_type);
        CG.Load_addr_of (t1, 0, z_align);
        p.tmp := BuildArray (p, sz);
    | Kind.V_to_S =>
        INC (p.tmp_cnt);
        Expr.Prep (e);
        p.tmp := CG.Declare_temp (sz, z_align, CG.Type.Struct, in_memory := TRUE);
        Expr.Compile (e);
        CG.Store (p.tmp, 0, sz, z_align, u_info.stk_type);
    END;
  END PrepLV;

(* Dynamically dispatched-to: *)
PROCEDURE CompileLV (p: P; traced: BOOLEAN; <*UNUSED*> StaticOnly: BOOLEAN) =
  VAR
    e  := p.expr;
    u  := Expr.TypeOf (e);
    t  := p.tipe;
    sz, t_align, u_align, z_align: INTEGER;
    u_info, t_info: Type.Info;
  BEGIN
    u := Type.CheckInfo (u, u_info);
    t := Type.CheckInfo (t, t_info);
    t_align := t_info.alignment;
    u_align := u_info.alignment;
    z_align := MAX (t_align, u_align);
    sz := u_info.size;
    Type.Compile (t);
    Type.Compile (u);

    CASE p.kind OF
    | Kind.Noop,
      Kind.S_to_S,
      Kind.D_to_V,
      Kind.S_to_V,
      Kind.V_to_V =>
        Expr.CompileLValue (p.expr, traced);
        CG.Boost_addr_alignment (t_align);

    | Kind.D_to_S =>
        Expr.CompileLValue (p.expr, traced);
        CG.Boost_addr_alignment (t_align);

        (* Inhibit some optimization that causes compilation to fail. e.g.:
         * m3core/src/float/IEEE/RealFloat.m3:
         * In function 'RealFloat__CopySign':
         * internal compiler error: in convert_move, at expr.c:371
         *
         * ?ForceStacked() inhibits optimizations done by m3front/src/misc/CG.m3?
         * ?The particular optimizations are removal of address taken and
         * pointer indirections? ?Leaving the address taken inhibits
         * gcc optimization? ?Given that this is LOOPHOLE and floating point,
         * inhibiting optimization is very ok?
         *)
        IF FloatType[t_info.stk_type] # FloatType[u_info.stk_type] THEN
          CG.ForceStacked ();
        END;

    | Kind.D_to_A,
      Kind.S_to_A,
      Kind.V_to_A =>
        PushTmp (p, z_align);
    | Kind.V_to_S =>
        PushTmp (p, z_align);
    END;
  END CompileLV;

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
PROCEDURE BitLocMSIR (p: P;  VAR loc: MSIRBitLoc.T): BOOLEAN =
(* bitLocMSIR: a LOOPHOLE of a designator that has no byte address (a
   sub-byte field or element) is the same bits seen as p.tipe.  Without
   this, a WITH alias or an assignment through the LOOPHOLE worked on a
   copy, and the write was lost. *)
  VAR info: Type.Info;
  BEGIN
    IF NOT Expr.BitLocMSIR (p.expr, loc) THEN RETURN FALSE END;
    EVAL Type.CheckInfo (p.tipe, info);
    IF info.size # loc.width THEN
      MSIRBuilder.Abandon ("LOOPHOLE of a packed designator: size differs");
      RETURN FALSE;
    END;
    loc.type := p.tipe;
    RETURN TRUE;
  END BitLocMSIR;

PROCEDURE CompileMSIRWide (p: P): MSIR.Value =
  (* An ordinal LOOPHOLE yields its value at the destination's compute width
     (MSIRType.ComputeType), as every other ordinal expression does: the
     bits are taken at the destination's storage width (Translate, which
     fixes the signedness) and then extended.  Loading a designator at its
     own width gave LOOPHOLE (cstr^, CHAR) an 8-bit value that a comparison
     with '\000' (machine width) rejected (B37). *)
  VAR v := CompileMSIR (p);  st, zt, vt: MSIR.T;  blk: MSIR.Block;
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
  END CompileMSIRWide;

PROCEDURE StructBitsMSIR (p: P;  dstT: MSIR.T): MSIR.Value =
(* p.expr is a structure and dstT a scalar type of its size: the
   structure's bits as a dstT, loaded from where it is, or from a
   temporary if it has no address. *)
  VAR blk: MSIR.Block;  addr, v, slot: MSIR.Value;
  BEGIN
    IF dstT = NIL THEN RETURN NIL END;
    IF Expr.IsDesignator (p.expr) THEN
      addr := Expr.LValueMSIR (p.expr);
      IF addr = NIL THEN RETURN NIL END;
      (* the operand's checks or calls may have moved emission on *)
      blk := MSIRBuilder.CurrentBlock ();
      RETURN MSIR.BuildLoad (blk, "", dstT,
                             MSIR.RetypeValue (addr, MSIR.TPtr (dstT)));
    END;
    v := Expr.CompileMSIR (p.expr);
    IF v = NIL THEN RETURN NIL END;
    blk  := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (blk, "", MSIR.ValueType (v));
    MSIR.BuildStore (blk, v, slot);
    RETURN MSIR.BuildLoad (blk, "", dstT,
                           MSIR.RetypeValue (slot, MSIR.TPtr (dstT)));
  END StructBitsMSIR;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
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
            VAR addr := Expr.LValueMSIR (p.expr); BEGIN
              IF addr = NIL THEN RETURN NIL END;
              blk := MSIRBuilder.CurrentBlock ();  (* re-fetch after potential invoke *)
              VAR typedAddr := MSIR.RetypeValue (addr, MSIR.TPtr (dstT)); BEGIN
                RETURN MSIR.BuildLoad (blk, "", dstT, typedAddr);
              END;
            END;
          ELSE
            VAR v := Expr.CompileMSIR (p.expr); BEGIN
              IF v = NIL THEN RETURN NIL END;
              (* Re-fetch current block: an invoke inside p.expr may have moved us
                 to a new basic block; blk from before CompileMSIR is stale. *)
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
          RETURN StructBitsMSIR (p, dstT);
        ELSE
          VAR v := Expr.CompileMSIR (p.expr); BEGIN
            IF v = NIL THEN RETURN NIL END;
            (* RetypeValue is only valid when the LLVM IR type is unchanged.
               If LookupVar widened the value (e.g. i8→i64), RetypeValue would
               mislabel the i64 SSA name with the narrow type → LLVM error.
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
        VAR addr := Expr.LValueMSIR (p.expr); BEGIN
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
        RETURN StructBitsMSIR (p, dstT);
    | Kind.V_to_V =>
        (* Different stk_types, same size: emit ptrtoint/inttoptr/bitcast. *)
        VAR v := Expr.CompileMSIR (p.expr); BEGIN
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
        VAR addr := Expr.LValueMSIR (p.expr); BEGIN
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
        VAR addr := Expr.LValueMSIR (p.expr); BEGIN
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
        VAR v := Expr.CompileMSIR (p.expr); BEGIN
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
        (* As an open array value: the dope LValueMSIR builds over the
           operand's storage. *)
        VAR cont: MSIR.Value;  dope := LValueMSIR (p, cont);
        BEGIN
          IF dope = NIL THEN RETURN NIL END;
          RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "",
                                 MSIR.EltType (MSIR.ValueType (dope)), dope);
        END;
    ELSE
        MSIRBuilder.Abandon ("LOOPHOLE: unhandled kind in MSIR");
        RETURN NIL;
    END;
  END CompileMSIR;

(* MSIR: lvalue LOOPHOLE — the inner designator through a different type *)
PROCEDURE LValueMSIR (p: P;  VAR container: MSIR.Value): MSIR.Value =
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
           to ptr(T).  CompileMSIR already does this on the load path (D_to_S /
           S_to_S); LValueMSIR must match or packed/reinterpreted subscripts
           abandon in SubscriptExpr.  For a scalar T where the source pointee
           already matches, RetypeValue is a harmless relabel.  Only pointer
           addresses are retyped; a GcSlot source keeps its slot (a loophole
           preserving ref-ness). *)
        VAR addr := Expr.HeapLValueMSIR (p.expr, container);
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
          elemPtr := Expr.HeapLValueMSIR (p.expr, container);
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
            v    := Expr.CompileMSIR (p.expr);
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
          v := Expr.CompileMSIR (p.expr);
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
  END LValueMSIR;

BEGIN
END LoopholeExpr.
