(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Formal.m3                                             *)
(* Last modified on Tue May 23 15:42:16 PDT 1995 by kalsow     *)
(*      modified on Fri Nov  9 20:39:07 1990 by muller         *)

MODULE Formal;

IMPORT M3, M3ID, M3CG, Value, ValueRep, Type, Error, Expr, ProcType;
IMPORT KeywordExpr, OpenArrayType, RefType, CheckExpr, PackedType;
IMPORT ArrayType, ArrayExpr, Host, NarrowExpr, NamedExpr, M3Buf, Tracer;
IMPORT Variable, Procedure, UserProc, Target, M3RT;
IMPORT RTIO, RTParams;
IMPORT MSIR, MSIRBuilder, MSIRType, TInt, AssignStmt;
IMPORT WebInfo;

VAR debug := FALSE;

TYPE
  T = Value.T BRANDED OBJECT 
        offset   : INTEGER    := 0;
        type     : Type.T     := NIL; (* only written once, not lowered, to retain NamedType *)
        repType  : Type.T     := NIL;
        dfault   : Expr.T     := NIL;
        refType  : Type.T     := NIL; (* Needed to copy an open array. *)
        cg_type  : M3CG.TypeUID := 0;
        mode     : Mode       := FIRST (Mode);
        kind     : Type.Class := FIRST (Type.Class);
        trace    : Tracer.T   := NIL;
        openArray: BOOLEAN    := FALSE;
        hasError : BOOLEAN    := FALSE;
      OVERRIDES
        typeCheck   := Check;
        set_globals := SetGlobals;
        (* load: NoLoader.  No MSIR path loads a formal by name (master's
           Load is not restored until one does). *)
        declare     := ValueRep.Never;
        const_init  := ValueRep.NoInit;
        need_init   := ValueRep.Never;

        toExpr      := ValueRep.NoExpr;
        toType      := ValueRep.NoType;
        typeOf      := TypeOf;
        repTypeOf   := RepTypeOf;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := TypeOf;
      END;

TYPE
  ArgSlot = RECORD
    formal  : T;
    actual  : Expr.T;
    name    : M3ID.T;
    matched : BOOLEAN;
    errored : BOOLEAN;
  END;

(*EXPORTED*)
PROCEDURE NewBuiltin (name: TEXT;  offset: INTEGER;  type: Type.T): Value.T =
  VAR t := NEW (T);
  BEGIN
    ValueRep.Init (t, M3ID.Add (name), Value.Class.Formal);
    t.readonly := FALSE;
    t.offset   := offset;
    t.mode     := Mode.mVALUE;
    t.type     := type;
    t.unused   := FALSE;
    t.kind     := Type.Class.Error;
    RETURN t;
  END NewBuiltin;

(*EXPORTED*)
PROCEDURE New (READONLY info: Info): Value.T =
  VAR t := NEW (T);
  BEGIN
    ValueRep.Init (t, info.name, Value.Class.Formal);
    t.readonly := (info.mode = Mode.mREADONLY);
    t.offset   := info.offset;
    t.mode     := info.mode;
    t.type     := info.type;
    t.dfault   := info.dfault;
    t.unused   := info.unused;
    t.kind     := Type.Class.Error;
    t.trace    := info.trace;

    IF debug THEN
      RTIO.PutText ("Formal.New:");
      RTIO.PutRef (t);
      RTIO.PutText (" type:");
      RTIO.PutRef(t.type);
      RTIO.PutText (" name:");
      IF t.name # 0 THEN
        RTIO.PutText (M3ID.ToText (t.name));
      END;
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;

    RETURN t;
  END New;

(*EXPORTED*)
PROCEDURE NameDefaultConstructors
  (sig: Type.T; id: M3ID.T; VAR cs: Value.CheckState) =
(* An anonymous array constructor as a parameter default, in an interface,
   can be referred-to from another unit.  So give it a name. *)

  BEGIN
    TYPECASE ProcType.Formals (sig)
    OF T(formal) (*Head of linked list*)
    => WHILE formal # NIL DO
         Expr.NameAnonConstr (formal.dfault, id, formal.name, cs);
         formal := formal.next;
       END;
    ELSE
    END;
  END NameDefaultConstructors;

(*EXPORTED*)
PROCEDURE Split (formal: Value.T;  VAR info: Info) =
  VAR t: T := formal;
      type1 := t.type;
  BEGIN

    info.name   := t.name;
    info.offset := t.offset;
    info.mode   := t.mode;
    info.type   := TypeOf (t);
    info.dfault := t.dfault;
    info.unused := t.unused;
    info.trace  := t.trace;

    IF debug THEN
      RTIO.PutText ("Formal.Split:");
      RTIO.PutRef (t);
      RTIO.PutText (" name:");
      IF t.name # 0 THEN
        RTIO.PutText (M3ID.ToText (t.name));
      END;
      RTIO.PutText (" type1:");
      RTIO.PutRef (type1);
      RTIO.PutText (" type2:");
      RTIO.PutRef (info.type);
      RTIO.PutText (" typename:");
      IF info.name # 0 THEN
        RTIO.PutText (M3ID.ToText (info.name));
      END;
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;

  END Split;

(*EXPORTED*)
PROCEDURE EmitDeclaration (formal: Value.T;  types_only, param: BOOLEAN) =
(* Only for a formal of a procedure type or an imported procedure: the
   types' link notes (Type.Compile), and what WebInfo records. *)
  VAR
    t        : T := formal;
    indirect := t.mode # Mode.mVALUE OR t.openArray;
  BEGIN
    IF (types_only) THEN
      Compile (t);
      t.cg_type := Type.GlobalUID (TypeOf (t));
      IF indirect THEN (* passed by reference *)
        t.cg_type := WebInfo.Declare_indirect (t.cg_type);
      END;
    ELSIF (param) THEN
      (* a scalar formal is represented as its type less any BITS FOR *)
      IF NOT indirect AND NOT Type.IsStructured (TypeOf (t)) THEN
        Type.Compile (Type.StripPacked (TypeOf (t)));
      END;
    ELSE
      WebInfo.Declare_formal (t.name, t.cg_type);
    END;
  END EmitDeclaration;

(*EXPORTED*)
PROCEDURE HasClosure (formal: Value.T): BOOLEAN =
  BEGIN
    TYPECASE formal OF
    | NULL => RETURN FALSE;
    | T(t) => (* A VAR formal too: a value formal holding a closure is a
                 writable designator, so it can be passed by VAR, and the
                 VAR formal then holds the closure. *)
              RETURN (t.kind = Type.Class.Procedure)
                      OR ProcType.Is (Type.Base (TypeOf (t)));
    ELSE      RETURN FALSE;
    END;
  END HasClosure;

(*EXPORTED*)
PROCEDURE OpenArrayByVALUE (formal: Value.T;  VAR refType: Type.T): BOOLEAN =
(* If 'formal' is a "VALUE ARRAY OF X" formal, sets 'refType' to "REF ARRAY OF X"
   and returns TRUE, otherwise returns FALSE. *)
  BEGIN
    TYPECASE formal OF
    | NULL =>
    | T(t)
    => IF t.mode = Mode.mVALUE AND t.openArray THEN
         refType := t.refType;
         <* ASSERT refType # NIL *>
         RETURN TRUE;
       END;
    ELSE
    END (*TYPECASE*);
    RETURN FALSE;
  END OpenArrayByVALUE;

(* Externally dispatched-to: *)
PROCEDURE TypeOf (t: T): Type.T =
  BEGIN
    IF (t.type = NIL) THEN
      t.type := Expr.TypeOf (t.dfault);
    END;
    RETURN t.type;
  END TypeOf;

(* Externally dispatched-to: *)
PROCEDURE RepTypeOf (t: T): Type.T =
  BEGIN
    IF t.repType = NIL THEN t.repType := Expr.RepTypeOf (t.dfault) END;
    RETURN t.repType;
  END RepTypeOf;

(* Externally dispatched-to: *)
PROCEDURE Check (t: T;  VAR cs: Value.CheckState) =
(* Only checks on the formal itself. *)
  VAR info: Type.Info;
      type: Type.T := NIL;
  BEGIN
    type := Type.CheckInfo (TypeOf (t), info);
    t.repType := Type.StripPacked (type);
    EVAL Type.Check (t.repType);
    t.kind := info.class;
    IF (info.class = Type.Class.Packed) THEN (* Ignore BITS in setting class. *)
      EVAL Type.CheckInfo (Type.Base (type), info);
      t.kind := info.class;
    END;

    IF (t.dfault # NIL) THEN
      Expr.TypeCheck (t.dfault, cs);
      IF (t.mode = Mode.mVAR) THEN
        Error.ID (t.name, "VAR parameters cannot have defaults (2.2.8).");
        t.kind := Type.Class.Error;
      END;
      IF  NOT Type.IsAssignable (t.type, Expr.TypeOf (t.dfault)) THEN
        Error.ID (t.name, "default must be assignable to formal (2.2.8).");
(* FIXME ^ 2.2.8 says default must be a *member* of t.type, which is stronger
   than assignable. *)
        t.kind := Type.Class.Error;
      END;
      IF (Expr.ConstValue (t.dfault) = NIL) THEN
        Error.ID (t.name, "parameter default must be constant (2.2.8).");
        t.kind := Type.Class.Error;
      END;
      (* NOTE: we don't save the constant-folded version of the default,
         otherwise we'd loose references to large named constants. *)
    END;

    t.openArray := OpenArrayType.Is (Type.Base (t.type));
    IF t.openArray AND t.mode = Mode.mVALUE
       (* ^Open array VALUE formal is lo-level passed by reference.
          Prolog will make a copy. *)
       OR t.mode = Mode.mREADONLY (* lo-level passed by reference. *)
          (* ^Also, some actuals (non-designator, multi-use, actual and formal
             both open array) passed READONLY will do call-site copying. *)
    THEN (* We need a reference type to the formal type to do open array
            copying. *)
      t.refType := RefType.New (type, traced := TRUE, brand := NIL);
      EVAL Type.Check (t.refType);
    END;

  END Check;

(* Externally dispatched-to: *)
PROCEDURE Compile (t: T) =
  VAR dfaultTyp: Type.T;
  BEGIN
    Type.Compile (TypeOf (t));
    Type.Compile (RepTypeOf (t));
    Type.Compile (t.refType);
    dfaultTyp := Expr.TypeOf (t.dfault);
    Type.Compile (dfaultTyp);
  END Compile;

(* Externally dispatched-to: *)
PROCEDURE SetGlobals (<*UNUSED*> t: T) =
  BEGIN
    (* Type.SetGlobals (t.type); *)
    (* Type.SetGlobals (t.refType); *)
    (* IF (t.dfault # NIL) THEN Type.SetGlobals (Expr.TypeOf (t.dfault)) END; *)
  END SetGlobals;

(* Externally dispatched-to: *)
PROCEDURE AddFPTag  (t: T;  VAR x: M3.FPInfo): CARDINAL =
  CONST Tags = ARRAY Mode OF TEXT { "VALUE ", "VAR ", "READONLY "};
  BEGIN
    ValueRep.FPStart (t, x, Tags[t.mode], 0, global := FALSE);
    IF (t.dfault # NIL) THEN
      M3Buf.PutText (x.buf, " := ");
      Expr.GenFPLiteral (t.dfault, x.buf);
    END;
    RETURN 1;
  END AddFPTag;

(*--------------------------------------------------- actual typechecking ---*)

(*EXPORTED*)
PROCEDURE CheckArgs (VAR cs       : Value.CheckState;
                     VAR actuals  : Expr.List;
                         formals  : Value.T;
                         proc     : Expr.T): BOOLEAN =
(* Do checks on actual/formal relationship, for one call, all parameters. *)
  VAR slots: ARRAY [0..19] OF ArgSlot;  v: Value.T;  n: INTEGER;
  BEGIN
    v := formals;  n := 0;
    WHILE (v # NIL) DO  INC (n);  v := v.next;  END;
    IF (n <= NUMBER (slots))
      THEN RETURN DoCheckArgs (cs, actuals, formals, n, slots, proc);
      ELSE RETURN DoCheckArgs (cs, actuals, formals, n,
                                NEW (REF ARRAY OF ArgSlot, n)^, proc);
    END;
  END CheckArgs;

PROCEDURE DoCheckArgs (VAR cs       : Value.CheckState;
                       VAR actuals  : Expr.List;
                           formals  : Value.T;
                           nFormals : INTEGER;
                       VAR slots    : ARRAY OF ArgSlot;
                           proc     : Expr.T): BOOLEAN =
  (* Formals are linked.  Actuals are in a heap-allocated open array.*)
  VAR
    j                 : INTEGER;
    actualExpr, value : Expr.T;
    index, elt, t     : Type.T;
    actSemType        : Type.T;
    name              : M3ID.T;
    formal            : T;
    posOK, ok         : BOOLEAN;
  BEGIN
    ok := TRUE;

    IF (nFormals < NUMBER (actuals^)) THEN
      Error.Msg ("too many actual parameters (2.3.2): " & ProcName (proc));
      ok := FALSE;
    END;

    (* Initialize the local/formal argument array. *)
    formal := formals;
    WHILE (formal # NIL) DO
      WITH z = slots[formal.offset] DO
        z.formal  := formal;
        z.actual  := formal.dfault;
        z.matched := FALSE;
        z.errored := FALSE;
        z.name    := formal.name;
      END;
      formal := formal.next;
    END;

    (* bind the parameters *)
    posOK := TRUE;
    FOR i := 0 TO MIN (LAST (actuals^) , nFormals -1) DO
      actualExpr := actuals[i];
      IF KeywordExpr.Split (actualExpr, name, value) THEN
        posOK := FALSE;
        actualExpr := value;
        j := 0;
        LOOP
          IF (j >= nFormals) THEN
            Error.ID (name, "No such formal parameter (2.3.2): ");
            ok := FALSE;
            j := i;
            EXIT;
          END;
          IF (slots[j].name = name) THEN EXIT END;
          INC (j);
        END;
      ELSE
        IF (NOT posOK) THEN
          Error.Msg
            ("positional parameters must precede keyword parameters (2.3.2): "
                       & ProcName (proc));
          ok := FALSE;
        END;
        j := i;
      END;
      WITH z = slots[j] DO
        IF (z.matched) THEN
          Err (z, "This parameter was previously specified (2.3.2): ");
          ok := FALSE;
        END;
        z.matched := TRUE;
        z.actual := actualExpr;
      END;
    END;

    (* check for any unspecified parameters *)
    FOR i := 0 TO nFormals - 1 DO
      IF (slots[i].actual # NIL) THEN slots[i].matched := TRUE END;
      IF NOT slots[i].matched THEN
        Err (slots[i], "parameter not specified (2.3.2): ");
        ok := FALSE;
      END;
    END;

    (* typecheck each binding *)
    FOR i := 0 TO nFormals - 1 DO
      actualExpr  := slots[i].actual;
      formal := slots[i].formal;
      IF (actualExpr # NIL) AND (formal # NIL) THEN
        (* we've got both a formal and an actual *)
        Expr.TypeCheck (actualExpr, cs);

        (* try to fold scalar constant values *)
        (* NOTE: if we fold named structured constants, we lose the
             names and hence generate code to build the value... *)
        IF NOT Type.IsStructured (formal.type) THEN
          value := Expr.ConstValue (actualExpr);
          IF value # NIL THEN
            actualExpr := value;
            slots[i].actual := actualExpr
          END;
        END;

        actSemType := Expr.SemTypeOf (actualExpr);
        t  := formal.type;
        CASE formal.mode OF
        | Mode.mVALUE =>
            IF NOT Type.IsAssignable (t, actSemType) THEN
              Err (slots[i], "actual not assignable to VALUE formal (2.3.2) ");
              ok := FALSE;
            END;
        | Mode.mVAR =>
            IF NOT Expr.IsDesignator (actualExpr) THEN
              Err (slots[i], "VAR actual must be a designator (2.3.2) ");
              ok := FALSE;
            END;
            IF NOT Expr.IsWritable (actualExpr, traced := TRUE) THEN
              Err (slots[i], "VAR actual must be writable (2.3.2): ");
              ok := FALSE;
            END;
            IF Type.IsEqual (t, actSemType, NIL)
                  OR (ArrayType.Split (t, index, elt)
                      AND ArrayType.Split (actSemType, index, elt)
                      AND Type.IsAssignable (t, actSemType) ) THEN
              IF PackedType.Is (actSemType) THEN
                Err (slots[i],
                     "CM3 restriction: VAR actual cannot be packed. (2.3.2): ");
                ok := FALSE;
              ELSIF ok AND Expr.IsMisaligned (actualExpr) THEN
                Err (slots[i], "CM3 restriction: VAR actual cannot be less "
                               & "aligned than its type. (2.3.2): ");
                ok := FALSE;
              END;
            ELSE
              Err (slots[i], "Actual's type must equal VAR formal's (2.3.2): ");
              ok := FALSE;
            END;
            IF ok THEN Expr.NeedsAddress (actualExpr) END; 
        | Mode.mREADONLY =>
            IF NOT Type.IsAssignable (t, actSemType) THEN
              Err (slots[i],
                   "Actual must be assignable to READONLY formal (2.3.2): ");
              ok := FALSE;
            ELSIF Expr.IsDesignator (actualExpr)
                  AND Type.IsEqual (t, actSemType, NIL)
                      OR (ArrayType.Split (t, index, elt))
                       (* ^Excludes BITS FOR *)
            THEN (* Pass by reference. *) 
              IF NOT PackedType.Is (actSemType)
                 AND Expr.IsMisaligned (actualExpr) THEN
                Err (slots[i], "CM3 restriction: READONLY actual cannot be "
                               & "less aligned than its type. (2.3.2): ");
                ok := FALSE;
              END;
              Expr.NeedsAddress (actualExpr);
            ELSE (* Type.IsAssignable (t, actSemType), pass by value. *)
              (* we'll make a copy when it's generated *)
            END;
        END; (*case*)

        IF ok AND ArrayType.LayoutsDiffer (t, actSemType)
          AND NOT (formal.mode = Mode.mVALUE
                   AND ArrayType.PaddedRowsByElement (t, actSemType)) THEN
          (* The formal would index the actual's storage (or a copy of it,
             made as it stands) by its own layout, and find the wrong
             elements, with no diagnostic. *)
          Err (slots[i], "CM3 restriction: an array whose rows of "
                         & "non-byte-aligned elements are padded cannot be "
                         & "passed as an open array of them (2.3.2): ");
          ok := FALSE;
        END;

        (* check to see if it's a reference and needs an implicit NARROW,
           which may generate a nested procedure call... *)
        IF (ok) AND Host.doNarrowChk
                AND ((formal.kind = Type.Class.Ref)
                  OR (formal.kind = Type.Class.Object)
                  OR (formal.kind = Type.Class.Opaque)) THEN
          IF NOT Type.IsSubtype (actSemType, t) THEN
            (* This reference value needs an implicit NARROW *)
            actualExpr := NarrowExpr.New (actualExpr, t);
            slots[i].actual := actualExpr;
            Expr.TypeCheck (actualExpr, cs);
          END;
        END;

      END; (* if got actual & formal *)
    END (*FOR*);

    IF (NOT ok) THEN RETURN FALSE END;

    (* no more possible errors => build the new argument list *)
    IF (NUMBER (actuals^) # nFormals) THEN 
      actuals := NEW (Expr.List, nFormals) 
    END;
    FOR i := 0 TO nFormals - 1 DO  actuals[i] := slots[i].actual  END;
    RETURN TRUE;
  END DoCheckArgs;

PROCEDURE Err (VAR slot: ArgSlot;  msg: TEXT) =
  BEGIN
    IF (NOT slot.errored) THEN
      Error.ID (slot.name, msg);
      slot.errored := TRUE;
    END;
  END Err;

PROCEDURE ProcName (proc: Expr.T): TEXT =
  VAR v: Value.T;
  BEGIN
    IF (proc # NIL) AND UserProc.IsProcedureLiteral (proc, v) THEN
      RETURN ": " & Value.GlobalName (v);
    ELSE
      RETURN "";
    END;
  END ProcName;

(*----------------------------------------------------------- caller code ---*)

PROCEDURE RequiresClosure (e: Expr.T;  VAR proc: Value.T): BOOLEAN =
  BEGIN
    RETURN UserProc.IsProcedureLiteral (e, proc) AND Procedure.IsNested (proc);
  END RequiresClosure;

PROCEDURE IsExternalProcedure (e: Expr.T): BOOLEAN =
  VAR proc: Value.T;
  BEGIN
    RETURN UserProc.IsProcedureLiteral (e, proc) AND Value.IsExternal (proc);
  END IsExternalProcedure;

(*EXPORTED*)
(* Widen/narrow a by-value scalar-integer actual to the formal parameter's
   declared MSIR type, mirroring what CG.Pop_param(formalCGType) does on the C
   backend.  Without this, a sub-word actual (e.g. an Int8 function result, i8)
   is passed raw to a wider formal (e.g. INTEGER, i64) with no extension, so the
   callee reads unextended high bits — a signed -1 prints as 4294967295.
   No-op for non-integer or equal-width values.  Sign- vs zero-extend per the
   actual's declared signedness (negative lower bound => signed), matching
   ReturnStmt's subrange-widening logic.  The target type is exactly
   MSIRType.Translate(info.type), the same type MSIRBuilder.BeginProc declares
   the parameter with, so MSIR-compiled and external callees agree. *)
PROCEDURE CoerceScalarArg (form: T;  actual: Expr.T;
                           v: MSIR.Value): MSIR.Value =
  VAR
    info       : Info;
    formT, srcT: MSIR.T;
    blk        := MSIRBuilder.CurrentBlock ();
    srcW, dstW : INTEGER;
    lo, hi     : Target.Int;
  BEGIN
    IF v = NIL THEN RETURN v END;
    Split (form, info);
    formT := MSIRType.TranslateVar (info.type);
    IF formT = NIL THEN RETURN v END;
    srcT := MSIR.ValueType (v);
    (* An enumeration formal: fit as an unsigned integer of its width, then
       retype (B39: a FOR variable over an enumeration, at machine width,
       passed to READONLY v: Value). *)
    IF MSIR.Kind (formT) = MSIR.TypeKind.Enum
       AND MSIR.Kind (srcT) >= MSIR.TypeKind.I1
       AND MSIR.Kind (srcT) <= MSIR.TypeKind.W64 THEN
      VAR tw := MSIR.TW (MSIR.BitWidth (formT));
      BEGIN
        IF MSIR.BitWidth (srcT) > MSIR.BitWidth (tw) THEN
          v := MSIR.BuildINarrow (blk, "", v, tw);
        ELSIF MSIR.BitWidth (srcT) < MSIR.BitWidth (tw) THEN
          v := MSIR.BuildZExt (blk, "", v, tw);
        END;
        RETURN MSIR.RetypeValue (v, formT);
      END;
    END;
    IF MSIR.Kind (srcT)  < MSIR.TypeKind.I1 OR MSIR.Kind (srcT)  > MSIR.TypeKind.W64
    OR MSIR.Kind (formT) < MSIR.TypeKind.I1 OR MSIR.Kind (formT) > MSIR.TypeKind.W64
      THEN RETURN v;
    END;
    srcW := MSIR.BitWidth (srcT);
    dstW := MSIR.BitWidth (formT);
    IF srcW <= 0 OR dstW <= 0 OR srcW = dstW THEN RETURN v END;
    IF srcW > dstW THEN RETURN MSIR.BuildINarrow (blk, "", v, formT) END;
    IF Type.GetBounds (Type.StripPacked (Expr.TypeOf (actual)), lo, hi)
       AND TInt.LT (lo, TInt.Zero)
      THEN RETURN MSIR.BuildSExt (blk, "", v, formT);
      ELSE RETURN MSIR.BuildZExt (blk, "", v, formT);
    END;
  END CoerceScalarArg;

PROCEDURE ReadonlyArgAddr (form: T;  actual: Expr.T): MSIR.Value =
(* Pass a scalar/ordinal/small-set READONLY formal BY REFERENCE (the formal's
   indirect=TRUE; the C backend does this too).  A designator of the SAME type
   passes its own lvalue, so it aliases a VAR formal bound to the same actual
   (p031: PT1RO(LVT1A, LVT1A) — Form must see Alias's write).  Otherwise the
   value is spilled to a temp whose address is passed (no aliasing expected). *)
  VAR
    v, slot : MSIR.Value;
    info    : Info;
    formT   : MSIR.T;
    b       : MSIR.Block;
  BEGIN
    (* NOT PackedType.Is: BITS n FOR T is the SAME TYPE as T for IsEqual, but
       a packed designator's storage is narrower than the formal's read width
       — aliasing it makes the callee read adjacent bits (p280 CallShortType:
       enum 17 -> 0). *)
    IF Expr.IsDesignator (actual)
       AND Type.IsEqual (TypeOf (form), Expr.TypeOf (actual), NIL)
       AND NOT PackedType.Is (Type.Strip (Expr.TypeOf (actual))) THEN
      VAR lv := Expr.CompileLValue (actual);
      BEGIN  IF lv # NIL THEN RETURN lv END;  END;
    END;
    (* Non-designator / different type: spill the (coerced) value to a temp. *)
    v := Expr.Compile (actual);
    IF v = NIL THEN RETURN NIL END;
    v := CoerceScalarArg (form, actual, v);
    Split (form, info);
    formT := MSIRType.TranslateVar (info.type);
    IF formT = NIL THEN formT := MSIR.ValueType (v) END;
    b    := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (b, "", formT);
    MSIR.BuildStore (b, v, slot);
    RETURN slot;
  END ReadonlyArgAddr;

PROCEDURE OpenActualToFixedRef (form: T;  lval: MSIR.Value): MSIR.Value =
  (* A by-reference (VAR or READONLY) FIXED-array formal receiving an
     OPEN-array actual (e.g. P(r^) where r: REF ARRAY OF T): the actual's
     lvalue is a pointer to its dope, but the callee expects a pointer to
     the ELEMENT DATA — passing the dope reads {data ptr, counts} as
     elements, and a VAR write-back clobbers the dope itself.  Instead,
     runtime-check each open dimension's count against the formal's static
     length (IncompatibleArrayShape), then pass the data pointer.
     Returns lval unchanged when it is not a pointer-to-dope or the formal
     is not a fixed array. *)
  VAR
    formInfo : Info;
    formT, lvalT, dopeT : MSIR.T;
    dope, cnt, wantN : MSIR.Value;
    rank : INTEGER;
    blk  : MSIR.Block;
    intT := MSIR.TI (Target.Integer.size);
  BEGIN
    IF lval = NIL THEN RETURN NIL END;
    lvalT := MSIR.ValueType (lval);
    (* The actual's lvalue may be a plain pointer (stack/param dope) or a
       gc_ref (heap dope, e.g. r^ for r: REF ARRAY OF T). *)
    IF MSIR.Kind (lvalT) # MSIR.TypeKind.Ptr
       AND MSIR.Kind (lvalT) # MSIR.TypeKind.GcRef THEN
      RETURN lval;
    END;
    dopeT := MSIR.EltType (lvalT);
    IF MSIR.Kind (dopeT) # MSIR.TypeKind.OpenArray THEN RETURN lval END;
    Split (form, formInfo);
    formT := MSIRType.TranslateVar (formInfo.type);
    IF formT = NIL OR MSIR.Kind (formT) # MSIR.TypeKind.FixedArray THEN
      RETURN lval;
    END;
    blk  := MSIRBuilder.CurrentBlock ();
    dope := MSIR.BuildLoad (blk, "", dopeT, lval);
    rank := MSIR.OpenArrayRank (dopeT);
    (* Walk the formal's M3 type for the LOGICAL per-dimension counts.  Do
       NOT use MSIR.FixedArrayLen here: a packed innermost dimension
       (ARRAY [0..3] OF BITS 4) translates to a BYTE array ([2 x i8]), so
       FixedArrayLen is the byte count (2), not the element count (4), and
       the shape check would false-fault (p269 CheckConstOpenness). *)
    VAR mt3 := formInfo.type;
        idxT, eltT3 : Type.T;
        ni : INTEGER;
    BEGIN
      FOR k := 0 TO rank - 1 DO
        IF NOT ArrayType.Split (Type.Base (mt3), idxT, eltT3)
           OR idxT = NIL
           OR NOT TInt.ToInt (Type.Number (idxT), ni) THEN
          EXIT;
        END;
        blk   := MSIRBuilder.CurrentBlock ();
        cnt   := MSIR.BuildOpenArraySize (blk, "", dope, k);
        wantN := MSIR.ConstInt (intT, ni);
        MSIRBuilder.EmitShapeCheck
          (cnt, wantN, ORD (M3CG.RuntimeError.IncompatibleArrayShape));
        mt3 := eltT3;
      END;
    END;
    VAR dPtr := MSIRBuilder.OpenArrayDataPtr (MSIRBuilder.CurrentBlock (), dope);
    BEGIN
      RETURN MSIR.RetypeValue (dPtr, MSIR.TPtr (formT));
    END;
  END OpenActualToFixedRef;

PROCEDURE StructRoArg (form: T;  actual: Expr.T): MSIR.Value =
  (* READONLY aggregate (record / fixed array / object) formal.  Pass BY
     REFERENCE only when the type is OK for it — for arrays any assignable
     non-packed actual, for records an equal-type non-packed actual — and
     the actual is a designator or an anonymous constructor.  Everything
     else (different record type, packed BITS-FOR actual, misaligned packed
     field, non-designator) passes a COPY by reference: the language's
     by-value semantics must be observable (ADR(formal) # ADR(actual), p280
     "actual has not been copied") and a packed actual's storage cannot be
     read at the formal's width anyway. *)
  VAR
    actSemType     := Expr.TypeOf (actual);
    typeOKForByRef : BOOLEAN;
    formInfo       : Info;
    formTypeInfo   : Type.Info;
    formT          : MSIR.T;
    lv, v, slot    : MSIR.Value;
    b              : MSIR.Block;
  BEGIN
    typeOKForByRef :=
        (form.kind = Type.Class.Array
         OR Type.IsEqual (TypeOf (form), actSemType, NIL))
        AND NOT PackedType.Is (Type.Strip (actSemType))
        AND NOT Expr.IsMisaligned (actual);
    IF typeOKForByRef
       AND (Expr.IsDesignator (actual) OR Expr.IsAnonConstructor (actual)) THEN
      RETURN OpenActualToFixedRef (form, Expr.CompileLValue (actual));
    END;
    Split (form, formInfo);
    EVAL Type.CheckInfo (formInfo.type, formTypeInfo);
    formT := MSIRType.TranslateVar (formInfo.type);
    IF formT = NIL THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    lv := Expr.CompileLValue (actual);
    IF lv # NIL AND (MSIR.Kind (MSIR.ValueType (lv)) = MSIR.TypeKind.Ptr
                     OR MSIR.Kind (MSIR.ValueType (lv)) = MSIR.TypeKind.GcRef) THEN
      IF MSIR.Kind (MSIR.EltType (MSIR.ValueType (lv)))
         = MSIR.TypeKind.OpenArray THEN
        (* Open actual: shape-check and reduce to its data pointer first. *)
        lv := OpenActualToFixedRef (form, lv);
      END;
      IF lv # NIL
         AND MSIR.Kind (MSIR.EltType (MSIR.ValueType (lv)))
             # MSIR.TypeKind.OpenArray THEN
        (* Byte-addressable actual: copy the formal's byte size into a temp. *)
        b    := MSIRBuilder.CurrentBlock ();
        slot := MSIR.BuildAlloca (b, "", formT);
        MSIRBuilder.EmitMemcpy (slot, lv, formTypeInfo.size DIV Target.Byte,
                                    MSIRType.CopyUnit (formInfo.type));
        (* The block read barrier on the copy where the front end decides
           (#1388). *)
        IF Expr.CopyNeedsBarrier (actual) THEN
          MSIRBuilder.EmitLoadBlock (slot,
                                     MSIRType.BlockMap (TypeOf (form)));
        END;
        RETURN slot;
      END;
    END;
    (* No byte lvalue (bit-packed field, rvalue): compile the extracted value
       and spill it.  The extracted value's own MSIR type sizes the store;
       the slot is the formal's type so the callee's reads stay in bounds. *)
    v := Expr.Compile (actual);
    IF v = NIL THEN RETURN NIL END;
    b    := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (b, "", formT);
    IF MSIR.Equal (MSIR.ValueType (v), formT) THEN
      MSIR.BuildStore (b, v, slot);
    ELSE
      MSIR.BuildStore (b, v,
        MSIR.RetypeValue (slot, MSIR.TPtr (MSIR.ValueType (v))));
    END;
    RETURN slot;
  END StructRoArg;

(* A large VALUE formal's actual, by address: as a READONLY formal's,
   which is the actual's own address when that is the formal's value (its
   type, unpacked), else a copy's.  An open actual of elements under a byte
   for a fixed formal whose rows are padded (#1522) is repacked to a
   temporary. *)
PROCEDURE LargeValueArg (form: T;  READONLY formInfo: Info;
                         formT: MSIR.T;  actual: Expr.T): MSIR.Value =
  VAR v, slot: MSIR.Value;
  BEGIN
    IF MSIR.Kind (formT) = MSIR.TypeKind.FixedArray
       AND OpenArrayType.Is (Type.Base (Expr.TypeOf (actual)))
       AND ArrayType.LayoutsDiffer (formInfo.type, Expr.TypeOf (actual)) THEN
      v := Expr.Compile (actual);
      IF v = NIL THEN RETURN NIL END;
      v := AssignStmt.FixedArrayValue (formInfo.type, actual, v);
      IF v = NIL THEN RETURN NIL END;
      slot := MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", MSIR.ValueType (v));
      MSIR.BuildStore (MSIRBuilder.CurrentBlock (), v, slot);
      RETURN slot;
    END;
    CASE form.kind OF
    | Type.Class.Record, Type.Class.Array => RETURN StructRoArg (form, actual);
    ELSE (* a set wider than a word *)       RETURN ReadonlyArgAddr (form, actual);
    END;
  END LargeValueArg;

PROCEDURE EmitArg (formalValue: Value.T;  actual: Expr.T;
                   proc: Expr.T := NIL): MSIR.Value =
  VAR v := ArgValue (formalValue, actual, proc);  form: T := formalValue;
  BEGIN
    (* No value, and no word of why: say so, or the call is dropped.  A
       proper procedure's call has no type, so Expr.Compile does not
       notice that it yielded nothing. *)
    IF v = NIL AND MSIRBuilder.InProc () AND NOT MSIRBuilder.IsAbandoned () THEN
      MSIRBuilder.Abandon ("no MSIR value for an actual parameter");
    END;
    (* the call can write a VAR actual: <*TRACE*> *)
    IF form.mode = Mode.mVAR THEN Expr.NoteWrite (actual) END;
    RETURN v;
  END EmitArg;

PROCEDURE ArgValue (formalValue: Value.T;  actual: Expr.T;
                    proc: Expr.T): MSIR.Value =
  VAR form: T := formalValue;  pv: Value.T;
  BEGIN
    (* Warn of a nested procedure passed by value or READONLY to an
       external procedure. *)
    IF form.mode # Mode.mVAR AND NOT form.hasError AND proc # NIL
       AND RequiresClosure (actual, pv) AND IsExternalProcedure (proc) THEN
      Error.Warn (1, "passing nested procedure to external procedure");
    END;
    IF form.mode = Mode.mVAR THEN
      IF form.openArray THEN RETURN GenOpenArg (form, actual) END;
      VAR cont : MSIR.Value;
          lv   := Expr.HeapLValue (actual, cont);
          vInfo: Type.Info;
      BEGIN
        (* Passing a traced-content lvalue by VAR: the callee may store refs
           through the formal with no knowledge of the containing heap
           object, so dirty the container NOW, at every VAR argument. *)
        IF cont # NIL THEN
          EVAL Type.CheckInfo (Expr.TypeOf (actual), vInfo);
          IF vInfo.isTraced THEN
            MSIR.BuildGcDirty (MSIRBuilder.CurrentBlock (), cont);
          END;
        END;
        RETURN OpenActualToFixedRef (form, lv);
      END;
    END;
    IF form.openArray THEN
      IF form.mode = Mode.mVALUE THEN
        RETURN GenValueOpenArg (form, actual);
      END;
      RETURN GenOpenArg (form, actual);
    END;
    IF form.mode = Mode.mREADONLY THEN
      (* All READONLY formals pass BY REFERENCE (indirect=TRUE), matching the C
         backend and BeginProc (which declares every READONLY param as a
         pointer).  Aggregates/large sets use their lvalue directly; scalars,
         ordinals and small sets go through ReadonlyArgAddr (alias a same-
         type designator, else spill to a temp). *)
      CASE form.kind OF
      | Type.Class.Record, Type.Class.Array, Type.Class.Object =>
          RETURN StructRoArg (form, actual);
      | Type.Class.Set =>
          (* Both small and multi-word sets go through ReadonlyArgAddr: a
             same-type designator passes its own lvalue (aliasing preserved),
             and any other actual — notably an anonymous SET constructor used
             as a default value, which has no lvalue (SetExpr has no
             compileLV) — is spilled to a temp.  Previously big sets
             called Expr.CompileLValue directly, so a constructor default
             returned NIL and the whole call was silently dropped (p287: Def.ASs()). *)
          RETURN ReadonlyArgAddr (form, actual);
      ELSE
        RETURN ReadonlyArgAddr (form, actual);
      END;
    END;
    (* A large VALUE formal of a Modula-3 procedure is passed by address
       and copied by the callee (MSIR.ParamMode.Copied), as CG passes it:
       the actual's own address, or a temporary's.  A C function takes it
       by value, below. *)
    IF form.mode = Mode.mVALUE
       AND NOT (proc # NIL AND IsExternalProcedure (proc)) THEN
      VAR formInfo: Info;  formT: MSIR.T;
      BEGIN
        Split (form, formInfo);
        formT := MSIRType.TranslateVar (formInfo.type);
        IF formT # NIL AND MSIR.IsLarge (formT) THEN
          RETURN LargeValueArg (form, formInfo, formT, actual);
        END;
      END;
    END;
    (* VALUE formal: compile the actual and coerce.  Special case: an open-array
       actual passed for a fixed-array VALUE formal (e.g. REF ARRAY OF Byte
       dereferenced → open array, passed to Block8-typed formal).  Compile
       returns the dope fat pointer {data_ptr, count}; we must extract the data
       pointer and load the fixed-array bytes from it (p292). *)
    VAR actVal := Expr.Compile (actual);
    BEGIN
      IF actVal # NIL
         AND MSIR.Kind (MSIR.ValueType (actVal)) = MSIR.TypeKind.OpenArray THEN
        VAR formInfo : Info;
            formT    : MSIR.T;
        BEGIN
          Split (form, formInfo);
          formT := MSIRType.TranslateVar (formInfo.type);
          IF formT # NIL AND MSIR.Kind (formT) = MSIR.TypeKind.FixedArray THEN
            (* its shape checked (m3tests r003), its rows repacked if the
               formal pads them (#1522), and its elements with the read
               barrier *)
            RETURN AssignStmt.FixedArrayValue (formInfo.type, actual, actVal);
          END;
        END;
      END;
      (* A VALUE ordinal is assigned to the formal: range-check it against
         the formal's type. *)
      IF actVal # NIL AND NOT form.hasError THEN
        VAR min, max: Target.Int;
        BEGIN
          IF Type.GetBounds (form.type, min, max) THEN
            actVal := CheckExpr.EmitChecks (actVal, actual, min, max,
                                                M3CG.RuntimeError.ValueOutOfRange);
          END;
        END;
      END;
      RETURN CoerceScalarArg (form, actual, actVal);
    END;
  END ArgValue;

PROCEDURE GenValueOpenArg (form: T;  actual: Expr.T): MSIR.Value =
  (* VALUE open-array formal: caller-side copy.
     Dispatch is based on the MSIR lvalue type, not the M3 type, because array
     constructors like ARRAY OF T{e1,...,en} can have M3 type ARRAY OF T (open)
     but an MSIR lvalue that is a flat [n x T] fixed array. *)
  VAR
    formType   := form.type;
    actType    := Type.Base (Expr.TypeOf (actual));
    formDepth  := OpenArrayType.OpenDepth (formType);
    actDepth   := OpenArrayType.OpenDepth (actType);
    ptrT       := MSIR.TPtr (MSIR.TVoid ());
    intT       := MSIR.TI (Target.Integer.size);
    szB        := M3RT.OA_sizes DIV Target.Byte  (* dope shape, D24 *);
    ipB        := Target.Integer.size DIV Target.Byte;
    flds       : REF ARRAY OF MSIR.Field;
    b          : MSIR.Block;
    dopeA, dataPtr, copyA : MSIR.Value;
    innerT, indexT, eltT  : Type.T;
    cnt        : Target.Int;
    cntI       : INTEGER;
    totalElts  : INTEGER;
    eltMsirT   : MSIR.T;
    eltPackBits: INTEGER;
    totalBytes : INTEGER;
    lval       : MSIR.Value;
    lvalT      : MSIR.T;
    lvalEltT   : MSIR.T;
  BEGIN
    IF actDepth > 0 THEN
      (* M3 type says open actual.  Get the lvalue first and check MSIR layout. *)
      lval := Expr.CompileLValue (actual);
      IF lval = NIL THEN RETURN NIL END;
      lvalT := MSIR.ValueType (lval);
      lvalEltT := NIL;
      IF MSIR.Kind (lvalT) = MSIR.TypeKind.Ptr THEN
        lvalEltT := MSIR.EltType (lvalT);
      END;
      IF lvalEltT # NIL AND MSIR.Kind (lvalEltT) = MSIR.TypeKind.FixedArray THEN
        (* The actual's MSIR lvalue is a flat fixed array (e.g., an array
           constructor ARRAY OF T{e1,...,en} whose M3 type appears open).
           Walk the MSIR type to get per-dimension lengths. *)
        VAR dimSizes := NEW (REF ARRAY OF INTEGER, formDepth);
        BEGIN
          eltPackBits := OpenArrayType.EltPack (formType);
          IF NOT ArrayExpr.FlatSizes (lval, actual, 0, eltPackBits,
                                          dimSizes^) THEN
            RETURN NIL;
          END;
          lval := ArrayExpr.FlatData (lval, dimSizes^, eltPackBits);
          IF lval = NIL THEN RETURN NIL END;
          totalElts := 1;
          FOR k := 0 TO formDepth - 1 DO
            totalElts := totalElts * dimSizes[k];
          END;
          (* An empty constructor copies no bytes and has length 0; the copy
             has room for an element all the same.  Elements under a byte are
             copied as the bytes that hold them. *)
          totalBytes := (totalElts * eltPackBits + Target.Byte - 1)
                          DIV Target.Byte;
          b := MSIRBuilder.CurrentBlock ();
          IF eltPackBits MOD Target.Byte = 0 THEN
            eltMsirT := MSIRType.Translate (
                          OpenArrayType.NonopenEltType (formType));
          ELSE
            eltMsirT := NIL;
          END;
          IF eltMsirT # NIL THEN
            copyA := MSIR.BuildAlloca (b, "", eltMsirT);
            IF totalElts > 1 THEN MSIR.AllocaSetCount (copyA, totalElts) END;
          ELSE
            copyA := MSIR.BuildAlloca (b, "", MSIR.TI (Target.Byte));
            IF totalBytes > 1 THEN MSIR.AllocaSetCount (copyA, totalBytes) END;
          END;
          MSIRBuilder.EmitMemcpy (copyA, lval, totalBytes,
                                      MSIRType.CopyUnit (formType));
          IF eltPackBits MOD Target.Byte = 0 AND totalElts > 0
             AND Expr.CopyNeedsBarrier (actual) THEN
            MSIRBuilder.EmitLoadBlock (
              copyA,
              MSIRType.BlockMap (OpenArrayType.NonopenEltType (formType)),
              MSIR.ConstInt (MSIR.TI (Target.Integer.size), totalElts),
              eltPackBits DIV Target.Byte);
          END;
          flds := NEW (REF ARRAY OF MSIR.Field, 1 + formDepth);
          flds[0] := MSIR.Field {name := "", type := ptrT};
          FOR k := 0 TO formDepth - 1 DO
            flds[1 + k] := MSIR.Field {name := "", type := intT};
          END;
          b     := MSIRBuilder.CurrentBlock ();
          dopeA := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
          MSIR.BuildStore (b, copyA, MSIRBuilder.BuildPtrByteOff (b, "", dopeA, 0));
          FOR k := 0 TO formDepth - 1 DO
            MSIR.BuildStore (b, MSIR.ConstInt (intT, dimSizes[k]),
                             MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                          szB + ipB * k));
          END;
          RETURN dopeA;
        END;
      ELSE
        (* Genuine open actual: lval points to a dope vector. *)
        VAR dopeAddr := lval;
            b2       : MSIR.Block;
            dims     : REF ARRAY OF MSIR.Value;
            nDynDims := MIN (formDepth, actDepth);
            totalEltsDyn, totalBytesDyn, srcDataPtr : MSIR.Value;
            eltSizeBytes  : INTEGER;
            innerT2  : Type.T;  ix2, et2 : Type.T;
            cnt2     : Target.Int;  cntI2 : INTEGER;
        BEGIN
          b2 := MSIRBuilder.CurrentBlock ();
          srcDataPtr := MSIR.BuildLoad (b2, "", ptrT,
                          MSIRBuilder.BuildPtrByteOff (b2, "", dopeAddr, 0));
          dims := NEW (REF ARRAY OF MSIR.Value, formDepth);
          (* Load the dynamic dims from the actual dope. *)
          FOR k := 0 TO nDynDims - 1 DO
            dims[k] := MSIR.BuildLoad (b2, "", intT,
                         MSIRBuilder.BuildPtrByteOff (b2, "", dopeAddr,
                                                      szB + ipB * k));
          END;
          IF actDepth < formDepth THEN
            (* Partial depth: inner dims are fixed; extract from M3 type. *)
            innerT2 := actType;
            FOR k := 0 TO actDepth - 1 DO
              EVAL ArrayType.Split (innerT2, ix2, et2);  innerT2 := et2;
            END;
            FOR k := actDepth TO formDepth - 1 DO
              IF NOT ArrayType.Split (innerT2, ix2, et2) THEN RETURN NIL END;
              cnt2 := Type.Number (ix2);
              IF NOT TInt.ToInt (cnt2, cntI2) THEN RETURN NIL END;
              dims[k] := MSIR.ConstInt (intT, cntI2);
              innerT2  := et2;
            END;
          END;
          totalEltsDyn := dims[0];
          FOR k := 1 TO formDepth - 1 DO
            totalEltsDyn := MSIR.BuildIMul (b2, "", totalEltsDyn, dims[k]);
          END;
          (* Bit-accurate byte count: sub-byte element packs (BITS 4 etc.) made
             the old  EltPack DIV Byte  factor ZERO, so the copy buffer and
             memcpy were empty (p277 OArrsInOArr).  bytes = (elts*pack + 7)/8. *)
          eltSizeBytes := OpenArrayType.EltPack (formType);   (* bits here *)
          IF eltSizeBytes MOD Target.Byte = 0 THEN
            totalBytesDyn := MSIR.BuildIMul (b2, "", totalEltsDyn,
                               MSIR.ConstInt (intT, eltSizeBytes DIV Target.Byte));
          ELSE
            totalBytesDyn := MSIR.BuildILShr (b2, "",
                               MSIR.BuildIAdd (b2, "",
                                 MSIR.BuildIMul (b2, "", totalEltsDyn,
                                   MSIR.ConstInt (intT, eltSizeBytes)),
                                 MSIR.ConstInt (intT, Target.Byte - 1)),
                               MSIR.ConstInt (intT, 3));
          END;
          (* A dynamic-sized copy goes on the heap
             (Variable.CopyOpenArray), not the stack, whose size is
             unbounded here and whose threads' stacks are small. *)
          RETURN Variable.CopyOpenArray (form.refType, dims^, srcDataPtr,
                                             totalBytesDyn,
                                             MSIRType.CopyUnit (formType));
        END;
      END;
    END;

    (* Fixed-actual path (actDepth = 0): static element count from M3 type. *)
    totalElts := 1;
    innerT    := actType;
    FOR k := 0 TO formDepth - 1 DO
      IF NOT ArrayType.Split (innerT, indexT, eltT) THEN
        MSIRBuilder.Abandon ("VALUE open-array: cannot split array type");
        RETURN NIL;
      END;
      cnt := Type.Number (indexT);
      IF NOT TInt.ToInt (cnt, cntI) THEN
        MSIRBuilder.Abandon ("VALUE open-array: element count out of INTEGER range");
        RETURN NIL;
      END;
      totalElts := totalElts * cntI;
      innerT    := eltT;
    END;
    eltMsirT := MSIRType.Translate (innerT);
    IF eltMsirT = NIL THEN
      MSIRBuilder.Abandon ("VALUE open-array: unsupported element type");
      RETURN NIL;
    END;
    eltPackBits := OpenArrayType.EltPack (formType);
    IF totalElts < 1 THEN totalElts := 1 END;
    (* Bit-accurate: sub-byte packs made  pack DIV Byte  zero (p277). *)
    totalBytes := (totalElts * eltPackBits + Target.Byte - 1) DIV Target.Byte;

    dataPtr := Expr.CompileLValue (actual);
    IF dataPtr = NIL THEN RETURN NIL END;
    IF ArrayType.LayoutsDiffer (formType, actType) THEN
      (* rows of elements under a byte, padded in the actual and side by
         side in the formal (#1522): the copy is of the elements repacked *)
      VAR sizes := NEW (REF ARRAY OF INTEGER, formDepth);
      BEGIN
        innerT := actType;
        FOR k := 0 TO formDepth - 1 DO
          EVAL ArrayType.Split (innerT, indexT, eltT);
          EVAL TInt.ToInt (Type.Number (indexT), sizes[k]);
          innerT := eltT;
        END;
        dataPtr := ArrayExpr.FlatData (dataPtr, sizes^, eltPackBits);
        IF dataPtr = NIL THEN RETURN NIL END;
      END;
    END;

    b     := MSIRBuilder.CurrentBlock ();
    copyA := MSIR.BuildAlloca (b, "", eltMsirT);
    IF totalElts > 1 THEN MSIR.AllocaSetCount (copyA, totalElts) END;
    MSIRBuilder.EmitMemcpy (copyA, dataPtr, totalBytes,
                                MSIRType.CopyUnit (formType));
    IF eltPackBits MOD Target.Byte = 0 AND Expr.CopyNeedsBarrier (actual) THEN
      MSIRBuilder.EmitLoadBlock (
        copyA, MSIRType.BlockMap (OpenArrayType.NonopenEltType (formType)),
        MSIR.ConstInt (MSIR.TI (Target.Integer.size), totalElts),
        eltPackBits DIV Target.Byte);
    END;

    flds := NEW (REF ARRAY OF MSIR.Field, 1 + formDepth);
    flds[0] := MSIR.Field {name := "", type := ptrT};
    FOR k := 0 TO formDepth - 1 DO
      flds[1 + k] := MSIR.Field {name := "", type := intT};
    END;
    b     := MSIRBuilder.CurrentBlock ();
    dopeA := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
    MSIR.BuildStore (b, copyA, MSIRBuilder.BuildPtrByteOff (b, "", dopeA, 0));
    innerT := actType;
    FOR k := 0 TO formDepth - 1 DO
      IF NOT ArrayType.Split (innerT, indexT, eltT) THEN RETURN NIL END;
      cnt := Type.Number (indexT);
      IF NOT TInt.ToInt (cnt, cntI) THEN RETURN NIL END;
      MSIR.BuildStore (b,
                       MSIR.ConstInt (intT, cntI),
                       MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                    szB + ipB * k));
      innerT := eltT;
    END;
    RETURN dopeA;
  END GenValueOpenArg;

PROCEDURE GenOpenArg (form: T;  actual: Expr.T): MSIR.Value =
  (* Build a dope vector on the stack when a fixed array is passed to an
     open-array formal, and return a pointer to it.  When the actual is
     already open at the required depth, return its Expr.CompileLValue. *)
  VAR
    formType  := form.type;
    actType   := Type.Base (Expr.TypeOf (actual));
    formDepth := OpenArrayType.OpenDepth (formType);
    actDepth  := OpenArrayType.OpenDepth (actType);
    ptrT      := MSIR.TPtr (MSIR.TVoid ());
    intT      := MSIR.TI (Target.Integer.size);
    szB       := M3RT.OA_sizes DIV Target.Byte  (* dope shape, D24 *);
    ipB       := Target.Integer.size DIV Target.Byte;
    flds      : REF ARRAY OF MSIR.Field;
    b         : MSIR.Block;
    dopeA, dataPtr : MSIR.Value;
    innerT, indexT, eltT : Type.T;
    cnt  : Target.Int;
    cntI : INTEGER;
  BEGIN
    IF formDepth <= actDepth THEN
      VAR lval     : MSIR.Value;
          lvalT    : MSIR.T;
          lvalEltT : MSIR.T;
          cont     : MSIR.Value;  (* heap object holding the actual *)
      BEGIN
        lval := Expr.HeapLValue (actual, cont);
        IF lval = NIL THEN RETURN NIL END;
        (* VAR open-array formal over a heap actual: dirty the container at
           the call site (see EmitArg's mVAR case) — the callee stores
           elements through the dope with no container in sight. *)
        IF form.mode = Mode.mVAR THEN
          VAR vInfo: Type.Info;
          BEGIN
            IF cont # NIL THEN
              EVAL Type.CheckInfo (Expr.TypeOf (actual), vInfo);
              IF vInfo.isTraced THEN
                MSIR.BuildGcDirty (MSIRBuilder.CurrentBlock (), cont);
              END;
            END;
          END;
        END;
        lvalT    := MSIR.ValueType (lval);
        lvalEltT := NIL;
        IF MSIR.Kind (lvalT) = MSIR.TypeKind.Ptr THEN
          lvalEltT := MSIR.EltType (lvalT);
        END;
        IF lvalEltT = NIL OR MSIR.Kind (lvalEltT) # MSIR.TypeKind.FixedArray THEN
          RETURN lval;  (* genuine dope vector pointer, pass as-is *)
        END;
        (* A constructor or constant of open type laid out flat, with no
           dope: build one.  A named constant's has a home in the module, as
           the C back end lays out constant open values (p269's
           CheckConstOpenness counts on a dope that is not on the stack). *)
        RETURN ArrayExpr.DopeOverFlat (
                 lval, actual, 0, formDepth, OpenArrayType.EltPack (formType),
                 static := Expr.ConstValue (actual) # NIL
                           AND NamedExpr.Is (actual));
      END;
    END;
    flds := NEW (REF ARRAY OF MSIR.Field, 1 + formDepth);
    flds[0] := MSIR.Field {name := "", type := ptrT};
    FOR k := 0 TO formDepth - 1 DO
      flds[1 + k] := MSIR.Field {name := "", type := intT};
    END;
    b     := MSIRBuilder.CurrentBlock ();
    dopeA := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
    IF actDepth > 0 THEN
      (* Partial coercion: actual is open at actDepth < formDepth.
         Load the data ptr and actDepth dynamic dim counts from the existing
         dope, then append the static counts from the inner fixed type. *)
      VAR dopeAddr := Expr.CompileLValue (actual); BEGIN
        IF dopeAddr = NIL THEN RETURN NIL END;
        IF ArrayExpr.IsFlat (dopeAddr) THEN
          (* A constructor or constant of open type laid out flat, with no
             dope to read (ARRAY OF A3 {a, b} for ARRAY OF ARRAY OF
             INTEGER): all the sizes are in its layout. *)
          RETURN ArrayExpr.DopeOverFlat (
                   dopeAddr, actual, 0, formDepth,
                   OpenArrayType.EltPack (formType),
                   static := Expr.ConstValue (actual) # NIL
                             AND NamedExpr.Is (actual));
        END;
        b := MSIRBuilder.CurrentBlock ();
        dataPtr := MSIR.BuildLoad (b, "", ptrT,
                     MSIRBuilder.BuildPtrByteOff (b, "", dopeAddr, 0));
        MSIR.BuildStore (b, dataPtr, MSIRBuilder.BuildPtrByteOff (b, "", dopeA, 0));
        FOR k := 0 TO actDepth - 1 DO
          VAR dim := MSIR.BuildLoad (b, "", intT,
                       MSIRBuilder.BuildPtrByteOff (b, "", dopeAddr,
                                                    szB + ipB * k));
          BEGIN
            MSIR.BuildStore (b, dim,
                             MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                          szB + ipB * k));
          END;
        END;
        innerT := actType;
        FOR k := 0 TO actDepth - 1 DO
          IF NOT OpenArrayType.Split (innerT, innerT) THEN RETURN NIL END;
        END;
        FOR k := actDepth TO formDepth - 1 DO
          IF NOT ArrayType.Split (innerT, indexT, eltT) THEN RETURN NIL END;
          cnt := Type.Number (indexT);
          IF NOT TInt.ToInt (cnt, cntI) THEN RETURN NIL END;
          MSIR.BuildStore (b,
                           MSIR.ConstInt (intT, cntI),
                           MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                        szB + ipB * k));
          innerT := eltT;
        END;
      END;
    ELSE
      IF form.mode # Mode.mVAR AND Expr.IsMisaligned (actual) THEN
        VAR v := Expr.Compile (actual);
        BEGIN
          IF v = NIL THEN RETURN NIL END;
          b := MSIRBuilder.CurrentBlock ();
          dataPtr := MSIR.BuildAlloca (b, "", MSIR.ValueType (v));
          MSIR.BuildStore (b, v, dataPtr);
        END;
      ELSE
        dataPtr := Expr.CompileLValue (actual);
      END;
      IF dataPtr = NIL THEN RETURN NIL END;
      b := MSIRBuilder.CurrentBlock ();
      MSIR.BuildStore (b, dataPtr, MSIRBuilder.BuildPtrByteOff (b, "", dopeA, 0));
      innerT := actType;
      FOR k := 0 TO formDepth - 1 DO
        IF NOT ArrayType.Split (innerT, indexT, eltT) THEN RETURN NIL END;
        cnt := Type.Number (indexT);
        IF NOT TInt.ToInt (cnt, cntI) THEN RETURN NIL END;
        MSIR.BuildStore (b,
                         MSIR.ConstInt (intT, cntI),
                         MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                      szB + ipB * k));
        innerT := eltT;
      END;
    END;
    RETURN dopeA;
  END GenOpenArg;

BEGIN
  debug := RTParams.IsPresent ("m3front-debug-formal");
END Formal.
