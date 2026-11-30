(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Formal.m3                                             *)
(* Last modified on Tue May 23 15:42:16 PDT 1995 by kalsow     *)
(*      modified on Fri Nov  9 20:39:07 1990 by muller         *)

MODULE Formal;

IMPORT M3, M3ID, CG, Value, ValueRep, Type, Error, Expr, ProcType;
IMPORT KeywordExpr, OpenArrayType, RefType, CheckExpr, PackedType;
IMPORT ArrayType, ArrayExpr, SetType, Host, NarrowExpr, NamedExpr, M3Buf, Tracer;
IMPORT Module, Variable, Procedure, UserProc, Target, M3RT, RunTyme;
IMPORT RTIO, RTParams;
IMPORT MSIR, MSIRBuilder, MSIRType, MSIREmit, TInt, Fmt;

VAR debug := FALSE;
VAR constDopeSeq := 0;  (* unique names for static const-actual dopes *)

TYPE
  T = Value.T BRANDED OBJECT 
        offset   : INTEGER    := 0;
        type     : Type.T     := NIL; (* only written once, not lowered, to retain NamedType *)
        repType  : Type.T     := NIL;
        dfault   : Expr.T     := NIL;
        refType  : Type.T     := NIL; (* Needed to copy an open array. *)
        tempCGVal: CG.Val     := NIL;
        cg_type  : CG.TypeUID := 0;
        mode     : Mode       := FIRST (Mode);
        kind     : Type.Class := FIRST (Type.Class);
        trace    : Tracer.T   := NIL;
        openArray: BOOLEAN    := FALSE;
        hasError : BOOLEAN    := FALSE;
      OVERRIDES
        typeCheck   := Check;
        set_globals := SetGlobals;
        load        := Load;
        declare     := ValueRep.Never;
        const_init  := ValueRep.NoInit;
        need_init   := ValueRep.Never;
        lang_init   := Compile;

        user_init   := ValueRep.NoInit;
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
(* Only for a formal of a procedure type or an imported procedure. *)
  VAR
    t        : T := formal;
    mtype    : CG.Type;
    size     : CG.Size;
    align    : CG.Alignment;
    info     : Type.Info;
    typename := M3ID.NoID;
    indirect := FALSE;
    trace    := 0;
  BEGIN
    IF (types_only) THEN
      trace := trace * 10 + 1;
      Compile (t);
      t.cg_type := Type.GlobalUID (TypeOf (t));
    END;

    indirect := t.mode # Mode.mVALUE OR t.openArray;

    IF types_only OR NOT indirect THEN
      Type.Typename (TypeOf (t), typename);
    END;

    IF (types_only) THEN
      IF indirect THEN (* lo-level pass by reference. *)
        CG.Declare_typename (t.cg_type, typename);
        t.cg_type := CG.Declare_indirect (t.cg_type, typename);
      END;
    ELSIF (param) THEN
      trace := trace * 10 + 2;
      IF indirect THEN (* lo-level pass by reference. *)
        trace := trace * 10 + 3;
        size  := Target.Address.size;
        align := Target.Address.align;
        mtype := CG.Type.Addr;
        (* typename handled above in declare_indirect;
         * specifying it here would miss the indirection *)
      ELSE (* lo-level pass by value. *)
        trace := trace * 10 + 4;
        EVAL Type.CheckInfo (TypeOf (t), info);
        size  := info.size;
        align := info.alignment;
        mtype := info.mem_type;
      END;

      EVAL CG.Declare_param (t.name, size, align, mtype,
                             t.cg_type, in_memory := FALSE, up_level := FALSE,
                             f := CG.Maybe, typename := typename);
    ELSE (* This is part of debug info for a signature. *)

      IF debug THEN
        RTIO.PutText ("Formal.EmitDeclaration Declare_formal name:");
        RTIO.PutText (M3ID.ToText (t.name));
        RTIO.PutText ("\n");
        RTIO.Flush ();
      END;

      CG.Declare_formal (t.name, t.cg_type, typename);
    END;
  END EmitDeclaration;

(*EXPORTED*)
PROCEDURE HasClosure (formal: Value.T): BOOLEAN =
  BEGIN
    TYPECASE formal OF
    | NULL => RETURN FALSE;
    | T(t) => RETURN (t.mode # Mode.mVAR)
                 AND ((t.kind = Type.Class.Procedure)
                      OR ProcType.Is (Type.Base (TypeOf (t))));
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
PROCEDURE Load (t: T) =
  VAR useOK: BOOLEAN;
  BEGIN
    IF (t.dfault = NIL) THEN
      Error.ID (t.name, "Unsupplied formal has no default value (2.2.8)");
    END;
    useOK := Expr.CheckUseFailure (t.dfault);
    IF useOK THEN
      Expr.Prep (t.dfault);
      Expr.Compile (t.dfault);
    END;
  END Load;

(* Externally dispatched-to: *)
PROCEDURE Compile (t: T) =
  VAR dfaultTyp: Type.T;
  BEGIN
    Type.Compile (TypeOf (t));
    Type.Compile (RepTypeOf (t));
    Type.Compile (t.refType);
    dfaultTyp := Expr.TypeOf (t.dfault);
    Type.Compile (dfaultTyp);
    IF ArrayExpr.IsAnon (t.dfault) AND Module.IsInterface () THEN
      (* Get the static value into this interface, while we are in it,
         so it can be referred-to from other units. *)
      Expr.Prep (t.dfault);
      Expr.Compile (t.dfault, StaticOnly := TRUE);
    END;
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
              Expr.NeedsAddress (actualExpr);
            ELSE (* Type.IsAssignable (t, actSemType), pass by value. *)
              (* we'll make a copy when it's generated *)
            END;
        END; (*case*)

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

PROCEDURE PrepBarrieredCopy (formVal: T;  actExpr: Expr.T): CG.Val =
  (* Copy the structured actual 'actExpr' of a VALUE or by-value READONLY
     formal, which is not open, into a temporary, with the read barrier on
     the references the copy loads, and return the temporary's address.
     The barrier is a call, so the copy is made here, before the call's
     parameters are passed. *)
  VAR
    info: Type.Info;
    actRepType := Expr.RepTypeOf (actExpr);
    tmp: CG.Var;
  BEGIN
    EVAL Type.CheckInfo (formVal.repType, info);
    tmp := CG.Declare_temp (info.size, info.alignment, CG.Type.Struct,
                            in_memory := TRUE);
    CG.Load_addr_of (tmp, 0, info.alignment);
    Expr.Compile (actExpr);
    RedepthArray (formVal.repType, actRepType, 0);
    RunTyme.EmitCopy (formVal.repType, info.size, overlap := FALSE,
                      barrier := TRUE);
    CG.Load_addr_of (tmp, 0, info.alignment);
    RETURN CG.Pop ();
  END PrepBarrieredCopy;

(*EXPORTED*)
PROCEDURE PrepArg (formal: Value.T; actExpr: Expr.T) =
  VAR formVal: T := formal;
  VAR actRepType, actSemType: Type.T;
  VAR actStaticSize: INTEGER (* Excluding dope. *);
  VAR typeOKForByRef: BOOLEAN;
  BEGIN
    formVal.hasError := FALSE;
    formVal.tempCGVal := NIL;
      (* ^We could be reusing formVal, after a previous call. *)
    ArrayExpr.NoteTargetType (actExpr, formVal.type);

    CASE formVal.mode OF
    | Mode.mVALUE =>
        Expr.Prep (actExpr);
        IF Type.IsStructured (formVal.repType)
           AND NOT OpenArrayType.Is (formVal.repType)
           AND NOT RequiresFetch (formVal, actExpr)
           AND Expr.CopyNeedsBarrier (actExpr) THEN
          formVal.tempCGVal := PrepBarrieredCopy (formVal, actExpr);
        END;

    | Mode.mVAR =>
        (* Pass by reference. *)
        IF NOT Expr.IsDesignator (actExpr)
           OR NOT Expr.IsWritable (actExpr, traced := TRUE)
           OR PackedType.Is (actSemType)
        THEN (* Just error recovery. *)
          formVal.hasError := TRUE;
        ELSIF RequiresFetch (formVal, actExpr)
        THEN
          Error.ID (formVal.name,
            "CM3 restriction: non-byte-aligned value cannot be passed VAR"
            & " (2.3.2)");
          formVal.hasError := TRUE;
        ELSE
          Expr.PrepLValue (actExpr, traced := TRUE);
        END;

    | Mode.mREADONLY =>
        actSemType := Expr.SemTypeOf (actExpr);
        typeOKForByRef (* Already know it's assignable. *)
          := Type.IsEqual (formVal.type, actSemType, NIL)
             OR ( ArrayType.Is (* Strips packed. *) (formVal.type) 
                  AND ArrayType.Is (actSemType)
                  AND NOT PackedType.Is (actSemType)
                );
        IF typeOKForByRef THEN
          IF PackedType.Is (actSemType) THEN
            Error.Info
              ("CM3 exception: Packed-typed actual to READONLY formal "
               & "is passed by value." );
            typeOKForByRef := FALSE;
          END
        END;
        IF typeOKForByRef AND Expr.IsDesignator (actExpr)
        THEN (* Pass by reference. *)
          IF RequiresFetch (formVal, actExpr)
          THEN
            Error.ID (formVal.name,
              "CM3 restriction: non-byte-aligned value cannot be passed READONLY"
              & " by reference (2.3.2)");
            formVal.hasError := TRUE;
          ELSE
            Expr.PrepLValue (actExpr, traced := FALSE);
          END;
        ELSIF typeOKForByRef AND Expr.IsAnonConstructor (actExpr)
        THEN (* Pass by reference but do not treat as LValue. *)
          IF RequiresFetch (formVal, actExpr) THEN
            Error.ID (formVal.name,
              "CM3 restriction: non-byte-aligned value cannot be passed READONLY"
              & " by reference (2.3.2)");
            formVal.hasError := TRUE;
          ELSE
            Expr.Prep (actExpr) (* Do not treat as LValue. *);
          END;
        ELSE (* Pass by value. Lo-level: make a copy here at the call site and
                pass it by reference. *)
          Expr.Prep (actExpr);
          actStaticSize := Expr.StaticSize (actExpr);
          IF RequiresFetch (formVal, actExpr)
             OR SetType.IsSmallSet (formVal.repType)
             OR NOT OpenArrayType.Is (formVal.repType)
             OR actStaticSize >= 0 (* static, if empty *)
          THEN (* Static size. *)
            IF Type.IsStructured (formVal.repType)
               AND NOT RequiresFetch (formVal, actExpr)
               AND NOT SetType.IsSmallSet (formVal.repType)
               AND Expr.CopyNeedsBarrier (actExpr) THEN
              IF NOT OpenArrayType.Is (formVal.repType) THEN
                formVal.tempCGVal := PrepBarrieredCopy (formVal, actExpr);
              ELSE
                actRepType := Expr.RepTypeOf (actExpr);
                Expr.Compile (actExpr);
                RedepthArray (formVal.repType, actRepType, actStaticSize,
                              barrier := TRUE);
                formVal.tempCGVal := CG.Pop ();
              END;
            END;
          ELSE (* Must make a dynamic-sized copy in a heap-allocated temp. *)
            actRepType := Expr.RepTypeOf (actExpr);
            (* ^May be a BITS-FOR, type, but only if actExpr is a field or element. *)
            Expr.Compile (actExpr);
            RedepthArray (formVal.repType, actRepType, 0);
            Variable.CopyOpenArray (actRepType, formVal.refType);
            formVal.tempCGVal := CG.Pop();
          END;
        END (*IF*) 
    END (*CASE*);
  END PrepArg;

(*EXPORTED*)
PROCEDURE EmitArg (proc: Expr.T;  formalVal: Value.T; actExpr: Expr.T) =
  VAR form: T := formalVal;
  VAR useOK: BOOLEAN;
  BEGIN
    useOK := Expr.CheckUseFailure (actExpr);
    IF NOT useOK THEN RETURN END;
    CASE form.kind OF
    | Type.Class.Error
        => <*ASSERT FALSE*>
    | Type.Class.Named, Type.Class.Packed
        => <*ASSERT FALSE*>
    | Type.Class.Integer, Type.Class.Enum, Type.Class.Subrange,
      Type.Class.Longint
        => GenOrdinal (form, actExpr);
    | Type.Class.Real, Type.Class.Longreal, Type.Class.Extended
        => GenFloat (form, actExpr);
    | Type.Class.Ref, Type.Class.Object, Type.Class.Opaque
        => GenReference (form, actExpr);
    | Type.Class.Procedure
        => GenProcedure (form, actExpr, proc);
    | Type.Class.Set
        => IF SetType.IsSmallSet (form.repType) THEN
             GenSmallSet (form, actExpr);
           ELSE
             GenStruct
               (form, actExpr, formIsArray := FALSE, formIsOpen := FALSE);
           END;
    | Type.Class.Record
        => GenStruct
             (form, actExpr, formIsArray := FALSE, formIsOpen := FALSE);
    | Type.Class.Array
        => GenStruct
             (form, actExpr, formIsArray := TRUE, formIsOpen := FALSE);
    | Type.Class.OpenArray
        => GenStruct
             (form, actExpr, formIsArray := TRUE, formIsOpen := TRUE);
    END;
  END EmitArg;

PROCEDURE GenScalarCopy (type: Type.T) =
(* PRE: A scalar of type 'type' is on top of CG stack. It is not bitpacked. *)
(* POST: TOS replaced by the address of a temp of type 'type' containing a copy. *)
  VAR tempVar: CG.Var;
  VAR typeInfo: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (Type.StripPacked (type), typeInfo);
    tempVar := CG.Declare_temp
      (typeInfo.size, typeInfo.alignment, typeInfo.mem_type, in_memory := TRUE);
    CG.Store (tempVar, 0, typeInfo.size, typeInfo.alignment, typeInfo.mem_type);
    CG.Load_addr_of (tempVar, 0, typeInfo.alignment);
  END GenScalarCopy;

PROCEDURE GenOrdinal (formVal: T;  actExpr: Expr.T) =
  VAR min, max: Target.Int;
  VAR actSemType: Type.T;
    (** VAR constant := Expr.ConstValue (actExpr); **)
  BEGIN
    (***
      -- we can't fold constant actExprs since they may have been precompiled
         and have allocated temporaries that still need to be freed ....
    IF (constant # NIL) THEN actExpr := constant END;
    ***)
    IF formVal.hasError THEN (* Error recovery. *)
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      CASE formVal.mode OF
      | Mode.mVALUE =>
          EVAL Type.GetBounds (formVal.type, min, max); (* Of formal. *)
          CheckExpr.EmitChecks (actExpr, min, max, CG.RuntimeError.ValueOutOfRange);
          CG.Pop_param (Type.CGType (formVal.type, in_memory := TRUE));
      | Mode.mVAR =>
          Expr.CompileAddress (actExpr, traced := TRUE);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);
      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          IF NOT Type.IsEqual (formVal.type, actSemType, NIL)
          THEN (* Pass by value. Could need bounds check. *)
            EVAL Type.GetBounds (formVal.type, min, max); (* Of formal. *)
            CheckExpr.EmitChecks
              (actExpr, min, max, CG.RuntimeError.ValueOutOfRange);
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          ELSIF NOT Expr.IsDesignator (actExpr) OR PackedType.Is (actSemType)
          THEN (* Same type, no bounds check needed, pass by value. *)
            Expr.Compile (actExpr);
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          ELSE (* Pass by ref. *)
            Expr.CompileAddress (actExpr, traced := FALSE);
            CG.Pop_param (CG.Type.Addr);
          END;
      END (*CASE*)
    END
  END GenOrdinal;

PROCEDURE GenFloat (formVal: T;  actExpr: Expr.T) =
  VAR actSemType: Type.T;
  BEGIN
    IF formVal.hasError THEN
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      <* ASSERT Expr.Alignment (actExpr) MOD Target.Byte = 0 *>
      CASE formVal.mode OF
      | Mode.mVALUE =>
          Expr.Compile (actExpr);
          CG.Pop_param (Type.CGType (formVal.type, in_memory := TRUE));
      | Mode.mVAR =>
          Expr.CompileAddress (actExpr, traced := TRUE);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);
      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          IF Expr.IsDesignator (actExpr)
             AND Type.IsEqual (formVal.type, actSemType, NIL)
             AND NOT PackedType.Is (actSemType) THEN
            Expr.CompileAddress (actExpr, traced := FALSE);
            CG.Pop_param (CG.Type.Addr);
          ELSE
            Expr.Compile (actExpr);
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          END;
      END;
    END (*CASE*)
  END GenFloat;

PROCEDURE GenReference (formVal: T;  actExpr: Expr.T) =
  VAR actSemType: Type.T;
  BEGIN
    IF formVal.hasError THEN
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      <* ASSERT Expr.Alignment (actExpr) MOD Target.Byte = 0 *>
      CASE formVal.mode OF
      | Mode.mVALUE =>
          Expr.Compile (actExpr);
          CG.Pop_param (Type.CGType (formVal.type, in_memory := TRUE));
      | Mode.mVAR =>
          Expr.CompileAddress (actExpr, traced := TRUE);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);
      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          IF Expr.IsDesignator (actExpr)
             AND Type.IsEqual (formVal.type, actSemType, NIL)
             AND NOT PackedType.Is (actSemType)
          THEN (* Pass by reference, lo-level too. *)
            Expr.CompileAddress (actExpr, traced := FALSE);
            CG.Pop_param (CG.Type.Addr);
          ELSE (* Pass by value.  Lo-level: copy and pass the copy by ref. *)
            Expr.Compile (actExpr);
            (* A reference actual could be a NARROW, which, by language
               definition, produces a non-designator, but Expr.Compile
               does not generate a copy, so we do it here.  Are there
               other non-designator reference cases that would not be
               aliasable, and thus not need a copy? *)
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          END;
      END (*CASE*);
    END;
  END GenReference;

PROCEDURE GenProcedure (formVal: T;  actExpr: Expr.T;  proc: Expr.T) =
  VAR actSemType: Type.T;
  BEGIN
    IF formVal.hasError THEN
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      <* ASSERT Expr.Alignment (actExpr) MOD Target.Byte = 0 *>
      CASE formVal.mode OF
      | Mode.mVALUE =>
          Expr.Compile (actExpr);
          GenClosure (actExpr, proc);
          CG.Pop_param (Type.CGType (formVal.type, in_memory := TRUE));
      | Mode.mVAR =>
          Expr.CompileAddress (actExpr, traced := TRUE);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);
      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          IF Expr.IsDesignator (actExpr)
             AND Type.IsEqual (formVal.type, actSemType, NIL)
             AND NOT PackedType.Is (actSemType) THEN
            Expr.CompileAddress (actExpr, traced := FALSE);
            CG.Pop_param (CG.Type.Addr);
          ELSE
            Expr.Compile (actExpr);
            GenClosure (actExpr, proc);
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          END;
      END (*CASE*);
    END;
  END GenProcedure;

PROCEDURE GenClosure (actExpr: Expr.T;  proc: Expr.T) =
  VAR tmp: CG.Var; proc_v: Value.T; n_elts: INTEGER;
    ASIZE := Target.Address.size;
  BEGIN
    IF RequiresClosure (actExpr, proc_v) THEN
      (* actExpr is a nested procedure literal passed by value *)
      IF IsExternalProcedure (proc) THEN
        Error.Warn (1, "passing nested procedure to external procedure");
      END;

      (* allocate space for the closure *)
      n_elts := (M3RT.CL_SIZE + ASIZE - 1) DIV ASIZE;
      tmp := CG.Declare_temp (M3RT.CL_SIZE, Target.Address.align,
                              CG.Type.Struct, in_memory := TRUE);

      (* and fill it in *)
      CG.Store_addr (tmp, M3RT.CL_proc);
      CG.Load_intt  (M3RT.CL_marker_value);
      CG.Store_int (Target.Integer.cg_type, tmp, M3RT.CL_marker);
      Procedure.LoadStaticLink (proc_v);
      CG.Store_addr (tmp, M3RT.CL_frame);
      CG.Load_addr_of (tmp,  0, Target.Address.align);
    END;
  END GenClosure;

PROCEDURE RequiresClosure (e: Expr.T;  VAR proc: Value.T): BOOLEAN =
  BEGIN
    RETURN UserProc.IsProcedureLiteral (e, proc) AND Procedure.IsNested (proc);
  END RequiresClosure;

PROCEDURE IsExternalProcedure (e: Expr.T): BOOLEAN =
  VAR proc: Value.T;
  BEGIN
    RETURN UserProc.IsProcedureLiteral (e, proc) AND Value.IsExternal (proc);
  END IsExternalProcedure;

PROCEDURE RequiresFetch
  (formVal: T; actExpr: Expr.T): BOOLEAN =
(* Not merely typed BITS-FOR and a field or element, but byte instructions
   cannot pass or copy it. *)
  VAR actSize: INTEGER;
  VAR formRepTypeInfo: Type.Info;

  BEGIN
    IF OpenArrayType.OpenDepth (Expr.SemTypeOf (actExpr)) > 0
    THEN (* Actual is open array. *) RETURN FALSE
    END;
    actSize := Expr.StaticSize (actExpr);
    IF actSize MOD Target.Byte # 0 THEN RETURN TRUE END;
    IF Expr.Alignment (actExpr) MOD Target.Byte # 0 THEN RETURN TRUE END;
    EVAL Type.CheckInfo (formVal.repType, formRepTypeInfo);
    IF OpenArrayType.OpenDepth (formVal.type) > 0
    THEN (* Formal is open array. *)
      RETURN Expr.Alignment (actExpr) < formRepTypeInfo.addr_align;
    ELSE
      IF Expr.Alignment (actExpr) < formRepTypeInfo.alignment THEN
        RETURN TRUE
      ELSIF actSize # formRepTypeInfo.size THEN
        RETURN TRUE
      ELSE RETURN FALSE
      END;
    END;
  END RequiresFetch;

PROCEDURE CompileNCopyStructWInWord
  (formVal: T; actExpr:Expr.T; actSize: INTEGER) =
  (* Compile and copy a struct that lies within a word, leaving the address
     of the copy on top of the CG stack.  The original struct may be bitpacked.
     The copy will be word-aligned. *)
  VAR actTempVar: CG.Var;
  BEGIN
    actTempVar := CG.Declare_temp
       (Target.Word.size, Target.Word.align, Target.Word.cg_type,
        in_memory := TRUE);
    IF formVal.hasError THEN
      CG.Load_intt (0);
    ELSE
      Expr.Compile (actExpr);
      <* ASSERT actSize <= Target.Word.size *>
      IF Type.IsStructured (formVal.type) THEN
        CG.Load_indirect (Target.Word.cg_type, 0, actSize);
      END;
    END;
    CG.Store_int (Target.Word.cg_type, actTempVar);
    IF Target.endian = Target.Endian.Big
    THEN
      CG.Load_intt (Target.Word.size - actSize);
      CG.Shift_left (Target.Word.cg_type);
    END;
    CG.Load_addr_of (actTempVar, 0, Target.Word.align);
  END CompileNCopyStructWInWord;

PROCEDURE GenSmallSet (formVal: T;  actExpr: Expr.T) =
  VAR actSemType: Type.T;
  BEGIN
    IF formVal.hasError THEN (* Error recovery. *)
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      CASE formVal.mode OF
      | Mode.mVALUE =>
          Expr.Compile (actExpr);
          CG.Pop_param (Type.CGType (formVal.type, in_memory := TRUE));
      | Mode.mVAR =>
          Expr.CompileAddress (actExpr, traced := TRUE);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);
      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          IF Type.IsEqual (formVal.type, actSemType, NIL)
             AND Expr.IsDesignator (actExpr)
             AND NOT PackedType.Is (actSemType)
          THEN (* Pass by ref. *)
            Expr.CompileAddress (actExpr, traced := FALSE);
            CG.Pop_param (CG.Type.Addr);
          ELSE (* Pass by value, lo-level: copy by reference. *)
            Expr.Compile (actExpr);
            GenScalarCopy (formVal.type);
            CG.Pop_param (CG.Type.Addr);
          END;
      END (*CASE*)
    END
  END GenSmallSet;

PROCEDURE GenStruct
  (formVal: T; actExpr: Expr.T; formIsArray, formIsOpen: BOOLEAN) =
  VAR actSemType, actRepType: Type.T;
  VAR actTempVar: CG.Var;
  VAR actRepTypeInfo: Type.Info;
  VAR formRepTypeInfo: Type.Info;
  VAR actStaticSize: INTEGER (* Excluding dope. *);
  VAR typeOKForByRef: BOOLEAN := FALSE;
  BEGIN
    IF formVal.hasError THEN
      CG.Load_nil ();
      CG.Pop_param (CG.Type.Addr);
    ELSE
      actRepType := Expr.RepTypeOf (actExpr);
      (* ^May be a BITS-FOR, type, but only if actExpr is a field or element. *)
      EVAL Type.CheckInfo (actRepType, actRepTypeInfo);
      EVAL Type.CheckInfo (formVal.repType, formRepTypeInfo);

      CASE formVal.mode OF
      | Mode.mVALUE =>
          IF formVal.tempCGVal # NIL THEN
            (* PrepArg made the copy, with its read barrier. *)
            CG.Push (formVal.tempCGVal);
            CG.Free (formVal.tempCGVal);
            formVal.tempCGVal := NIL;
          ELSE
            IF RequiresFetch (formVal, actExpr)
            THEN (* Actual is bitpacked, which implies not open array.
                    Formal is never bitpacked, but could be open. *)
              (* Make a byte-aligned copy of bitpacked struct,
                 and pass it by value. *)
              CompileNCopyStructWInWord (formVal, actExpr, actRepTypeInfo.size);
            ELSE (* No bit packing. *)
              Expr.Compile (actExpr);
            END;
            RedepthArray (formVal.repType, actRepType, 0);
          END;
          IF formIsOpen
          THEN (* Pass address.  Copy will be made by callee prolog. *)
            CG.Pop_param (CG.Type.Addr);
          ELSE
            Type.Compile (formVal.repType);
            CG.Pop_struct
              (Type.GlobalUID (formVal.repType), formRepTypeInfo.size,
               formRepTypeInfo.alignment);
          END;

      | Mode.mVAR =>
          <* ASSERT formVal.tempCGVal = NIL *>
          Expr.CompileAddress (actExpr, traced := TRUE);
          RedepthArray (formVal.repType, actRepType, 0);
          CG.Pop_param (CG.Type.Addr);
          Expr.NoteWrite (actExpr);

      | Mode.mREADONLY =>
          actSemType := Expr.TypeOf (actExpr);
          typeOKForByRef
            := (formIsArray
                 OR Type.IsEqual (formVal.type, actSemType, NIL)
               ) AND NOT PackedType.Is (actSemType);
          IF typeOKForByRef AND Expr.IsDesignator (actExpr)
          THEN (* Pass by reference (2.3.2).  Lo-level, pass by ref also. *)
            <* ASSERT formVal.tempCGVal = NIL *>
            Expr.CompileAddress (actExpr, traced := FALSE);
            RedepthArray (formVal.repType, actRepType, 0);
            CG.Pop_param (CG.Type.Addr);

          ELSIF typeOKForByRef AND Expr.IsAnonConstructor (actExpr)
             (* ^A constructor need not be a designator to avoid copying.
                This includes function results; constructors; and fields,
                elements, and SUBARRAYs thereof.  Any of these need not be
                copied because this will be its only use.  The formal will
                become a designator (per 2.6.3), but this is OK because it
                will be stored in memory.  This makes it possible to test
                where a constant open array constructor has placed its dope. *)
          THEN (* Pass by reference (2.3.2).  Lo-level, pass by ref too, but
                  do not treat as LValue. *)
            <* ASSERT formVal.tempCGVal = NIL *>
            Expr.Compile (actExpr);
            RedepthArray (formVal.repType, actRepType, 0);
            CG.Pop_param (CG.Type.Addr);

          ELSE (* Pass by value (2.3.2).  Lo-level, pass a copy by reference. *)
            IF formVal.tempCGVal # NIL THEN
              (* PrepArg made the copy: with its read barrier, or of
                 dynamic size in the heap. *)
              CG.Push (formVal.tempCGVal);
              CG.Free (formVal.tempCGVal);
              formVal.tempCGVal := NIL;
              CG.Pop_param (CG.Type.Addr);
            ELSIF RequiresFetch (formVal, actExpr)
               (* ^Actual is bitpacked, which implies it is not an open array.
                  Formals are never bitpacked. *)
            THEN
              <* ASSERT formVal.tempCGVal = NIL *>
              (* Copy within-word value and pass it by reference. *)
              CompileNCopyStructWInWord (formVal, actExpr, actRepTypeInfo.size);
              RedepthArray (formVal.repType, actRepType, 0)
                (* ^Formal could be open. *);
              CG.Pop_param (CG.Type.Addr);
            ELSE (* Actual is byte-sized and aligned.  Pass by value (2.3.2).
                    At lo-level, pass a copy by reference. *)
              IF NOT OpenArrayType.Is (formVal.repType)
              THEN (* Formal gives static size for the copy.
                      Could be any kind of struct. *)
                <* ASSERT formVal.tempCGVal = NIL *>
                actTempVar := CG.Declare_temp
                  (formRepTypeInfo.size, formRepTypeInfo.alignment,
                   CG.Type.Struct, in_memory := TRUE);
                (* ^Elements only, if array. *)
                CG.Load_addr_of (actTempVar, 0, formRepTypeInfo.alignment);
                Expr.Compile (actExpr);
                RedepthArray (formVal.repType, actRepType, 0);
                CG.Copy (formRepTypeInfo.size, overlap := FALSE);
                (* ^No read barrier: PrepArg copies when one is needed. *)
                CG.Load_addr_of (actTempVar, 0, formRepTypeInfo.alignment);
                CG.Pop_param (CG.Type.Addr);

              ELSE (* Formal is open array. *)
                actStaticSize := Expr.StaticSize (actExpr);
                IF actStaticSize >= 0
                THEN (* Formal is open array.  Actual could be open, but still
                        gives static size for the copy (none if empty). *)
                  <* ASSERT formVal.tempCGVal = NIL *>
                  Expr.Compile (actExpr);
                  RedepthArray (formVal.repType, actRepType, actStaticSize);
                  CG.Pop_param (CG.Type.Addr);
                ELSE (* No static size available. *)
                  <* ASSERT formVal.tempCGVal # NIL *>
                  CG.Push (formVal.tempCGVal);
                  CG.Pop_param (CG.Type.Addr);
                END;
              END;
            END;
          END;
      END (*CASE*);
    END;
  END GenStruct;

PROCEDURE RedepthArray (formType, actType: Type.T; eltsCopySize: CARDINAL;
                        barrier := FALSE) =
(* PRE: Address of actual is pushed on CG stack. *)
(* Change TOS array from actType's open depth to formType's open depth, while
   preserving shape and elements.  Generate any necessary RT length checks.
   If eltsCopySize > 0, copy the elements into a new temporary with static
   size eltsCopySize.  Otherwise, make no copy of elements.  'barrier' asks
   for the read barrier on the references the copy loads. *)

  VAR formDepth, actDepth, eltsAlign: INTEGER;
  VAR actInnerType, formInnerType, indexType, eltType: Type.T;
  VAR dopeTempVar, eltsTempVar: CG.Var := NIL;
  VAR actVal: CG.Val := NIL;
  VAR actTypeInfo, formTypeInfo: Type.Info;
  VAR b: BOOLEAN;
  BEGIN
    IF NOT ArrayType.Is (formType) THEN RETURN END;
    formDepth := OpenArrayType.OpenDepth (formType);
    actDepth := OpenArrayType.OpenDepth (actType);
    IF eltsCopySize = 0 AND formDepth = actDepth THEN RETURN END;
    EVAL Type.CheckInfo (actType, actTypeInfo);
    EVAL Type.CheckInfo (formType, formTypeInfo);
    IF eltsCopySize > 0 THEN (* Make a copy of elements. *)
      actVal := CG.Pop ();
      eltsAlign := MAX (actTypeInfo.alignment, formTypeInfo.alignment);
      eltsTempVar
        := CG.Declare_temp
             (eltsCopySize, eltsAlign, CG.Type.Struct, in_memory := TRUE);
      CG.Load_addr_of (eltsTempVar, 0, eltsAlign);
      CG.Push (actVal);
      IF actDepth > 0 THEN CG.Open_elt_ptr (actTypeInfo.alignment) END;
      CG.Copy (eltsCopySize, overlap := FALSE);
      IF barrier THEN
        CG.Load_addr_of (eltsTempVar, 0, eltsAlign);
        IF actDepth = 0 THEN
          RunTyme.EmitCheckLoadTracedBlock (actType);
        ELSE
          VAR eltPack := OpenArrayType.EltPack (actType);  n: CG.Val;
          BEGIN
            CG.Load_intt (eltsCopySize DIV eltPack);
            n := CG.Pop ();
            RunTyme.EmitCheckLoadTracedBlock
              (OpenArrayType.NonopenEltType (actType), n,
               eltPack DIV Target.Byte);
            CG.Free (n);
          END;
        END;
      END;
    END;

    IF eltsCopySize > 0 OR formDepth > actDepth THEN (* New dope needed. *)
      dopeTempVar := OpenArrayType.DeclareDopeTemp (formType);

      (* Set new dope's elements pointer. *)
      IF eltsTempVar = NIL THEN
        IF actVal = NIL THEN actVal := CG.Pop () END;
        CG.Push (actVal);
        IF actDepth > 0 THEN CG.Open_elt_ptr (actTypeInfo.alignment) END;
      ELSE
        CG.Load_addr_of (eltsTempVar, M3RT.OA_elt_ptr, eltsAlign);
      END;
      CG.Store_addr (dopeTempVar, M3RT.OA_elt_ptr);

      (* Copy actual/formal-shared open lengths from old to new dope. *)
      FOR i := 0 TO MIN (actDepth, formDepth) - 1 DO
        IF actVal = NIL THEN actVal := CG.Pop () END;
        CG.Push (actVal);
        CG.Open_size (i);
        CG.Store_int
          (Target.Integer.cg_type, dopeTempVar,
           M3RT.OA_sizes + i * Target.Integer.pack);
      END;
    END;

    IF formDepth > actDepth THEN
      <* ASSERT dopeTempVar # NIL *>

      (* Skip actual/formal-shared open dimensions of actual type. *)
      actInnerType := actType;
      FOR i := 0 TO actDepth - 1 DO
        b := ArrayType.Split (actInnerType, indexType, eltType);
        <* ASSERT b *>
        <* ASSERT indexType = NIL *>
        actInnerType := eltType;
      END;

      (* Store additional lengths from actual type into new dope. *)
      FOR i := actDepth TO formDepth-1 DO
        b := ArrayType.Split (actInnerType, indexType, eltType);
        <* ASSERT b *>
        <* ASSERT indexType # NIL *>
        CG.Load_integer (Target.Integer.cg_type, Type.Number (indexType));
        CG.Store_int (Target.Integer.cg_type,
                      dopeTempVar, M3RT.OA_sizes + i * Target.Integer.pack);
        actInnerType := eltType;
      END;
    ELSE (* formDepth <= actDepth *)

      (* Gen RT checks of deeper actual dimensions against formal's type. *)
      formInnerType := OpenArrayType.NonopenEltType (formType);
      FOR i := formDepth TO actDepth - 1 DO
        b := ArrayType.Split (formInnerType, indexType, eltType);
        <*ASSERT b*>
        <*ASSERT indexType # NIL*>
        IF actVal = NIL THEN actVal := CG.Pop () END;
        CG.Push (actVal);
        CG.Open_size (i);
        CG.Load_integer (Target.Integer.cg_type, Type.Number (indexType));
        CG.Check_eq (Target.Integer.cg_type,
                     CG.RuntimeError.IncompatibleArrayShape);
        formInnerType := eltType;
      END;
    END;

    IF dopeTempVar = NIL THEN (* Use actual's dope. *)
      IF actVal # NIL THEN CG.Push (actVal)
      ELSE (* Actual address is still undisturbed on TOS.  Use it. *)
      END;
      IF actDepth > 0 AND formDepth <= 0 THEN
        CG.Open_elt_ptr (actTypeInfo.alignment)
      END;
    ELSE
      IF actVal = NIL THEN (* Actual address is still on TOS.  Discard it. *)
        CG.Discard (CG.Type.Addr);
      END;
      CG.Load_addr_of (dopeTempVar, 0, Target.Address.align);
    END;
    CG.ForceStacked ();

    CG.Free (actVal);
  END RedepthArray;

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
PROCEDURE CoerceScalarArgMSIR (form: T;  actual: Expr.T;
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
    formT := MSIRType.Translate (info.type);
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
          v := MSIR.BuildTrunc (blk, "", v, tw);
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
    IF srcW > dstW THEN RETURN MSIR.BuildTrunc (blk, "", v, formT) END;
    IF Type.GetBounds (Type.StripPacked (Expr.TypeOf (actual)), lo, hi)
       AND TInt.LT (lo, TInt.Zero)
      THEN RETURN MSIR.BuildSExt (blk, "", v, formT);
      ELSE RETURN MSIR.BuildZExt (blk, "", v, formT);
    END;
  END CoerceScalarArgMSIR;

PROCEDURE ReadonlyArgAddrMSIR (form: T;  actual: Expr.T): MSIR.Value =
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
       enum 17 -> 0).  CG's GenOrdinal/GenFloat exclude packed actuals from
       the by-ref case identically. *)
    IF Expr.IsDesignator (actual)
       AND Type.IsEqual (TypeOf (form), Expr.TypeOf (actual), NIL)
       AND NOT PackedType.Is (Type.Strip (Expr.TypeOf (actual))) THEN
      VAR lv := Expr.LValueMSIR (actual);
      BEGIN  IF lv # NIL THEN RETURN lv END;  END;
    END;
    (* Non-designator / different type: spill the (coerced) value to a temp. *)
    v := Expr.CompileMSIR (actual);
    IF v = NIL THEN RETURN NIL END;
    v := CoerceScalarArgMSIR (form, actual, v);
    Split (form, info);
    formT := MSIRType.Translate (info.type);
    IF formT = NIL THEN formT := MSIR.ValueType (v) END;
    b    := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (b, "", formT);
    MSIR.BuildStore (b, v, slot);
    RETURN slot;
  END ReadonlyArgAddrMSIR;

PROCEDURE OpenActualToFixedRefMSIR (form: T;  lval: MSIR.Value): MSIR.Value =
  (* A by-reference (VAR or READONLY) FIXED-array formal receiving an
     OPEN-array actual (e.g. P(r^) where r: REF ARRAY OF T): the actual's
     lvalue is a pointer to its dope, but the callee expects a pointer to
     the ELEMENT DATA — passing the dope reads {data ptr, counts} as
     elements, and a VAR write-back clobbers the dope itself.  Mirror the
     CG path's RedepthArray formDepth=0 case: runtime-check each open
     dimension's count against the formal's static length
     (IncompatibleArrayShape), then pass the data pointer.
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
    formT := MSIRType.Translate (formInfo.type);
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
          (cnt, wantN, ORD (CG.RuntimeError.IncompatibleArrayShape));
        mt3 := eltT3;
      END;
    END;
    VAR dPtr := MSIRBuilder.OpenArrayDataPtr (MSIRBuilder.CurrentBlock (), dope);
    BEGIN
      RETURN MSIR.RetypeValue (dPtr, MSIR.TPtr (formT));
    END;
  END OpenActualToFixedRefMSIR;

PROCEDURE StructRoArgMSIR (form: T;  actual: Expr.T): MSIR.Value =
  (* READONLY aggregate (record / fixed array / object) formal.  Mirror the C
     backend's GenStruct mREADONLY case: pass BY REFERENCE only when the type
     is OK for it — for arrays any assignable non-packed actual, for records
     an equal-type non-packed actual — and the actual is a designator or an
     anonymous constructor.  Everything else (different record type, packed
     BITS-FOR actual, misaligned packed field, non-designator) passes a COPY
     by reference: the language's by-value semantics must be observable
     (ADR(formal) # ADR(actual), p280 "actual has not been copied") and a
     packed actual's storage cannot be read at the formal's width anyway. *)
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
        AND NOT PackedType.Is (Type.Strip (actSemType));
    IF typeOKForByRef
       AND (Expr.IsDesignator (actual) OR Expr.IsAnonConstructor (actual)) THEN
      RETURN OpenActualToFixedRefMSIR (form, Expr.LValueMSIR (actual));
    END;
    Split (form, formInfo);
    EVAL Type.CheckInfo (formInfo.type, formTypeInfo);
    formT := MSIRType.Translate (formInfo.type);
    IF formT = NIL THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    lv := Expr.LValueMSIR (actual);
    IF lv # NIL AND (MSIR.Kind (MSIR.ValueType (lv)) = MSIR.TypeKind.Ptr
                     OR MSIR.Kind (MSIR.ValueType (lv)) = MSIR.TypeKind.GcRef) THEN
      IF MSIR.Kind (MSIR.EltType (MSIR.ValueType (lv)))
         = MSIR.TypeKind.OpenArray THEN
        (* Open actual: shape-check and reduce to its data pointer first. *)
        lv := OpenActualToFixedRefMSIR (form, lv);
      END;
      IF lv # NIL
         AND MSIR.Kind (MSIR.EltType (MSIR.ValueType (lv)))
             # MSIR.TypeKind.OpenArray THEN
        (* Byte-addressable actual: copy the formal's byte size into a temp. *)
        b    := MSIRBuilder.CurrentBlock ();
        slot := MSIR.BuildAlloca (b, "", formT);
        MSIRBuilder.EmitMemcpy (slot, lv, formTypeInfo.size DIV Target.Byte);
        (* The block read barrier on the copy where the front end decides
           (#1388), as GenStruct's. *)
        IF Expr.CopyNeedsBarrier (actual) THEN
          MSIRBuilder.EmitLoadBlock (slot, TypeOf (form));
        END;
        RETURN slot;
      END;
    END;
    (* No byte lvalue (bit-packed field, rvalue): compile the extracted value
       and spill it.  The extracted value's own MSIR type sizes the store;
       the slot is the formal's type so the callee's reads stay in bounds. *)
    v := Expr.CompileMSIR (actual);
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
  END StructRoArgMSIR;

PROCEDURE EmitArgMSIR (formalValue: Value.T;  actual: Expr.T;
                       proc: Expr.T := NIL): MSIR.Value =
  VAR form: T := formalValue;  pv: Value.T;
  BEGIN
    (* GenClosure's warning: a nested procedure passed by value or
       READONLY to an external procedure. *)
    IF form.mode # Mode.mVAR AND NOT form.hasError AND proc # NIL
       AND RequiresClosure (actual, pv) AND IsExternalProcedure (proc) THEN
      Error.Warn (1, "passing nested procedure to external procedure");
    END;
    IF form.mode = Mode.mVAR THEN
      IF form.openArray THEN RETURN GenOpenArgMSIR (form, actual) END;
      VAR cont : MSIR.Value;
          lv   := Expr.HeapLValueMSIR (actual, cont);
          vInfo: Type.Info;
      BEGIN
        (* Passing a traced-content lvalue by VAR: the callee may store refs
           through the formal with no knowledge of the containing heap
           object, so dirty the container NOW — the C backend does the same
           via CompileAddress(traced := TRUE) at every VAR argument
           (QualifyExpr/DerefExpr PrepLV -> EmitCheckStoreTraced). *)
        IF cont # NIL THEN
          EVAL Type.CheckInfo (Expr.TypeOf (actual), vInfo);
          IF vInfo.isTraced THEN
            MSIR.BuildGcDirty (MSIRBuilder.CurrentBlock (), cont);
          END;
        END;
        RETURN OpenActualToFixedRefMSIR (form, lv);
      END;
    END;
    IF form.openArray THEN
      IF form.mode = Mode.mVALUE THEN
        RETURN GenValueOpenArgMSIR (form, actual);
      END;
      RETURN GenOpenArgMSIR (form, actual);
    END;
    IF form.mode = Mode.mREADONLY THEN
      (* All READONLY formals pass BY REFERENCE (indirect=TRUE), matching the C
         backend and BeginProc (which declares every READONLY param as a
         pointer).  Aggregates/large sets use their lvalue directly; scalars,
         ordinals and small sets go through ReadonlyArgAddrMSIR (alias a same-
         type designator, else spill to a temp). *)
      CASE form.kind OF
      | Type.Class.Record, Type.Class.Array, Type.Class.Object =>
          RETURN StructRoArgMSIR (form, actual);
      | Type.Class.Set =>
          (* Both small and multi-word sets go through ReadonlyArgAddrMSIR: a
             same-type designator passes its own lvalue (aliasing preserved),
             and any other actual — notably an anonymous SET constructor used
             as a default value, which has no lvalue (SetExpr has no
             compileLValueMSIR) — is spilled to a temp.  Previously big sets
             called Expr.LValueMSIR directly, so a constructor default returned
             NIL and the whole call was silently dropped (p287: Def.ASs()). *)
          RETURN ReadonlyArgAddrMSIR (form, actual);
      ELSE
        RETURN ReadonlyArgAddrMSIR (form, actual);
      END;
    END;
    (* VALUE formal: compile the actual and coerce.  Special case: an open-array
       actual passed for a fixed-array VALUE formal (e.g. REF ARRAY OF Byte
       dereferenced → open array, passed to Block8-typed formal).  CompileMSIR
       returns the dope fat pointer {data_ptr, count}; we must extract the data
       pointer and load the fixed-array bytes from it (p292). *)
    VAR actVal := Expr.CompileMSIR (actual);
    BEGIN
      IF actVal # NIL
         AND MSIR.Kind (MSIR.ValueType (actVal)) = MSIR.TypeKind.OpenArray THEN
        VAR formInfo : Info;
            formT    : MSIR.T;
        BEGIN
          Split (form, formInfo);
          formT := MSIRType.Translate (formInfo.type);
          IF formT # NIL AND MSIR.Kind (formT) = MSIR.TypeKind.FixedArray THEN
            (* Runtime shape check: the open actual's outer count must equal the
               fixed formal's length, else IncompatibleArrayShape (mirrors the CG
               path's CG.Check_eq).  Without it an oversized/undersized open
               array is silently truncated/over-read (m3tests r003). *)
            VAR chkBlk := MSIRBuilder.CurrentBlock ();
                intT   := MSIR.TI (Target.Integer.size);
                cnt    := MSIR.BuildOpenArraySize (chkBlk, "", actVal, 0);
                wantN  := MSIR.ConstInt (intT, MSIR.FixedArrayLen (formT));
            BEGIN
              MSIRBuilder.EmitShapeCheck
                (cnt, wantN, ORD (CG.RuntimeError.IncompatibleArrayShape));
            END;
            VAR blk2 := MSIRBuilder.CurrentBlock ();
                dPtr := MSIRBuilder.OpenArrayDataPtr (blk2, actVal);
                tPtr := MSIR.RetypeValue (dPtr, MSIR.TPtr (formT));
            BEGIN
              RETURN MSIR.BuildLoad (blk2, "", formT, tPtr);
            END;
          END;
        END;
      END;
      (* A VALUE ordinal is assigned to the formal: range-check it against
         the formal's type, as GenOrdinal does. *)
      IF actVal # NIL AND NOT form.hasError THEN
        VAR min, max: Target.Int;
        BEGIN
          IF Type.GetBounds (form.type, min, max) THEN
            actVal := CheckExpr.EmitChecksMSIR (actVal, actual, min, max,
                                                CG.RuntimeError.ValueOutOfRange);
          END;
        END;
      END;
      RETURN CoerceScalarArgMSIR (form, actual, actVal);
    END;
  END EmitArgMSIR;

PROCEDURE GenValueOpenArgMSIR (form: T;  actual: Expr.T): MSIR.Value =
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
      lval := Expr.LValueMSIR (actual);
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
        VAR dimSizes  : REF ARRAY OF INTEGER;
            msirInner : MSIR.T;
        BEGIN
          dimSizes  := NEW (REF ARRAY OF INTEGER, formDepth);
          msirInner := lvalEltT;
          totalElts := 1;
          FOR k := 0 TO formDepth - 1 DO
            IF MSIR.Kind (msirInner) # MSIR.TypeKind.FixedArray THEN
              MSIRBuilder.Abandon ("VALUE open-array: MSIR fixed-array depth mismatch");
              RETURN NIL;
            END;
            dimSizes[k] := VAL (MSIR.FixedArrayLen (msirInner), INTEGER);
            totalElts   := totalElts * dimSizes[k];
            msirInner   := MSIR.FixedArrayElt (msirInner);
          END;
          eltMsirT    := msirInner;
          eltPackBits := OpenArrayType.EltPack (formType);
          (* Do NOT clamp totalElts up to 1: an empty constructor (totalElts=0)
             must copy 0 bytes and report dope length 0, not over-read a garbage
             element.  The copy alloca below is always >= 1 element regardless. *)
          IF totalElts < 0 THEN totalElts := 0 END;
          totalBytes  := totalElts * (eltPackBits DIV Target.Char.size);
          b     := MSIRBuilder.CurrentBlock ();
          copyA := MSIR.BuildAlloca (b, "", eltMsirT);
          IF totalElts > 1 THEN
            MSIR.AllocaSetCount (copyA, totalElts)
          END;
          MSIRBuilder.EmitMemcpy (copyA, lval, totalBytes);
          IF eltPackBits MOD Target.Byte = 0 AND totalElts > 0
             AND Expr.CopyNeedsBarrier (actual) THEN
            MSIRBuilder.EmitLoadBlock (
              copyA, OpenArrayType.NonopenEltType (formType),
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
          (* As PrepArg: a dynamic-sized copy goes on the heap
             (Variable.CopyOpenArray), not the stack, whose size is
             unbounded here and whose threads' stacks are small. *)
          RETURN Variable.CopyOpenArrayMSIR (form.refType, dims^, srcDataPtr,
                                             totalBytesDyn);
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

    dataPtr := Expr.LValueMSIR (actual);
    IF dataPtr = NIL THEN RETURN NIL END;

    b     := MSIRBuilder.CurrentBlock ();
    copyA := MSIR.BuildAlloca (b, "", eltMsirT);
    IF totalElts > 1 THEN MSIR.AllocaSetCount (copyA, totalElts) END;
    MSIRBuilder.EmitMemcpy (copyA, dataPtr, totalBytes);
    IF eltPackBits MOD Target.Byte = 0 AND Expr.CopyNeedsBarrier (actual) THEN
      MSIRBuilder.EmitLoadBlock (
        copyA, OpenArrayType.NonopenEltType (formType),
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
  END GenValueOpenArgMSIR;

PROCEDURE GenOpenArgMSIR (form: T;  actual: Expr.T): MSIR.Value =
  (* Build a dope vector on the stack when a fixed array is passed to an
     open-array formal, and return a pointer to it.  When the actual is
     already open at the required depth, return LValueMSIR directly. *)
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
        lval := Expr.HeapLValueMSIR (actual, cont);
        IF lval = NIL THEN RETURN NIL END;
        (* VAR open-array formal over a heap actual: dirty the container at
           the call site (see EmitArgMSIR's mVAR case) — the callee stores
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
        (* Open array constructor with flat MSIR layout: build dope vector.
           The constructor (e.g. ARRAY OF T{e1,...}) has M3 open type giving
           actDepth >= formDepth, but its MSIR lvalue is a flat [N x T] alloca.
           Construct the {ptr, count} descriptor so the callee sees a valid dope. *)
        VAR dimSizes  : REF ARRAY OF INTEGER;
            msirInner : MSIR.T;
            m3Inner   : Type.T;
            eltPack   := OpenArrayType.EltPack (formType);
        BEGIN
          dimSizes  := NEW (REF ARRAY OF INTEGER, formDepth);
          msirInner := lvalEltT;
          m3Inner   := Expr.RepTypeOf (actual);
          IF m3Inner = NIL THEN m3Inner := actType END;
          FOR k := 0 TO formDepth - 1 DO
            IF MSIR.Kind (msirInner) # MSIR.TypeKind.FixedArray THEN
              MSIRBuilder.Abandon ("GenOpenArgMSIR: open-array constructor depth mismatch");
              RETURN NIL;
            END;
            (* Dope sizes must be the M3 LOGICAL dimension counts, exactly as the
               CG path builds them (Type.Number).  MSIR.FixedArrayLen is a BYTE
               count for a packed (sub-byte) innermost dim — e.g. ARRAY OF BITS 4
               => [N x i8] gives N bytes, not the 2N nibble elements — so a packed
               open-TYPED const (whose M3 type is open, giving no Number) got a
               dope with the wrong inner size and every read row-shifted (p269
               OpenValue/FactoredOpenValue).  Prefer Type.Number from the M3 type;
               when that is unavailable (open type) recover the packed count from
               the byte length and the element pack. *)
            VAR eltMsir := MSIR.FixedArrayElt (msirInner);
                dimI    := VAL (MSIR.FixedArrayLen (msirInner), INTEGER);
                ixT, etT: Type.T;  cntI: INTEGER;
            BEGIN
              IF m3Inner # NIL THEN m3Inner := Type.StripPacked (m3Inner) END;
              IF m3Inner # NIL AND ArrayType.Split (m3Inner, ixT, etT)
                 AND ixT # NIL AND TInt.ToInt (Type.Number (ixT), cntI) THEN
                dimI    := cntI;
                m3Inner := etT;
              ELSE
                m3Inner := NIL;  (* M3 type gone open — recover packed count below *)
                IF eltPack > 0 AND eltPack < Target.Byte
                   AND (MSIR.Kind (eltMsir) = MSIR.TypeKind.I8
                        OR MSIR.Kind (eltMsir) = MSIR.TypeKind.W8) THEN
                  dimI := dimI * Target.Byte DIV eltPack;
                END;
              END;
              dimSizes[k] := dimI;
              msirInner   := eltMsir;
            END;
          END;
          flds := NEW (REF ARRAY OF MSIR.Field, 1 + formDepth);
          flds[0] := MSIR.Field {name := "", type := ptrT};
          FOR k := 0 TO formDepth - 1 DO
            flds[1 + k] := MSIR.Field {name := "", type := intT};
          END;
          b     := MSIRBuilder.CurrentBlock ();
          IF Expr.ConstValue (actual) # NIL AND NamedExpr.Is (actual) THEN
            (* NAMED constant actual (an open-typed constant like
               CONST OpenValue = ARRAY OF ... {...}): give the dope a STATIC
               (module-lifetime) home rather than a per-call stack temp,
               matching the C backend's static layout for constant open
               values.  The data pointer and every dimension are constants,
               so re-storing the same values on each use is idempotent
               (recursion/thread safe).  p269's CheckConstOpenness counts
               one more test for a non-stack dope (CheckDopeShape). *)
            VAR m := MSIREmit.CurrentModule ();
                g : MSIR.Global;
            BEGIN
              IF m # NIL THEN
                g := MSIR.NewGlobal ("constdope_" & Fmt.Int (constDopeSeq),
                                     MSIR.TStruct ("", flds^),
                                     isTraced := FALSE);
                INC (constDopeSeq);
                MSIR.GlobalSetPrivate (g);
                MSIR.ModuleAddGlobal (m, g);
                dopeA := MSIR.GlobalValue (g);
              ELSE
                dopeA := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
              END;
            END;
          ELSE
            dopeA := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
          END;
          MSIR.BuildStore (b, lval, MSIRBuilder.BuildPtrByteOff (b, "", dopeA, 0));
          FOR k := 0 TO formDepth - 1 DO
            MSIR.BuildStore (b, MSIR.ConstInt (intT, dimSizes[k]),
                             MSIRBuilder.BuildPtrByteOff (b, "", dopeA,
                                                          szB + ipB * k));
          END;
          RETURN dopeA;
        END;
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
      VAR dopeAddr := Expr.LValueMSIR (actual); BEGIN
        IF dopeAddr = NIL THEN RETURN NIL END;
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
      dataPtr := Expr.LValueMSIR (actual);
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
  END GenOpenArgMSIR;

(*EXPORTED*)
PROCEDURE GenCopy (type: Type.T;  barrier := FALSE) =
  (* PRE: Tos is addr of a variable of type 'type'. *)
  (* POST: TOS replaced by addr of a local copy thereof. *) 
  (* 'barrier' asks for the read barrier on the references the copy loads. *)
  VAR info: Type.Info;  copyVar: CG.Var;  id: CG.TypeUID;
  BEGIN
    EVAL Type.CheckInfo (type, info);
    id := Type.GlobalUID (type);
    IF Type.IsStructured (type) THEN
      copyVar := CG.Declare_local (M3ID.NoID, info.size, info.alignment,
                               CG.Type.Struct, id, in_memory := TRUE,
                               up_level := FALSE, f := CG.Never);
      CG.Load_addr_of (copyVar, 0, info.alignment);
      CG.Swap ();
      RunTyme.EmitCopy (type, info.size, overlap := FALSE, barrier := barrier);
    ELSE
      copyVar := CG.Declare_local (M3ID.NoID, info.size, info.alignment,
                               info.mem_type, id, in_memory := TRUE,
                               up_level := FALSE, f := CG.Never);
      CG.Store (copyVar, 0, info.size, info.alignment, info.stk_type);
    END;
    CG.Load_addr_of (copyVar, 0, info.alignment);
  END GenCopy;

BEGIN
  debug := RTParams.IsPresent ("m3front-debug-formal");
END Formal.
