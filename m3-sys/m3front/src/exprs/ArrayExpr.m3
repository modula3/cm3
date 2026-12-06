(* -----------------------------------------------------------------------1- *)
(* File ArrayExpr.m3                                                         *)
(* Modula-3 source code.                                                     *)
(* Copyright 2020, 2021, Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

MODULE ArrayExpr;
(* An array constructor. Built only during semantic procssing. *)

(* An array constructor can use one of these protocols for getting
   its value to where it belongs:
   constant protocol:   The value is built at compile time, directly
                        into one of the static areas.
   expression protocol: The value is built into a temporary,
                        independently of its ultimate destination,
                        and used or copied later.
   assign protocol:     The value is built directly into a runtime
                        variable, which must be available (on the
                        CG stack) during Prep.
*)

IMPORT Fmt, CaptureAnalysis;

IMPORT M3, M3ID, CG, Expr, ExprRep, Error, Type, ArrayType, PackedType;

IMPORT KeywordExpr, RangeExpr, NamedExpr, OpenArrayType, Module;
IMPORT IntegerExpr, EnumExpr, ConsExpr, SubrangeType, Target, TInt, Int, M3Buf;
IMPORT AssignStmt, RefType, M3RT, Procedure, RunTyme, ErrType;
IMPORT MSIR, MSIRBuilder, MSIRType, MSIREmit, RecordExpr, SetExpr, Value;
IMPORT AddressExpr;

(* Monitor sequencing of operations: *)
TYPE StateTyp
  = { Fresh, Checking, Checked, Representing, Represented,
      Prepping, Prepped, Compiling, Compiled};

(* Information collected/matched across all cousins at a given
   multidimensional array nesting depth. *)

TYPE LevelInfoTyp = RECORD
    semType           : Type.T := NIL;
    repType           : Type.T := NIL (* Packed stripped, top level only. *);
    repIndexType      : Type.T := NIL;
    fixingLenVal      : CG.Val := NIL;
                        (* If this is a dynamic level, its runtime length. *)
    eltBytepackVal    : CG.Val := NIL;
                        (* If this is a dynamic level, its runtime element
                           packing in bytes. *)
    staticLen         : Expr.lengthTyp := Expr.lengthNonArray;
    staticFlatEltCt   : INTEGER := 1;
                        (* Product of non-neg. staticLen values for this
                           and static inner dimensions, flattened down to
                           either a non-array or dynamic-sized open array. *)
    levEltPack        : INTEGER;
                        (* ^Irrelevant when NOT FixedOpenChecked *)
                        (* In a multi-dimension open array type, eltPack
                           is for the deepest open array, since lengths are
                           not static.  levEltPack is for this exact level,
                           and may be statically computable, even for an open
                           array, if its length is imposed by a constructor
                           argument count or matching fixed array type.
                           Static for deepestDynDepth and deeper, or all
                           levels, if shallowestDynDepth < 0.
                           -1 if not static. *) 
    FixedOpenChecked  : BOOLEAN := FALSE;
  END;

TYPE LevelsTyp = REF ARRAY OF LevelInfoTyp;

(* Different ways of delivering the result expression. *)
TYPE ResultKindTyp
  = { RKUnknown      (* Initial value. *)
    , RKGlobal       (* One of the global data areas. *)
                       (* Uses top.containingUnit, top.globalOffset,
                          top.globalEltsOffset, and top.inConstArea. *)
    , RKDirectElts   (* Caller-provided area, elements only. *)
                       (* Uses top.buildEltsAddrVal. *)
    , RKDirectDoped  (* Caller-provided area, doped. *)
                       (* Uses top.buildAddrVal and top.buildEltsAddrVal. *)
    , RKTempElts     (* Static-sized CG.Var temp, elements only. *)
                       (* Uses top.buildTempVar. *)
    , RKTempStatic   (* Static-sized CG.Var temp, with dope. *)
                       (* Uses top.buildTempVar. *)
    , RKTempDyn      (* Dynamically sized and allocated temp. *)
                       (* Uses top.heapTempPtrVar, top.buildAddrVal,
                          and top.buildEltsAddrVal. *)
    };

TYPE RKTyp = ResultKindTyp;
TYPE RKTypSet = SET OF RKTyp;
CONST RKTypSetInitializing = RKTypSet
  { RKTyp.RKGlobal, RKTyp.RKTempElts, RKTyp.RKTempStatic, RKTyp.RKTempDyn};
  (* ^For these result kinds, we are building into a previously uninitialized
     area whose preexisting contents will never be accessed. *)

(* Properties of an array constructor: *)
REVEAL 
  T = Expr.T BRANDED "ArrayExpr.T" OBJECT
    (* Field repType, inherited from Expr.T:
       The type used in RT representation of the constructor.  Equals targetType
       (or, for a nested constructor, an element type thereof),
       if top targetType # NIL.  Otherwise, inferred entirely from the
       constructor.  Could still be # semType, if semType is open but
       context fixes the length of some of the dimensions.
       It is computed in 'Represent'. Packed is stripped, top level only. *)
    top               : T;
    tipe              : Type.T;
(* CLEANUP ^ tipe always duplicates field "type", inherited from Expr.T *) 
    args              : Expr.List;
    semType           : Type.T; (* Original source code semantic type. *)
    semIndexType      : Type.T;
    semEltType        : Type.T;
    depth             : INTEGER; (* Depth this constructor is below the
                                    top-level array constructor. *)
    eltCt             : INTEGER := Expr.lengthInvalid;
    state             : StateTyp;
    isNested          : BOOLEAN; (* Inside another ArrayExpr/ConsExpr pair, with
                                    no NamedExpr intervening. *)
    dots              : BOOLEAN;
    evalAttempted     : BOOLEAN; (* TRUE even if Evaluate was called unsuccessfully. *) 
    is_const          : BOOLEAN; (* Meaningless if NOT evalAttempted.
                                    Otherwise, Evaluate was successful. *)
    broken            : BOOLEAN;
    
    (* Only used in top constructor: *)
    targetType        : Type.T; (* Requested by user of the constructor. *)
    repOpenDepth      : INTEGER;
    containingUnit    : Module.T; (* For RKGlobal, the unit containing this
                                     array constructor constant. *)
    globalOffset      : INTEGER := FIRST (INTEGER) (* Means uninitialized. *);
    globalEltsOffset  : INTEGER := FIRST (INTEGER) (* Means uninitialized. *);
    refType           : Type.T; (* If needed, type REF repType. *)
    finalVal          : CG.Val;
    buildAddrVal      : CG.Val;
    buildEltsAddrVal  : CG.Val;
    buildTempVar      : CG.Var;
    dynByteOffsetVal  : CG.Val := NIL; (* Top only. *)
    shallowestDynDepth: INTEGER := FIRST (INTEGER);
    deepestDynDepth   : INTEGER := FIRST (INTEGER);
    heapTempPtrVar    : CG.Var := NIL;
    staticEltsSize    : INTEGER; (* Excluding any dope.  Zero if not fully static. *)
    dopeSize          : INTEGER;
    totalSize         : INTEGER; (* Including any dope. *) 
    firstArgExpr      : Expr.T := NIL;
    firstArgDepth     : INTEGER := 0;
    firstArgDopeVal   : CG.Val;
    lastArgExpr       : Expr.T := NIL;
    levels            : LevelsTyp;
    RTErrorMsg        : TEXT := NIL;
    RTErrorCode       := CG.RuntimeError.Unknown;
    resultKind        := RKTyp.RKUnknown;
    topRepAlign       : Type.BitAlignT;
    topEltsAlign      : Type.BitAlignT; (* The entire block of elements. *)
    inConstArea       : BOOLEAN;
    fixingInfoComputed: BOOLEAN;
    useTargetVar      : BOOLEAN := FALSE;
    useTargetVarLocked: BOOLEAN := FALSE;
  OVERRIDES
    typeOf       := TypeOf;
    repTypeOf    := RepTypeOf;
    check        := Check;
    need_addr    := NeedsAddress;
    prep         := Prep;
    compile      := Compile;
    prepLV       := PrepLV;
    compileLV    := CompileLV;
    prepBR       := ExprRep.NotBoolean;
    compileBR    := ExprRep.NotBoolean;
    evaluate     := Evaluate;
    isEqual      := IsEqual;
    getBounds    := ExprRep.NoBounds;
    isWritable   := ExprRep.IsNever;
    isDesignator := ExprRep.IsNever;
    isZeroes     := IsZeroes;
    genFPLiteral := GenFPLiteral;
    prepLiteral  := PrepLiteral;
    genLiteral   := GenLiteral;
    genLiteralMSIR := GenLiteralMSIR;
    note_write   := ExprRep.NotWritable;
    staticLength := StaticLength;
    usesAssignProtocol := UsesAssignProtocol;
    checkUseFailure := CheckUseFailure;
    checkUseFailureMSIR := CheckUseFailureMSIR;
    capture  := Capture;
    compileMSIR       := CompileMSIR_MSIR;
    compileLValueMSIR := LValueMSIR_MSIR
  END (*OBJECT*);

(* EXPORTED: *) 
PROCEDURE New (type: Type.T; args: Expr.List; dots: BOOLEAN): Expr.T =
  VAR constr := NEW (T);
  BEGIN
    ExprRep.Init (constr);
    constr.resultKind   := RKTyp.RKUnknown;
    constr.depth        := FIRST (INTEGER);
    constr.type         := type;
    constr.tipe         := type;
    constr.semType      := type;
    constr.targetType   := NIL;
    constr.useTargetVar := FALSE;
    constr.useTargetVarLocked := FALSE;
    WITH b = ArrayType.Split (type, constr.semIndexType, constr.semEltType)
    DO <* ASSERT b *> (* Which also implies type is an array type. *) END; 
    constr.repType      := NIL;
    constr.args         := args;
(* REVIEW: Initializations here vs. declared in T. *)
    constr.dots                 := dots;
    constr.evalAttempted        := FALSE;
    constr.is_const             := FALSE;
    constr.broken               := FALSE;
    constr.checked              := FALSE;
    constr.fixingInfoComputed   := FALSE;
    constr.refType              := NIL;
    constr.dynByteOffsetVal     := NIL;
    constr.directAssignableType := TRUE; (* Inherited. *)
    constr.eltCt                := Expr.lengthInvalid;
    constr.state                := StateTyp.Fresh;
    constr.shallowestDynDepth   := FIRST (INTEGER); (* < 0 => none exists. *)
    constr.deepestDynDepth      := FIRST (INTEGER); (* < 0 => none exists. *)
    constr.heapTempPtrVar       := NIL;
    constr.RTErrorCode          := CG.RuntimeError.Unknown;
    constr.RTErrorMsg           := NIL;
    RETURN constr;
  END New;

(* EXPORTED: *) 
PROCEDURE ArrayConstrExpr (expr: Expr.T): T =
(* Look through a NamedExpr and then a ConsExpr, for an ArrayExpr.  NIL if not. *)

  VAR strippedExpr: Expr.T;
  BEGIN
    strippedExpr := Expr.StripNamedCons (expr);
    TYPECASE strippedExpr OF
    | NULL => RETURN NIL;
    | T (arrayExpr) => RETURN arrayExpr;
    ELSE RETURN NIL;
    END;
  END ArrayConstrExpr;

(* EXPORTED: *) 
PROCEDURE NoteNested (constr: T) =
(* PRE: constr has not been checked. *)
(* Mark constr as nested (ArrayExpr nested inside an ArrayExpr, directly,
   except for a possible ConsExpr in between.  In particular, must not
   be accessed by the outer ArrayExpr through a named constant. *)
  BEGIN
    IF constr = NIL THEN RETURN END;
    <* ASSERT constr.state < StateTyp.Checking *>
    constr.isNested := TRUE 
  END NoteNested;

(* EXPORTED: *) 
PROCEDURE Is (expr: Expr.T): BOOLEAN =
(* Purely syntactic. Will not look through a ConsExpr. *)
  BEGIN
    TYPECASE expr OF
    | NULL => RETURN FALSE;
    | T    => RETURN TRUE;
    ELSE      RETURN FALSE;
    END;
  END Is;

(* EXPORTED: *)
PROCEDURE IsAnon (expr: Expr.T): BOOLEAN =
(* expr is an anonymous array constructor. Will look thru' a ConsExpr. *)

  VAR strippedExpr: Expr.T;
  BEGIN
    IF NamedExpr.Is (expr) THEN RETURN FALSE END;
    IF ConsExpr.Is (expr) THEN
      ConsExpr.Seal (expr);
      strippedExpr := ConsExpr.Base (expr);
    ELSE strippedExpr := expr;
    END;
    RETURN Is (strippedExpr);
  END IsAnon;

PROCEDURE StaticSize (expr: Expr.T): INTEGER =
(* < 0, if nonstatic.  Can be static, even if open array repType.
   Does not include dope. *)
  VAR top: T;
  BEGIN
    top := ArrayConstrExpr (expr);
    IF top = NIL THEN RETURN Expr.lengthNonArray END;
    IF top.shallowestDynDepth >= 0 THEN (* Size is dynamic. *)
      RETURN Expr.lengthNonStatic
    END;
    RETURN top.staticEltsSize;
  END StaticSize;

(* Externally dispatched-to: *)
PROCEDURE NeedsAddress (<*UNUSED*> constr: T) =
  BEGIN
    (* We don't need to be told this. It always needs an address. *)
  END NeedsAddress;

(* Externally dispatched-to: *)
PROCEDURE IsEqual (a: T;  expr: Expr.T;  x: M3.EqAssumption): BOOLEAN =
(* Purely syntactic. *)
  BEGIN
    TYPECASE expr OF
    | NULL => RETURN FALSE;
    | T(b) => 
      IF   (NOT Type.IsEqual (a.semType, b.semType, x))
        OR (a.dots # b.dots)
        OR ((a.args = NIL) # (b.args = NIL))
        OR ((a.args # NIL) AND (NUMBER (a.args^) # NUMBER (b.args^))) THEN
        RETURN FALSE;
      END;
      FOR i := 0 TO LAST (a.args^) DO
        IF NOT Expr.IsEqual (a.args^[i], b.args^[i], x) THEN RETURN FALSE END;
      END;
      RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END IsEqual;

(* ------------------------- Check ------------------------ *)

PROCEDURE ArgCt (constr: T): INTEGER =
  BEGIN
    IF constr.args = NIL THEN RETURN 0
    ELSE RETURN NUMBER (constr.args^);
    END;
  END ArgCt; 

PROCEDURE LengthOfOrdType (ordType: Type.T): Expr.lengthTyp =
(* PRE: ordType is NIL or an ordinal type. *)
  VAR length: Expr.lengthTyp;
  VAR lengthTI: Target.Int;
  VAR b: BOOLEAN;
  BEGIN
    IF ordType = NIL THEN RETURN Expr.lengthNonStatic END;
    <* ASSERT Type.IsOrdinal (ordType) *>
    lengthTI := Type.Number (ordType);
    b := TInt.ToInt (lengthTI, length);
    IF NOT b THEN
      Error.Msg ("CM3 limit: ordinal type has too many elements.");
      RETURN Expr.lengthInvalid;
      END;
    RETURN length;
  END LengthOfOrdType;

PROCEDURE CheckArgStaticLength
  (constr: T; VAR levelInfo: LevelInfoTyp; argLength, depth: INTEGER) =
  BEGIN
    IF argLength < 0 THEN RETURN END;
    IF levelInfo.staticLen = Expr.lengthNonStatic 
    THEN (* First-found fixed-array argument.  All cousins at
            this depth must have this same length. *)
      levelInfo.staticLen := argLength;
    ELSIF argLength # levelInfo.staticLen
    THEN
      Error.Int (depth,
         "Array constructor element's static length differs "
         & "from previous static length (2.6.8), at depth:");
      constr.broken := TRUE;
    END;
  END CheckArgStaticLength;
  
(* Externally dispatched-to: *)
PROCEDURE Check (top: T;  VAR cs: Expr.CheckState) =
(* Must be called IFF top is the top of a tree of array constructors. *)
(* This will be called from ConsExpr.Check, through Expr.TypeCheck. *)
  VAR levelType, levelIndexType, levelEltType: Type.T;
  VAR b: BOOLEAN;
  BEGIN
    IF top.isNested THEN RETURN END (* Shouldn't happen. *);
    IF top.checked THEN RETURN END;

    top.type := Type.Check (top.type);
    top.tipe := top.type;
    top.semType := top.type;
(* TODO^ Remove redundant type fields. *)

    (* Create the levels array. *)
    top.levels := NEW (LevelsTyp, ArrayType.TotalDepth (top.semType) + 1);
    (* Plus one for the non-array leaf --------------------------------^. *)

    (* Collect level info (semType, staticLen) from top-level semType. *)
    levelType := top.semType;
    FOR i := 0 TO LAST (top.levels^) - 1 DO
      WITH levelInfo = top.levels^[i] DO
        levelInfo.semType := levelType;
        b := ArrayType.Split
               (levelType, (*VAR*)levelIndexType, (*VAR*)levelEltType);
        <* ASSERT b *>
        levelInfo.staticLen := LengthOfOrdType (levelIndexType);
        levelType := levelEltType;
      END
    END;

    (* Initialize level info for the deepest, (non-array) level. *)
    WITH lastLevelInfo = top.levels^ [LAST (top.levels^)] DO 
      lastLevelInfo.staticLen := Expr.lengthNonArray;
      lastLevelInfo.repType := levelType (* Preserve BITS..FOR.*);
      lastLevelInfo.semType := levelType;
    END;
    
    (* Recursively traverse and check the tree of nested array constructors.
       Also compute levelInfo.staticLen, top.firstArgExpr, top.firstArgDepth,
       top.lastArgExpr. *)
    CheckRecurse (top, top, cs, depth := 0);
    top.state := StateTyp.Checked;
    top.checked := TRUE;
  END Check;

PROCEDURE MergeRTError (top: T; Code: CG.RuntimeError; Msg: TEXT) =
  BEGIN
    IF Msg # NIL AND top.RTErrorMsg = NIL THEN
      top.RTErrorCode := Code;
      top.RTErrorMsg := Msg;
   (* Error.Warn
        (2, "Will raise runtime error if executed: " & Msg); *)
    END;
  END MergeRTError;

PROCEDURE CheckRecurse
  (top, constr: T; VAR cs: Expr.CheckState; depth: INTEGER) =
  VAR argLength, argDepth, argCt: INTEGER;
  VAR priorErrCt, priorWarnCt, laterErrCt, laterWarnCt: INTEGER;
  VAR depthWInArg, depthWInTopConstr: INTEGER;
  VAR argSemType, argRepType, argIndexType, argEltType: Type.T;
  VAR value, minE, maxE: Expr.T;
  VAR argConstr: T;
  VAR key: M3ID.T;
  VAR RTErrorCode: CG.RuntimeError;
  VAR RTErrorMsg: TEXT;
  VAR eltTypeInfo: Type.Info;
  BEGIN
    <* ASSERT constr.state = StateTyp.Fresh *>
    constr.state := StateTyp.Checking;
    <* ASSERT constr.isNested = (depth > 0) *>
    constr.depth := depth;
    constr.top := top;
    IF depth > 0 THEN
      constr.type := Type.Check (constr.type);
      constr.tipe := constr.type;
      constr.semType := constr.type;
    END;
    EVAL Type.CheckInfo (constr.semEltType, eltTypeInfo);

    IF constr.type = ErrType.T
       OR constr.semIndexType = ErrType.T
       OR constr.semEltType = ErrType.T
    THEN
      constr.broken := TRUE;
      constr.state := StateTyp.Checked;
      RETURN
    END;
    IF constr.semIndexType # NIL THEN
      (* Don't do Type.Check on constr.semIndexType=NIL. It would turn the NIL
         into ErrType.T, losing an open array. *)
      constr.semIndexType := Type.Check (constr.semIndexType);
    END;
    
    (* Check argument list length against constructor index type
       and compute constr.eltCt. *)
    argCt := ArgCt (constr);
    IF constr.semIndexType # NIL THEN (* Fixed array semType. *)
      constr.eltCt := LengthOfOrdType (constr.semIndexType);
      IF argCt > constr.eltCt THEN
        Error.Int
          (argCt, "Too many values specified in fixed array constructor (2.6.8).");
        FOR i := constr.eltCt TO argCt - 1 DO
          constr.args^[i] := NIL
        END;
      ELSIF argCt < constr.eltCt AND NOT constr.dots THEN
        Error.Msg ("Too few values specified in fixed array constructor (2.6.8).");
      END;
    ELSE (* Open array semType. *)
      constr.eltCt := argCt;
      IF (constr.dots) THEN
        Error.Msg ("\"..\" not allowed in open array constructor (2.6.8).");
        (* NOTE: ^The language seems to say this is illegal.  It was
                 previously a warning, so this change could invalidate
                 existing code. *)
        constr.dots := FALSE;
      END;
    END;
    WITH selfLevelInfo = top.levels^ [depth] DO
      IF selfLevelInfo.staticLen >= 0
      THEN 
        IF constr.eltCt # selfLevelInfo.staticLen
        THEN
          Error.Int
            (selfLevelInfo.staticLen,
             "Array constructor argument list length unequal to fixed "
             & " length of declared type (2.6.8).");
          constr.broken := TRUE;
        END;
      ELSE selfLevelInfo.staticLen := constr.eltCt;
      END;
    END (*WITH*);

    (* Go through the arguments. *)
    argDepth := depth + 1;
    WITH argLevelInfo = top.levels^ [argDepth] DO
      FOR i := 0 TO argCt - 1 DO
        WITH argExpr = constr.args^ [i] DO
          IF argExpr # NIL THEN

            (* Check for arg forms that are invalid in an array constructor: *)
            IF KeywordExpr.Split (argExpr, key, value) THEN
              Error.Msg ("Keyword values are not allowed in array constructors (2.6.8).");
              argExpr := NIL;
              constr.broken := TRUE;
            ELSIF RangeExpr.Split (argExpr, minE, maxE) THEN
              Error.Msg ("Range values are not allowed in array constructors (2.6.8).");
              argExpr := NIL;
              constr.broken := TRUE;
            ELSE (* Valid arg form. *)
              argConstr := ArrayConstrExpr (argExpr);
              IF argConstr # NIL AND argConstr.isNested THEN
                (* argConstr is an inner array constructor. *)
                CheckRecurse (top, argConstr, cs, argDepth);
                argLength := argConstr.eltCt;
                argSemType := argConstr.semType;
              ELSE (* argExpr is a non-array, or non-constructor, or named
                      constant, possibly with an array constructor as value. *)
                Expr.TypeCheck (argExpr, cs);
                IF top.firstArgExpr = NIL THEN
                  top.firstArgExpr := argExpr;
                  top.firstArgDepth := argDepth;
                END;
                top.lastArgExpr := argExpr;
                argSemType := Expr.SemTypeOf (argExpr);
              END (*TYPECASE*);

              (* Check type/type assignability of arg to this constructor. *)
              IF argSemType # NIL THEN
                IF NOT Type.IsAssignable (constr.semEltType, argSemType) THEN
                  Error.Int (i,
                     "Expression is not assignable to containing array"
                     & " constructor's element type (2.6.8).");
                  argExpr := NIL;
                  constr.broken := TRUE;
                END;
                (* And to top constructor, if different. *)
                IF constr # top 
                   AND NOT Type.IsAssignable (argLevelInfo.semType, argSemType)
                THEN
                  Error.Int (i,
                     "Expression is not assignable to top-level array"
                     & " constructor's element type (2.6.8).");
                  argExpr := NIL;
                  constr.broken := TRUE;
                END;
              END;

              IF NOT constr.broken THEN
                (* Check shape criterion of assignability. *)
                IF argConstr # NIL THEN
                  IF argConstr.isNested THEN
                    CheckArgStaticLength
                      (constr, argLevelInfo, argConstr.eltCt, constr.depth + 1);
                  ELSE
                    <* ASSERT Evaluate (argConstr) = argConstr *>
                    (* Check argConstr's static lengths against top's. *)
                    <* ASSERT argConstr.depth = 0 *>
                    depthWInArg := 0;
                    LOOP (* Thru array levels of arg. *)
                      depthWInTopConstr
                        := constr.depth + 1 (*For arg*) + depthWInArg;
                      IF depthWInTopConstr >= LAST (top.levels^) THEN EXIT END;
                      argLength := argConstr.levels^[depthWInArg].staticLen;
                      CheckArgStaticLength
                        (constr, top.levels^ [depthWInTopConstr], argLength,
                         depthWInTopConstr);
                      INC (depthWInArg);
                    END (*LOOP*);
                    AssignStmt.CheckStaticRTErrExec
                      (constr.semEltType, argConstr, cs,
                       (*VAR*)Code := RTErrorCode, (*VAR*)Msg := RTErrorMsg);
                    MergeRTError (top, RTErrorCode, RTErrorMsg);
                  END;
                ELSE (* Arg is not an array constructor. *)
                  Error.Count (priorErrCt, priorWarnCt);
                  NoteUseTargetVar (argExpr);
                  AssignStmt.CheckStaticRTErrExec
                    (constr.semEltType, argExpr, cs,
                     (*VAR*)Code := RTErrorCode, (*VAR*)Msg := RTErrorMsg);
                  MergeRTError (top, RTErrorCode, RTErrorMsg);
                  Error.Count (laterErrCt, laterWarnCt);
                  IF laterErrCt > priorErrCt THEN
                    argExpr := NIL
                  ELSE
                    (* Not array constructor => no need to call Represent. *)
                    argRepType := Expr.RepTypeOf (argExpr);
                    depthWInArg := 0;
                    LOOP (* Thru array levels of arg. *)
                      depthWInTopConstr
                        := constr.depth + 1 (*For arg*) + depthWInArg;
                      IF depthWInTopConstr >= LAST (top.levels^) THEN EXIT END;
                      IF NOT ArrayType.Split
                               (argRepType, (*VAR*) argIndexType, (*VAR*) argEltType)
                      THEN EXIT
                      END;
                      IF argIndexType # NIL THEN
                        argLength := LengthOfOrdType (argIndexType);
                        CheckArgStaticLength
                          (constr, top.levels^ [depthWInTopConstr], argLength,
                           depthWInTopConstr);
                      END;
                      argRepType := argEltType;
                      INC (depthWInArg);
                    END (*LOOP*)
                  END
                END
              END (*IF not broken*)
            END
          END (*IF argExpr # NIL*)
        END (*WITH argExpr*)
      END (*FOR*)
    END (*WITH argLevelInfo*);

    constr.state := StateTyp.Checked;
  END CheckRecurse;

(* --------- Things dependent on Check having been done. -------- *)

(* EXPORTED: *) 
PROCEDURE ConstSubscript
  (array, indexExpr: Expr.T;  VAR resultExpr: Expr.T): (*Success*) BOOLEAN =
(* Will look through a ConsExpr. *)
(* PRE: array is Checked. *)
(* PRE: indexExpr is Checked. *)
  VAR constr: T;
  VAR i, n: INTEGER;
  VAR t: Type.T;
  VAR int, min, max, offs: Target.Int;
  VAR b: BOOLEAN;
  BEGIN
    <* ASSERT array.checked *>
    constr := ArrayConstrExpr (array);
    IF constr = NIL THEN RETURN FALSE END;
    <* ASSERT indexExpr.checked *>

    IF ArgCt (constr) <= 0 THEN RETURN FALSE END;
    n := LAST (constr.args^);
    indexExpr := Expr.ConstValue (indexExpr);
    IF (NOT IntegerExpr.Split (indexExpr, int, t))
      AND (NOT EnumExpr.Split (indexExpr, int, t)) THEN
      RETURN FALSE;
    END;
    IF constr.semIndexType = NIL THEN (* Open array. *)
      min := TInt.Zero;
      b := TInt.FromInt (n, max);
      <* ASSERT b *>
    ELSE
      EVAL Type.GetBounds (constr.semIndexType, min, max);
    END;
    IF TInt.GT (int, max) THEN RETURN FALSE END;
    (* Subtract lower bound, giving a zero-based subscript. *)
    IF NOT TInt.Subtract (int, min, offs) THEN RETURN FALSE END;
    IF TInt.LT (offs, TInt.Zero) THEN RETURN FALSE END;
    IF NOT TInt.ToInt (offs, i) THEN RETURN FALSE END;

    IF (i <= n) THEN resultExpr := constr.args^[i]; RETURN TRUE END;
    IF (constr.dots) THEN resultExpr := constr.args^[n]; RETURN TRUE END;
(* TODO: ^This would benefit from args being changed to fixed. Huh? *)    
    RETURN FALSE;
  END ConstSubscript;

(* EXPORTED: *) 
PROCEDURE ShapeCheckNeeded (expr: Expr.T): BOOLEAN =
(* PRE: If expr is an array constructor, it is top-level and Checked. *)
(* Assigning expr requires a RT array shape check by the assignment.  That
   is so unless expr is an array constructor that takes care of the shape
   checks itself: any other array (a designator, a call, a named constant)
   has the shape it has, and nothing else compares it with the assigned
   variable's. *)
(* Will look through a ConsExpr. *)
  VAR top: T;
  BEGIN
    top := ArrayConstrExpr (expr);
    IF top = NIL THEN RETURN TRUE END;
    <* ASSERT NOT top.isNested *>
    IF top.isNamedConst THEN RETURN TRUE END;
    <* ASSERT top.state >= StateTyp.Representing *>
      (* ^So targetType is final. *)
    IF top.targetType = NIL THEN RETURN TRUE END;
    IF OpenArrayType.OpenDepth (top.targetType) = 0 THEN RETURN FALSE END;
    RETURN NOT UseTargetVar (top)
  END ShapeCheckNeeded;

(* Externally dispatched-to: *)
PROCEDURE StaticLength (constr: T): INTEGER =
(* PRE: constr.checked. *)
  BEGIN
    <* ASSERT constr.checked *>
    RETURN constr.eltCt;
  END StaticLength;

(* Externally dispatched-to: *)
PROCEDURE IsZeroes (constr: T;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
(* PRE: constr.checked. *)
  BEGIN
    IF constr.args = NIL THEN RETURN TRUE (*Vacuously*) END;
    FOR i := 0 TO LAST (constr.args^) DO
      IF NOT Expr.IsZeroes (constr.args^[i]) THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END IsZeroes;

(* Externally dispatched-to: *)
PROCEDURE Evaluate (constr: T): Expr.T =
(* PRE: constr.checked. *)
(* Return a constant expr if constr is constant, otherwise NIL. *)
(* NOTE: This will fold any constant argument in place, even if the
         whole constructor is not constant. *)
  VAR expr: Expr.T;
  BEGIN
    IF NOT constr.evalAttempted THEN
      constr.evalAttempted := TRUE;
      constr.is_const := TRUE;
      FOR i := 0 TO LAST (constr.args^) DO
        WITH arg = constr.args^[i] DO
          expr := Expr.ConstValue (arg);
          (* ^This will change arg in place to its constant value, if it has one. *)
          IF expr = NIL
          THEN constr.is_const := FALSE;
          ELSE arg := expr;
          END;
        END (*WITH*)
      END;
    END;
    IF constr.is_const
    THEN RETURN constr;
    ELSE RETURN NIL;
    END;
  END Evaluate;

(* Externally dispatched-to: *)
PROCEDURE GenFPLiteral (constr: T;  buf: M3Buf.T) =
(* PRE: constr.checked. *)
(* "FP" is for "fingerprint". *)
  VAR argCt: INTEGER;
  VAR expr: Expr.T;
  BEGIN
    <* ASSERT constr.checked *>
    argCt := ArgCt (constr);
    M3Buf.PutText (buf, "ARRAY<");
    FOR i := 0 TO argCt-1 DO
      IF (i > 0) THEN M3Buf.PutChar (buf, ',') END;
      Expr.GenFPLiteral (constr.args^[i], buf);
    END;
    IF constr.semIndexType # NIL AND constr.dots AND constr.eltCt > argCt THEN
      expr := constr.args^[argCt-1];
      expr := Expr.ConstValue (expr);
      FOR i := argCt TO constr.eltCt DO
(* FIXME^ reintroduce the change below by making this loop go to constr.eltCt-1. *)
      (* NOTE: Earlier, this loop incorrectly went to eltCt.  Fixing this
               could make earlier-written pickles unreadable by currently-
               compiled code. *)
        M3Buf.PutChar (buf, ',');
        Expr.GenFPLiteral (expr, buf);
      END;
    END;
    M3Buf.PutChar (buf, '>');
  END GenFPLiteral;

(* --------------------- Representation ------------------- *)

(* EXPORTED: *)
PROCEDURE NoteTargetType (expr: Expr.T; type: Type.T) =
(* PRE: If expr is an array constructor, it is top-level.
   If so, arrange for it to be compiled having type 'type'. *)
(* Will look through a ConsExpr. *)
  VAR top: T;
  VAR baseType: Type.T; 
  BEGIN
    top := ArrayConstrExpr (expr);
    IF top = NIL THEN RETURN END;
    <* ASSERT NOT top.isNested *>
    baseType := Type.StripPacked (type);
(* CHECK: What if it really is packed?  This can happen if the top-level
          constructor is a field. *)
    IF baseType = NIL THEN RETURN END;
    IF baseType = top.targetType THEN (* No change. *) RETURN END;
    IF top.targetType = NIL THEN (* First time noted. *)
      IF top.state >= StateTyp.Representing
      THEN (* Too late to use this info. *)
        Error.Info ("Target type supplied too late to use -- "
                    & "harmless except for possible efficiency loss.");
        RETURN
      ELSE
        top.targetType := baseType;
      END;
    ELSE
      Error.Info ("Target type changed -- "
                   & "harmless except for possible efficiency loss.");
      top.targetType := baseType;
    END;
  (* Represent (top); *)
  END NoteTargetType;
  
PROCEDURE IndexTypeForLength (length: INTEGER; origin: INTEGER): Type.T =
(* Type [0..length-1] *)
  VAR result: Type.T;
  VAR LastTI: Target.Int;
  BEGIN
    WITH b = TInt.FromInt (length-1, LastTI) DO <* ASSERT b *> END;
    result := SubrangeType.New (TInt.Zero, LastTI, Int.T, builtin := FALSE);
    (* Don't call Type.Check on 'result'.  Type.Check expects syntactic
       expressions for the bounds, and 'result' doesn't have them. *)
    result.origin := origin;
(* TODO: Cache these types, possibly inside SubrangeType. *)
    RETURN result; 
  END IndexTypeForLength; 

(* Special values for checking element packings: *)
CONST eltPackInconsistent = - 1;
CONST eltPackIrrelevant = - 2;

PROCEDURE CommonEltPack
  (top: T; superType, subType: Type.T; depth: INTEGER): INTEGER =
(* Common eltPack of both types, most interestingly when superType
   is open and subType is fixed.
   eltPackIrrelevant, if these are not array types.
   eltPackInconsistent, if element packings are unequal.
   otherwise, the common eltPack. *)
(* PRE: Both superType and subType are assignable to top.levels^[depth].repType *)
(* PRE: subType <: superType, not necessarily properly. *)

  VAR result: INTEGER;
  VAR superIndexType, superEltType: Type.T; 
  VAR subIndexType, subEltType : Type.T; 
  VAR subEltPack, superEltPack, deeperStaticLen, deeperEltPack: INTEGER;
  VAR subIsArray, superIsArray: BOOLEAN;

  BEGIN
    WITH levelInfo = top.levels^ [depth] DO
      IF levelInfo.FixedOpenChecked THEN RETURN levelInfo.levEltPack END;
      subIsArray
        := ArrayType.Split (* Skips naming and packing. *)
             (subType, (*VAR*)subIndexType, (*VAR*)subEltType);
      superIsArray
        := ArrayType.Split
             (superType, (*VAR*)superIndexType, (*VAR*)superEltType);
      <* ASSERT subIsArray = superIsArray *>
      IF NOT subIsArray THEN result := eltPackIrrelevant;
      ELSE
        IF superIndexType # NIL
        THEN (* Both superType and subType are fixed arrays. *)
          <* ASSERT subIndexType # NIL *>
          subEltPack := ArrayType.EltPack (subType);
          superEltPack := ArrayType.EltPack (superType);
          <* ASSERT subEltPack = superEltPack *>
          <* ASSERT subEltPack = levelInfo.levEltPack *>
          result := subEltPack; (* Both are the same, by assignability.*)
        ELSIF subIndexType = NIL
        THEN (* Both superType and subType are open arrays. *)
          (* No negative info about this level, but must check deeper. *)
          deeperEltPack
            := CommonEltPack (top, superEltType, subEltType, depth + 1);
          IF deeperEltPack = eltPackInconsistent
          THEN (* Inconsistent propagates to the top. *)
            result := eltPackInconsistent;
          ELSE
            result := deeperEltPack;
            (* ^Any shallower levels will both be open, and their lengths
                will be ensured equal by other mechanisms, static or dynamic,
                so no need to take the lengths into account. *)
          END
        ELSE (* superType is open, subType is fixed. *)
          (* The interesting case.  A fixed/open pair. *)
          deeperEltPack
            := CommonEltPack (top, superEltType, subEltType, depth + 1);
          IF deeperEltPack = eltPackInconsistent
          THEN (* Inconsistent propagates to the top. *)
            result := eltPackInconsistent;
          ELSIF deeperEltPack = eltPackIrrelevant
          THEN (* This is the deepest array level. *)
            subEltPack := ArrayType.EltPack (subType);
            superEltPack := OpenArrayType.EltPack (superType);
            <* ASSERT superEltPack = subEltPack *> (* By assignability. *)
            <* ASSERT levelInfo.levEltPack = subEltPack *>
            result := subEltPack;
          ELSE (* super has > 1 open levels, all matching fixed sub levels. *)
            subEltPack := ArrayType.EltPack (subType);
            deeperStaticLen := top.levels^ [depth+1].staticLen;
            IF deeperStaticLen < 0 THEN deeperStaticLen := 1 END;
            superEltPack := deeperStaticLen * deeperEltPack;
            IF superEltPack # subEltPack THEN (* An inconsistency. *)
              result := eltPackInconsistent;
            ELSE
              <* ASSERT levelInfo.levEltPack = subEltPack *>
              (* All fixed-typed cousins have deeperStaticLen.  So if
                 any of them matches the one open type here, they all will. *)
              result := subEltPack;
            END
          END
        END
      END;
      levelInfo.FixedOpenChecked := TRUE;
      RETURN result;
    END (*WITH*) 
  END CommonEltPack;

PROCEDURE CheckFixedOpenEltPack (top: T; typeX, typeY: Type.T; depth: INTEGER)
: BOOLEAN (* Not known to be bad. *) =
(* PRE: top is a top-level constructor. *)
(* PRE: typeX and typeY are both assignable to repType of levels at 'depth'.
        Thus they can differ from it and each other only in fixedness vs.
        openness in each corresponding dimension. *)
(* This is all to ensure that fixed and open arrays of same element type and
   that are copied-between have the same element packing.  This could maybe
   be inferred from type checking, but it is rather complicated to do so.
   So we verify it with this and its helper procedure CommonEltPack. *)
  VAR eltPack: INTEGER;
  BEGIN
    <* ASSERT top.depth = 0 *>
    IF NOT ArrayType.Is (typeX) THEN RETURN TRUE END;
    IF NOT ArrayType.Is (typeY) THEN RETURN TRUE END;
    IF typeX = NIL OR typeY = NIL THEN RETURN TRUE END;
    IF typeX = ErrType.T OR typeY = ErrType.T THEN RETURN TRUE END;
    IF Type.IsEqual (typeX, typeY, NIL) THEN RETURN TRUE END;
    IF OpenArrayType.Is (typeX) THEN
      eltPack := CommonEltPack (top, typeX, typeY, depth)
    ELSE
      eltPack := CommonEltPack (top, typeY, typeX, depth)
    END;
    RETURN eltPack # eltPackInconsistent
  END CheckFixedOpenEltPack;

PROCEDURE EltPackAndCount (top: T) =
  (* Compute eltPack and static element count product, inside to out. *)
  VAR eltPack, deeperStaticFlatEltCt, repOpenDepth: INTEGER;
  BEGIN
    repOpenDepth := OpenArrayType.OpenDepth (top.repType);
    deeperStaticFlatEltCt := 1;
    FOR depth := LAST(top.levels^) - 1 TO 0 BY - 1 DO
      WITH levelInfo = top.levels ^[depth] DO
        IF levelInfo.staticLen >= 0
        THEN 
          levelInfo.staticFlatEltCt
            := deeperStaticFlatEltCt * levelInfo.staticLen;
          deeperStaticFlatEltCt := levelInfo.staticFlatEltCt;
        ELSE (* Start the product over. *)
          deeperStaticFlatEltCt := 1;
        END;
        
        IF depth >= repOpenDepth THEN  (* Fixed array. *)
          levelInfo.levEltPack := ArrayType.EltPack (levelInfo.repType);
        ELSE (* Open array. *)
          IF depth = repOpenDepth - 1 THEN (* deepest open level. *)
            eltPack := OpenArrayType.EltPack (levelInfo.repType);
          END;
          levelInfo.levEltPack := eltPack;
          IF eltPack >= 0 AND levelInfo.staticLen >= 0 THEN
            eltPack := eltPack * levelInfo.staticLen
              (* ^ Will propagate one level shallower. *);
          ELSE eltPack := eltPackIrrelevant
               (* Will propagate all levels shallower. *);
          END;
        END;
      END (*WITH*);
    END (*FOR*);
  END EltPackAndCount;

PROCEDURE NewArrayType (indexType, eltType, oldType: Type.T): Type.T =
  VAR Result: Type.T;
  VAR info: Type.Info;
  BEGIN
    Result := ArrayType.New (indexType, eltType);
    IF PackedType.Is (oldType) THEN
      EVAL Type.CheckInfo (oldType, info);
      Result := PackedType.New (info.size, Result);
    END;
    RETURN Result;
  END NewArrayType;

PROCEDURE Represent (top: T) =
(* PRE: top is the top of a tree of array constructors. *)
(* Construct the representation for this constructor tree.
   This is postponed from Check until here to give clients needed opportunity
   to call NoteTargetType first. *)
  VAR levelType, levelIndexType, levelEltType, semIndexType: Type.T;
  VAR semEltType, repType, repIndexType, repEltType, repSuccType: Type.T;
  VAR locStaticLen, deeperStaticFlatEltCt, deepestArrayDepth, eltsSize: INTEGER;
  VAR eltPack: INTEGER;
  VAR topRepTypeInfo: Type.Info;
  VAR repSuccIsOpen, repSuccHasChanged, fixedOpenOK, b: BOOLEAN;
  BEGIN
    <* ASSERT top.depth = 0 *>
    IF top.state >= StateTyp.Represented THEN RETURN END;
    <* ASSERT top.state >= StateTyp.Checked *>
    IF top.broken THEN
      top.state := StateTyp.Represented;
      RETURN
    END;
    top.state := StateTyp.Representing;
    deepestArrayDepth := LAST(top.levels^) - 1;
    IF top.targetType # NIL AND top.targetType # top.semType THEN
(* CHECK: Callers will likely duplicate this assignability check.
          Can we eliminate the duplication? *)
      top.targetType := Type.Check (top.targetType);
      IF NOT Type.IsAssignable (top.targetType, top.semType) THEN
        Error.Msg
          ( "Array constructor is not assignable to expected type ( 2.6.8).");
        top.broken := TRUE;
        top.state := StateTyp.Represented;
        RETURN;
      END;

      (* Collect any static lengths from top.targetType into levels. *)
      (* Do it outside in. *)
      levelType := top.targetType;
      FOR depth := 0 TO deepestArrayDepth DO
        WITH levelInfo = top.levels^[depth] DO
          b := ArrayType.Split
                 (levelType, (*VAR*)levelIndexType, (*VAR*)levelEltType);
          <* ASSERT b *>
          locStaticLen := LengthOfOrdType (levelIndexType);
          IF locStaticLen >= 0 THEN
            IF levelInfo.staticLen = Expr.lengthNonStatic
            THEN (* semType is open in this dimension.  Make level static. *)
              levelInfo.staticLen := locStaticLen
            ELSIF locStaticLen # levelInfo.staticLen THEN
              (* This is a statically detected error of normally runtime kind. *)
              (* This is really not the best place to do this.  It would be
                 better to do it in Formal and AssignStmt.  But that entails
                 substantial, widespread rework.  Only because we were given
                 top.targetType, can we do it here. *)
              Error.Warn
                (depth,
                 "Shape mismatch will occur at runtime (2.3.1), at depth "
                 & Fmt.Int (depth));
              MergeRTError
                (top, CG.RuntimeError.IncompatibleArrayShape,
                 "Shape mismatch, depth " & Fmt.Int (depth));
              top.broken := TRUE;
              top.state := StateTyp.Represented;
              RETURN
            END;
          END;
          levelType := levelEltType;
        END
      END;
    END;
    
    (* An empty level has no elements, so the levels inside it get no
       length from any argument: give them length zero, or a dynamic
       level's run-time dope would carry no length at all. *)
    VAR empty := FALSE;
    BEGIN
      FOR depth := 0 TO deepestArrayDepth DO
        WITH levelInfo = top.levels^[depth] DO
          IF empty AND levelInfo.staticLen = Expr.lengthNonStatic THEN
            levelInfo.staticLen := 0;
          END;
          IF levelInfo.staticLen = 0 THEN empty := TRUE END;
        END;
      END;
    END;

    (* Construct the repType for the top-level constructor. *)
    IF top.targetType = NIL
    THEN (* repType comes solely from the array constructor and its semType.
            Build it inside to out. *)
      repSuccIsOpen := FALSE; (* The innermost, non-array level. *)
      repSuccHasChanged := FALSE;
      repSuccType := top.levels ^[LAST (top.levels ^)].semType;
      deeperStaticFlatEltCt := 1;
      eltPack := ArrayType.EltPack (top.levels ^[deepestArrayDepth].semType);
      FOR depth := deepestArrayDepth TO 0 BY - 1 DO
        WITH levelInfo = top.levels ^[depth] DO
          b := ArrayType.Split
                 (levelInfo.semType, (*VAR*)semIndexType, (*VAR*)semEltType);
          <* ASSERT b *>
          IF semIndexType = NIL (* SemType is open in this dimension, *)
             AND levelInfo.staticLen >= 0 
                 (* but it's statically constrained by context, *)
             AND NOT repSuccIsOpen 
               (* ^and not forced open by an inner open dimension. *)
          THEN (* Make it fixed in the repType. *)
            repIndexType
              := IndexTypeForLength (levelInfo.staticLen, top.origin);
            levelInfo.repIndexType := repIndexType;
            levelInfo.repType
               := NewArrayType (repIndexType, repSuccType, levelInfo.semType);
            levelInfo.repType := Type.Check (levelInfo.repType);
            repSuccHasChanged := TRUE;
          ELSE
            repIndexType := semIndexType;
            levelInfo.repIndexType := repIndexType;
            IF repSuccHasChanged
            THEN (* Same indexType, different eltType pointer. *)
              levelInfo.repType
                 := NewArrayType (repIndexType, repSuccType, levelInfo.semType);
              levelInfo.repType := Type.Check (levelInfo.repType);
            ELSE
              levelInfo.repType := levelInfo.semType;
            END;
          END;

          repSuccType := levelInfo.repType;
          IF repIndexType = NIL THEN repSuccIsOpen := TRUE END;
        END (*WITH*);
      END (*FOR*);
      top.repType := Type.StripPacked (repSuccType);
      top.levels ^[0].repType := top.repType;
      EltPackAndCount (top);
      IF top.shallowestDynDepth >= 0 THEN
        WITH levelInfo = top.levels ^[top.deepestDynDepth] DO
          IF OpenArrayType.EltPack (levelInfo.repType) MOD Target.Byte # 0 THEN
            Error.Int
              ( top . deepestDynDepth,
                "CM3 restriction: Elements of dynamic-length array "
                & "constructor must have byte-multiple size. Dimension:" );
            top.broken := TRUE;
          END;
        END (*WITH*);
      END;
    ELSE (* repType is targetType. Just copy targetType component pointers. *)
         (* Do it outside in. *)
      repType := top.targetType;
      FOR depth := 0 TO deepestArrayDepth DO
        WITH levelInfo = top.levels ^[depth] DO
          b := ArrayType.Split
                 (repType, (*VAR*)repIndexType, (*VAR*)repEltType);
          <* ASSERT b *>
          IF depth = 0 THEN
            top.repType := Type.StripPacked (repType);
            levelInfo.repType := top.repType;
          ELSE
            levelInfo.repType := repType;
          END;
          levelInfo.repIndexType := repIndexType;

          (* Develop shallowestDynDepth and deepestDynDepth. *)
          IF levelInfo.staticLen = Expr.lengthNonStatic THEN
            (* All cousins at 'depth' are open and nonstatic. *)
            top.deepestDynDepth := depth;
            IF top.shallowestDynDepth < 0 THEN
              top.shallowestDynDepth := depth;
            END
          END;
          repType := repEltType;              
        END (*WITH*);
      END (*FOR*);

      EltPackAndCount (top);
    END (*ELSE targetType # NIL*);

    (* Compute representation sizes. *)
    IF top.shallowestDynDepth >= 0
    THEN (* Nonstatic. No static allocation. *)
      top.staticEltsSize :=0;
    ELSE
      eltsSize := ArrayType.EltPack (top.levels^[deepestArrayDepth].repType);
      FOR depth := 0 TO deepestArrayDepth DO
        locStaticLen := top.levels^[depth].staticLen;
        <* ASSERT locStaticLen >= 0 *>
        eltsSize := eltsSize * locStaticLen;
      END (*FOR*);
      top.staticEltsSize := eltsSize;
    END;
    top.repOpenDepth := OpenArrayType.OpenDepth (top.repType);
    IF top.repOpenDepth = 0 THEN
      top.dopeSize := 0
    ELSE
      top.dopeSize
        := Target.Address.size + top.repOpenDepth * Target.Integer.size;
    END;
    top.totalSize := top.dopeSize + top.staticEltsSize;

    (* Compute representation alignments. *)
    EVAL Type.CheckInfo (top.repType, topRepTypeInfo);
    top.topRepAlign := topRepTypeInfo.alignment;
    top.topEltsAlign := ArrayType.EltAlign (top.repType);
    IF top.topEltsAlign < Target.Word8.align THEN
      Error.Int
        (top.topEltsAlign,
         "CM3 restriction: array constructor cannot have sub-byte alignment.");
      top.topEltsAlign := Target.Word8.align;
    END;

    (* Make sure matching fixed and open arrays have the same eltPack. *)
    fixedOpenOK
      := CheckFixedOpenEltPack (top, top.semType, top.repType, depth := 0);
    <* ASSERT fixedOpenOK *>

    (* Apply repType to the tree of array constructors and Check.*)
    RepresentRecurse (top);
    
    (* NOTE: Trying to Check top.semType and top.repType now will segfault in
             Builder when elements are opaque,  due to Host.env being NIL. *)

    <* ASSERT top.repType # NIL *>
    top.state := StateTyp.Represented
  END Represent;

PROCEDURE RepresentRecurse (constr: T) =
  VAR top, argConstr: T;
  VAR argCt: INTEGER;
  VAR argRepType: Type.T;
  VAR argExpr: Expr.T;
  VAR fixedOpenOK: BOOLEAN;
  BEGIN
    <* ASSERT constr.state >= StateTyp.Checked *>
    constr.state := StateTyp.Representing;
    IF NOT constr.broken THEN
      top := constr.top;
      argCt := ArgCt (constr);

      (* Traverse the arguments, copying representation types into them. *)
      WITH argLevelInfo = top.levels^ [constr.depth + 1] DO
        FOR i := 0 TO argCt - 1 DO
          argExpr := constr.args^[i];
          IF argExpr # NIL THEN
            argConstr := ArrayConstrExpr (argExpr);
            IF argConstr # NIL THEN
              IF argConstr.depth > 0 THEN
                (* argConstr is an inner array constructor. *)
                RepresentRecurse (argConstr);
              ELSE
                (* argConstr is a named-constant, top-level array constructor. *)
                Represent (argConstr) (* In case it's a forward reference. *);
              END;
            ELSE (* argExpr is non-array or non-constructor. *)
              argRepType := Expr.RepTypeOf (argExpr);
              fixedOpenOK
                := CheckFixedOpenEltPack
                     (top,
                      argLevelInfo.repType, argRepType, constr.depth + 1);
              <* ASSERT fixedOpenOK *>
            END
          END
        END (*FOR args*);
      END (*WITH argLevelInfo*);

      (* Copy repType from level to constructor. *)
      IF constr # top THEN
        constr.repType := top.levels^[constr.depth].repType;
      END;
    END;
    constr.state := StateTyp.Represented;
  END RepresentRecurse;

(* ---------------- Dependent on Represent ---------------- *)

PROCEDURE Classify (top: T) =
(* Classify the method/location for storing the constructor's value. *)
(* PRE: top.state >= StateTyp.Represented. *)
  BEGIN
    IF top.resultKind # RKTyp.RKUnknown THEN RETURN END;
    <* ASSERT top.depth = 0 *>
    <* ASSERT top.state >= StateTyp.Represented *>
    IF Evaluate (top) # NIL THEN (* It's a constant. *)
      top.resultKind := RKTyp.RKGlobal
    ELSIF UsesAssignProtocol (top)
    THEN (* Build value directly into final location. *)
      IF top.repOpenDepth <= 0
      THEN top.resultKind := RKTyp.RKDirectElts;
      ELSE top.resultKind := RKTyp.RKDirectDoped;
      END
    ELSE (* Create and build into a temporary, to be copied later. *)
      IF top.repOpenDepth <= 0
      THEN top.resultKind := RKTyp.RKTempElts;
      ELSIF top.shallowestDynDepth < 0
      THEN top.resultKind := RKTyp.RKTempStatic;
      ELSE top.resultKind := RKTyp.RKTempDyn
      END
    END;
  END Classify; 

(* EXPORTED: *) 
PROCEDURE GetBounds
  (expr: Expr.T;  VAR min, max: Target.Int): (* Success *) BOOLEAN =
(* Will look through a ConsExpr. *)
  VAR constr: T;
  VAR b: BOOLEAN;
  BEGIN
    constr := ArrayConstrExpr (expr);
    IF constr = NIL THEN RETURN FALSE END;
    IF constr.semIndexType = NIL THEN (* open array type *)
      min := TInt.Zero;
      b := TInt.FromInt (ArgCt (constr) - 1, max);
      RETURN b;
    ELSE
      RETURN Type.GetBounds (constr.semIndexType, min, max);
    END;
  END GetBounds;

(* Externally dispatched-to: *)
PROCEDURE TypeOf (constr: T): Type.T =
(* PRE: constr is Checked. *)
  BEGIN
    <* ASSERT constr.state >= StateTyp.Checked *>
    <* ASSERT constr.depth = 0 *>
    <* ASSERT constr.type # NIL *>
    RETURN constr.type;
  END TypeOf;

(* Externally dispatched-to: *)
PROCEDURE RepTypeOf (constr: T): Type.T =
(* PRE: constr is Checked. *)
  BEGIN
    <* ASSERT constr.state >= StateTyp.Checked *>
    <* ASSERT constr.depth = 0 *>
    Represent (constr.top);
    IF constr.repType = NIL THEN
      <* ASSERT constr.broken *>
      RETURN constr.semType END;
    RETURN constr.repType;
  END RepTypeOf;

(* --- Prep --- *)

(* EXPORTED: *)
PROCEDURE NoteUseTargetVar (expr: Expr.T) =
(* NOOP if expr is not an array constructor.  Otherwise: *)
(* PRE: expr is top-level *)
(* Arrange to use LHS from the CG stack to set nonstatic shape components. *)
(* Will look through a ConsExpr. *)
  VAR top: T;
  BEGIN
    top := ArrayConstrExpr (expr);
    IF top = NIL THEN RETURN END;
    <* ASSERT NOT top.isNested *>
    IF top.state >= StateTyp.Prepped THEN  (* Called too late. *)
      Error.Info
        ("ArrayExpr.NoteUseTargetVar called too late"
         & " -- harmless but for possible efficiency loss." );
      RETURN
    END;
    <* ASSERT NOT top.useTargetVarLocked *>
    top.useTargetVar := TRUE;
  END NoteUseTargetVar;

PROCEDURE UseTargetVar (top: T): BOOLEAN =
(* SIDE EFFECTS !! *)
(* PRE: top is top-level. *)
  BEGIN
    <* ASSERT NOT top.isNested *>
    IF top.isNamedConst THEN RETURN FALSE END;
    top.useTargetVarLocked := TRUE;
    RETURN top.useTargetVar;
  END UseTargetVar;
  
(* Externally dispatched-to: *)
PROCEDURE UsesAssignProtocol (expr: Expr.T): BOOLEAN =
(* PRE: IF expr is an array constructor, THEN it is top-level. *)
(* Will look through a ConsExpr. *)
  VAR top: T;
  BEGIN
    top := ArrayConstrExpr (expr);
    IF top = NIL THEN RETURN FALSE END;
    <* ASSERT NOT top.isNested *>
    IF top.is_const THEN  (* The constant protocol. *)
      RETURN FALSE
    END;
    IF top.doDirectAssign THEN RETURN TRUE END;
    RETURN UseTargetVar (top)     
  END UsesAssignProtocol;

(* Externally dispatched-to: *)
PROCEDURE PrepLV (top: T; <*UNUSED*>traced: BOOLEAN) =
  BEGIN
    Prep (top);
  END PrepLV;

(* Externally dispatched-to: *)
PROCEDURE Prep (top: T) =
(* PRE: top.depth = 0. *)
  (* Must be called IFF top is the top of a tree of array constructors. *)
  BEGIN
    <* ASSERT top.depth = 0 *>
    IF top.broken THEN
      top.state := MAX (top.state , StateTyp.Prepped);
      RETURN
    END;
    IF Evaluate (top) # NIL (* Won't change if Prep is recalled. *)
    THEN (* It's a constant. *)
      top.inConstArea := TRUE
      (* Postpone InnerPrep until Compile, when we will have globalOffset
         and globalEltsOffset to build into. *)
    ELSIF NOT UsesAssignProtocol (top)
    THEN InnerPrep (top)
 (* ELSE postpone InnerPrep until Compile & InnerCompile, when LHS will
    have been pushed. *)
    END;
  END Prep;

(* Externally dispatched-to: *)
PROCEDURE PrepLiteral (constr: T; type: Type.T; inConstArea: BOOLEAN) =
(* If NOT inConstArea, set up to compile into the initialized global variable area. *)
  VAR top: T;
  BEGIN
    top := constr.top;
    <* ASSERT top.checked *>
    IF top.broken THEN
      top.state := MAX (top.state , StateTyp.Prepped);
      RETURN
    END;
    <* ASSERT Evaluate (top) # NIL *>
    top.targetType := type;
    top.inConstArea := inConstArea;
    Represent (top);
    (* Postpone InnerPrep until GenLiteral, when we will have
       globalOffset and globalEltsOffset to build into. *)
  END PrepLiteral;

PROCEDURE GenEvalFixingInfo
  (top: T; fixingDopeVal: CG.Val; fixingExprDepth: INTEGER) =
(* PRE: top is a top-level array constructor. *)
(* PRE: NOT top.broken. *)
(* Gen RT code to compute eltBytepackVal and fixingLenVal, for all
   fully dynamic levels . *)
  VAR depthWInFixingExpr, depthWInTopConstr: INTEGER;
  VAR eltPack, eltByteSize: INTEGER;
  VAR repType: Type.T;
  BEGIN
    IF top.shallowestDynDepth < 0 THEN (* No RT fixing info needed. *)
    RETURN END;
    IF top.fixingInfoComputed THEN (* We already did this. *) RETURN END;

    (* Go through the dynamic levels inside to out. *)
    depthWInTopConstr := top.deepestDynDepth;

    repType := top.levels^[depthWInTopConstr].repType;
    <* ASSERT OpenArrayType.Is (repType) *>
    eltPack := top.levels^ [top.deepestDynDepth].levEltPack;
    <* ASSERT eltPack MOD Target.Byte = 0 *>
    eltByteSize := eltPack DIV Target.Byte;
    IF eltByteSize > 1 THEN
      CG.Load_intt (eltByteSize);
    END;
    
    LOOP
      <* ASSERT top.shallowestDynDepth <= depthWInTopConstr *>
      depthWInFixingExpr := depthWInTopConstr - fixingExprDepth;
      WITH levelInfo = top.levels^[depthWInTopConstr] DO
        CG.Push (fixingDopeVal);
        CG.Open_size (depthWInFixingExpr) (* *length* *);
        levelInfo.fixingLenVal := CG.Pop ();
        CG.Push (levelInfo.fixingLenVal);
        IF depthWInTopConstr < top.deepestDynDepth OR eltByteSize > 1 THEN
          CG.Multiply (Target.Integer.cg_type);
        END; 
        levelInfo.eltBytepackVal := CG.Pop ();
        IF depthWInTopConstr <= top.shallowestDynDepth THEN
          EXIT
        ELSE 
          CG.Push (levelInfo.eltBytepackVal);
          DEC (depthWInTopConstr);
        END;
      END (*WITH*);
    END (*LOOP*);
    top.fixingInfoComputed := TRUE;
  END GenEvalFixingInfo;

PROCEDURE InitVarDope (top: T; var: CG.Var) =
(* PRE: top.depth = 0. *)
  VAR length: INTEGER;
  BEGIN
    IF top.repOpenDepth > 0 THEN
      CG.Load_addr_of
        (var, top.dopeSize, Target.Integer.align (*Irrelevant*)); 
      CG.Store
        (var, M3RT.OA_elt_ptr, Target.Address.size,
         Target.Address.align, Target.Address.cg_type);
      FOR i := 0 TO top.repOpenDepth - 1 DO
        length := top.levels^[i].staticLen;
        <* ASSERT length >= 0 *>
        CG.Load_intt (length);
        CG.Store
          (var, M3RT.OA_size_0 + i * Target.Integer.size, Target.Integer.size,
           Target.Integer.align, Target.Integer.cg_type);
      END
    END
  END InitVarDope; 

PROCEDURE InitValDope (top: T; val: CG.Val; VAR eltsAddrVal: CG.Val) =
(* PRE: top.depth = 0. *)
  VAR length: INTEGER;
  BEGIN
    IF top.repOpenDepth <= 0 THEN
      CG.Push (val);
      eltsAddrVal := CG.Pop ();
    ELSE
      (* Elements pointer. *)
      CG.Push (val);
      CG.Boost_addr_alignment (Target.Address.align);
      CG.Push (val);
      CG.Boost_addr_alignment (Target.Address.align);
      CG.Add_offset (top.dopeSize);
      eltsAddrVal := CG.Pop ();
      CG.Push (eltsAddrVal);
      CG.Boost_addr_alignment (top.topEltsAlign);
      CG.Store_indirect
        (Target.Address.cg_type, M3RT.OA_elt_ptr, Target.Address.size);

      (* Shape. *)
      FOR i := 0 TO top.repOpenDepth - 1 DO
        length := top.levels^[i].staticLen;
        <* ASSERT length >= 0 *>
        CG.Push (val);
        CG.Boost_addr_alignment (Target.Integer.align);
        CG.Load_intt (length);
        CG.Store_indirect
          (Target.Integer.cg_type, M3RT.OA_size_0 + i * Target.Integer.size,
           Target.Integer.size);
      END
    END
  END InitValDope;

PROCEDURE InnerPrep (top: T) =
(* PRE: top.depth = 0. *)
  (* Must be called IFF top is the top of a tree of array constructors. *)
  (* PRE LHS addr is on CG stack IFF UsesAssignProtocol. *)
  (* POST If UsesAssignProtocol, LHS has been popped and stored in some field. *)
  VAR
    shapeVar: CG.Var := NIL;
    shapeSize, length, offset: INTEGER;
    NewTracedArrayProc: Procedure.T;
    firstArgTypeInfo: Type.Info;
    name: M3ID.T;
  BEGIN
    IF top.state >= StateTyp.Prepped THEN RETURN END;
    Represent (top);
    IF top.broken THEN
      top.state := MAX (top.state, StateTyp.Prepped);
      RETURN
    END;
    Classify (top);
    top.state := StateTyp.Prepping;

    (* Set up result location info. *)
    CASE top.resultKind OF
    | RKTyp.RKUnknown => <* ASSERT FALSE *>
    | RKTyp.RKGlobal
      => <* ASSERT top.globalOffset >= 0 *> (* Already allocated. *)

    | RKTyp.RKDirectElts => (* LHS elements address is atop the CG stack. *)
      CG.Boost_addr_alignment (top.topRepAlign);
      top.buildEltsAddrVal := CG.Pop (); (* LHS points to elements. *)

    | RKTyp.RKDirectDoped => (* LHS dope address is atop the CG stack. *)
      CG.Boost_addr_alignment (Target.Address.align);
      top.buildAddrVal := CG.Pop (); (* LHS points to dope. *)
      InitValDope (top, top.buildAddrVal, (*OUT*)top.buildEltsAddrVal);
      GenEvalFixingInfo (top, top.buildAddrVal, fixingExprDepth := 0);

    | RKTyp.RKTempElts, RKTyp.RKTempStatic =>
      (* Allocate a static-sized CG.Var temp to build elements into. *)
      top.buildTempVar := CG.Declare_temp
        (top.totalSize, top.topRepAlign, CG.Type.Struct, in_memory:= TRUE);
(* TODO: CG.Declare_whatever, for this and other declared temps. *)

      IF top.resultKind = RKTyp.RKTempStatic THEN
        InitVarDope (top, top.buildTempVar);
      END;

      IF UseTargetVar (top) THEN (* LHS address is on the CG stack. *)
        CG.Boost_addr_alignment (top.topRepAlign);
        top.finalVal := CG.Pop ();
      END;

    | RKTyp.RKTempDyn =>

      (* Gen code to evaluate shape-derived dynamic info: *)
      IF UseTargetVar (top) THEN (* LHS address is on the CG stack. *)
        CG.Boost_addr_alignment (Target.Address.align);
        top.finalVal := CG.Pop ();
        GenEvalFixingInfo (top, top.finalVal, fixingExprDepth := 0);
        (* Postpone evaluating top.firstArgExpr. *)
      ELSE (* LHS is not pushed yet.  Use first arg to fix dynamic info. *)
        EVAL Type.CheckInfo
               (Expr.RepTypeOf (top.firstArgExpr), firstArgTypeInfo);
        Expr.PrepLValue (top.firstArgExpr, traced := firstArgTypeInfo.isTraced);
        Expr.CompileAddress
          (top.firstArgExpr, traced := firstArgTypeInfo.isTraced);
        top.firstArgDopeVal := CG.Pop ();
        GenEvalFixingInfo (top, top.firstArgDopeVal, top.firstArgDepth);
      END;

      (* Allocate a temporary "shape" array.  This confusing.  It is a
         one-dimensional open array of integers, complete with contiguous
         dope, to be passed to RT library procedure NewTracedArray, and
         its elements are the shape of the n-dimensional array we are
         building. *)
      shapeSize := top.dopeSize + Target.Integer.size;
      shapeVar := CG.Declare_temp (shapeSize, Target.Address.align,
                                   CG.Type.Struct, in_memory := TRUE);

      (* Gen code to initialize the shape array. *)
      CG.Load_addr_of
        (shapeVar,
         M3RT.OA_size_1(* Not actually a size, rather 0th element. *),
         Target.Integer.align);
      CG.Store_addr (shapeVar, M3RT.OA_elt_ptr); (* Elements pointer. *)

      CG.Load_intt (top.repOpenDepth);
      CG.Store_int
        (Target.Integer.cg_type, shapeVar, M3RT.OA_size_0); (* Elt count. *)

      offset := M3RT.OA_size_1 (* 0th element. *);
      <* ASSERT top.shallowestDynDepth >= 0 *>

      (* Outer levels w/open representation, but a static value is imposed.
         There will be at least one, for the outermost constructor. *)
      FOR depth := 0 TO top.shallowestDynDepth - 1 DO
        length := top.levels^ [depth].staticLen;
        <* ASSERT length >= 0 *>
        CG.Load_intt (length);
        CG.Store (shapeVar, offset, Target.Integer.size, Target.Integer.align
                  , Target.Integer.cg_type);
        INC (offset, Target.Integer.size);
      END;

      (* Levels with dynamic, open length.  There will be at least one. *)
      FOR depth := top.shallowestDynDepth TO top.deepestDynDepth DO
        CG.Push (top.levels^ [depth].fixingLenVal);
        CG.Store (shapeVar, offset, Target.Integer.size, Target.Integer.align
                  , Target.Integer.cg_type);
        INC (offset, Target.Integer.size);
      END;

      (* Inner levels w/open representation, but a static value is imposed. *)
      FOR depth := top.deepestDynDepth + 1 TO top.repOpenDepth - 1 DO
        length := top.levels^ [depth].staticLen;
        <* ASSERT length >= 0 *>
        CG.Load_intt (length);
        CG.Store (shapeVar, offset, Target.Integer.size, Target.Integer.align
                  , Target.Integer.cg_type);
        INC (offset, Target.Integer.size);
      END;

      (* Gen code to heap-allocate space for the Constructor's temp. *)
(* TODO: Would it be possible & better to allocate this untraced? *)        
      (* We didn't know whether refType would be needed, at Check time. *)
      top.refType := RefType.New (top.repType, traced := TRUE, brand := NIL);
      top.refType := Type.Check (top.refType);
      Type.AddCell (top.refType);
      NewTracedArrayProc := RunTyme.LookUpProc (RunTyme.Hook.NewTracedArray);
      Procedure.StartCall (NewTracedArrayProc);
      IF Target.DefaultCall.args_left_to_right THEN
        Type.LoadInfo (top.refType, -1);
        CG.Pop_param (CG.Type.Addr);
        CG.Load_addr_of (shapeVar, 0, Target.Address.align);
        CG.Pop_param (CG.Type.Addr);
      ELSE
        CG.Load_addr_of (shapeVar, 0, Target.Address.align);
        CG.Pop_param (CG.Type.Addr);
        Type.LoadInfo (top.refType, -1);
        CG.Pop_param (CG.Type.Addr);
      END;
      top.buildAddrVal := Procedure.EmitValueCall (NewTracedArrayProc);
      (* ^Dope portion will have been initialized. *)
      CG.Push (top.buildAddrVal);
      CG.Boost_addr_alignment (Target.Address.align);
      CG.Open_elt_ptr (top.topEltsAlign);
      top.buildEltsAddrVal:= CG.Pop ();

      (* There must exist a variable of type top.refType, to get its typecell
         emitted.  Also, we gen code to store address of heap-allocated temp
         therein, so GC will leave it alone. *)
      name
        := M3ID.Add ("HeapTempPtr_line_" & Fmt.Int (top.origin MOD 100000));
      top.heapTempPtrVar
        := CG.Declare_local
             (name, Target.Address.size, Target.Address.align, CG.Type.Addr,
              Type.GlobalUID (top.refType), in_memory := TRUE, up_level := FALSE,
              f := CG.Maybe);
      CG.Push (top.buildAddrVal);
      CG.Boost_addr_alignment (Target.Address.align);
      CG.Store_addr (top.heapTempPtrVar, (*Offset:=*) 0);

    END (*CASE top.resultKind*);

    (* If UsesAssignProtocol, LHS addr is now stored in
       top.buildAddrVar, top.buildEltsAddrVar, or top.finalVal,
       depending on top.resultKind. *)

    (* Traverse the tree of array constructors. *)
    PrepRecurse (top, top, selfFlatOffset := 0, depth := 0);

    (* Free temporaries: *)
    CG.Free_temp (shapeVar);
    IF top.shallowestDynDepth >= 0 THEN
      FOR depth := top.shallowestDynDepth TO top.deepestDynDepth DO
        CG.Free (top.levels^ [depth].fixingLenVal);
        CG.Free (top.levels^ [depth].eltBytepackVal);
      END;
    END;
    CG.Free (top.dynByteOffsetVal);
(* CHECK: Will Free_temps get done sometime? *)
    top.state := StateTyp.Prepped;
  END InnerPrep;

PROCEDURE GenCopyOpenArgValueDyn
  (top, constr: T; argDopeAddrVal: CG.Val; eltAlign: Type.BitAlignT;
   argRepType: Type.T;  barrier: BOOLEAN) =
(* PRE: TOS is a CG.Val for address (w/in LHS) to copy to. *)
(* PRE: top.shallowestDynDepth >= 0 *)
(* 'argRepType' is the argument's (open array) type; 'barrier' asks for the
   read barrier on the references the copy loads. *)
  VAR staticFlatEltCt, eltBytes: INTEGER;  dst, src, nBytes, n: CG.Val;
  BEGIN
    (* Target address: *)
    CG.ForceStacked ();
    (* Source address: *)
    CG.Push (argDopeAddrVal);
    CG.Boost_addr_alignment (Target.Address.align);
    CG.Open_elt_ptr (eltAlign);
    CG.ForceStacked ();
    (* Size in bytes: *)
    <* ASSERT top.shallowestDynDepth >= 0 *>
    <* ASSERT constr.depth < top.shallowestDynDepth *>
    CG.Push (top.levels^[top.shallowestDynDepth].eltBytepackVal);
    staticFlatEltCt
      := top.levels^[constr.depth + 1(*Of Arg.*)].staticFlatEltCt;
    IF staticFlatEltCt # 1 THEN
      CG.Load_intt (staticFlatEltCt);
      CG.Multiply (Target.Integer.cg_type);
    END;
(* TODO: call NoteWrite, as needed. *)

    IF NOT barrier THEN
      CG.Copy_n (Target.Byte, overlap := FALSE);
      RETURN;
    END;
    eltBytes := OpenArrayType.EltPack (argRepType) DIV Target.Byte;
    nBytes := CG.Pop ();
    src := CG.Pop ();
    dst := CG.Pop ();
    CG.Push (dst);
    CG.ForceStacked ();
    CG.Push (src);
    CG.ForceStacked ();
    CG.Push (nBytes);
    CG.Copy_n (Target.Byte, overlap := FALSE);
    CG.Free (src);
    CG.Push (nBytes);
    CG.Load_intt (eltBytes);
    CG.Div (Target.Integer.cg_type, CG.Sign.Positive, CG.Sign.Positive);
    n := CG.Pop ();
    CG.Free (nBytes);
    CG.Push (dst);
    CG.Free (dst);
    RunTyme.EmitCheckLoadTracedBlock
      (OpenArrayType.NonopenEltType (argRepType), n, eltBytes);
    CG.Free (n);
  END GenCopyOpenArgValueDyn;

PROCEDURE GenPushLHSEltsAddr
  (top: T; bitOffset: INTEGER; eltAlign: Type.BitAlignT) =
(* PRE: top.depth = 0 *)
(* Push the address of the element at bitOffset within the elements
   portion of the temp or LHS location. *)
  BEGIN
    CASE top.resultKind OF
    | RKTyp.RKUnknown => <* ASSERT FALSE *>
    | RKTyp.RKGlobal => <* ASSERT FALSE *>
    | RKTyp.RKDirectElts, RKTyp.RKDirectDoped, RKTyp.RKTempDyn
    => CG.Push (top.buildEltsAddrVal);
      IF bitOffset # 0 THEN
        <* ASSERT bitOffset MOD eltAlign = 0 *>
        CG.Add_offset (bitOffset);
        CG.Boost_addr_alignment (eltAlign);
      END;
    | RKTyp.RKTempElts
    => CG.Load_addr_of (top.buildTempVar, bitOffset, eltAlign);
    | RKTyp.RKTempStatic
    => CG.Load_addr_of
         (top.buildTempVar, top.dopeSize + bitOffset, eltAlign);
    END (*CASE*);
  END GenPushLHSEltsAddr;

PROCEDURE PushDynBytesizeVal (top: T; depth: INTEGER) =
  VAR eltPack, staticFlatEltCt: INTEGER;
  BEGIN
    <* ASSERT top.shallowestDynDepth >= 0 *>
    IF depth > top.deepestDynDepth THEN
      eltPack := top.levels^[depth].levEltPack;
      <* ASSERT eltPack >= 0 *>
      <* ASSERT eltPack MOD Target.Byte = 0 *>
      CG.Load_intt (eltPack DIV Target.Byte);
    ELSIF depth < top.shallowestDynDepth THEN
      CG.Push (top.levels^[top.shallowestDynDepth].eltBytepackVal);
      staticFlatEltCt := top.levels^[depth].staticFlatEltCt;
      IF staticFlatEltCt # 1 THEN
        CG.Load_intt (staticFlatEltCt);
        CG.Multiply (Target.Integer.cg_type);
      END
    ELSE
      CG.Push (top.levels^[depth].eltBytepackVal);
    END;
  END PushDynBytesizeVal;

PROCEDURE PrepRecurse
  (top, constr: T; selfFlatOffset: INTEGER; depth: INTEGER) =
(* Called only on an array constructor. *)
(* selfFlatOffset is the flattened offset from the beginning of top to the
   beginning of constr. *) 
  VAR argRepType: Type.T;
  VAR dotSsVal, argAddrVal: CG.Val := NIL;
  VAR topLab: CG.Label;
  VAR argCt: INTEGER;
  VAR argFlatOffset: INTEGER
      (* ^Meaningful only when there are no dynamic levels. *);
  VAR constrEltPack: INTEGER;
  VAR depthWInArg, depthWInTopConstr, argOpenDepth: INTEGER;
  VAR lArgExpr: Expr.T;
  VAR argConstr: T;
  VAR eltAlign: Type.BitAlignT;
  VAR argRepTypeInfo: Type.Info;
  BEGIN (* PrepRecurse *)
    IF constr.broken THEN RETURN END;
    argCt := ArgCt (constr);
    <* ASSERT constr.state >= StateTyp.Represented *>
    <* ASSERT depth < LAST (top.levels^) *>
    <* ASSERT top.levels^ [depth].staticLen >= 0 *>
    constrEltPack := top.levels^ [depth].levEltPack;
    WITH argLevelInfo = top.levels^ [depth + 1] DO
      (* Shape-check and assign the explicitly-coded arguments.*)
      FOR i := 0 TO MIN (argCt, constr.eltCt) - 1 DO
        WITH wArgExpr = constr.args^[i] DO
          argFlatOffset := selfFlatOffset + i * constrEltPack;
          IF wArgExpr # NIL THEN
            argConstr := ArrayConstrExpr (wArgExpr);
            IF top.resultKind = RKTyp.RKGlobal
               AND argConstr # NIL
               AND argConstr.isNamedConst
            THEN

            (* It's a named, constant array constructor. *)

              (* Retraverse it as if it were inline. *)
              <* ASSERT argConstr.top = argConstr *>
              <* ASSERT Evaluate (argConstr) # NIL *>
              PrepLiteral
                (argConstr, argLevelInfo.repType, inConstArea := TRUE);
              PrepRecurse (top, argConstr, argFlatOffset, depth + 1);
            ELSIF argConstr # NIL AND NOT argConstr.isNamedConst THEN

            (* It's an inline array constructor. *)

              PrepRecurse (top, argConstr, argFlatOffset, depth + 1);
            ELSE

            (* Not a constructor.  Handle wArgExpr here. *)

              argRepType := Expr.RepTypeOf (wArgExpr);
              eltAlign
                := CG.GCD (top.topEltsAlign, argFlatOffset MOD Target.Word.size);
              depthWInArg := 0;
              IF top.resultKind = RKTyp.RKGlobal THEN

              (* It's a literal, => no dynamic levels. *)

                <* ASSERT top.shallowestDynDepth < 0 *>
                Expr.PrepLiteral
                  (wArgExpr, argLevelInfo.repType, top.inConstArea);
                Expr.GenLiteral
                  (wArgExpr, top.globalEltsOffset + argFlatOffset,
                   argLevelInfo.repType, top.inConstArea);

              ELSIF argLevelInfo.staticLen = Expr.lengthNonArray THEN

              (* This arg is not an array. *)

                <* ASSERT top.shallowestDynDepth < 0 *>
                <* ASSERT argLevelInfo.staticFlatEltCt = 1 *>
                <* ASSERT top.firstArgDopeVal = NIL *>
(* TODO: Make do_direct work transitively through here. *)
                AssignStmt.PrepForEmit
                  (argLevelInfo.repType, wArgExpr,
                   initializing := top.resultKind IN RKTypSetInitializing);
(* CHECK: Do we need to do any Check[Load|Store]Traced? *)
                GenPushLHSEltsAddr (top, argFlatOffset, eltAlign);
                AssignStmt.DoEmit
                  (argLevelInfo.repType, wArgExpr, eltAlign, initializing := TRUE);
(* CHECK: Does DoEmit take traced into account, as for the case below*)
(* TODO: We are skipping AssignStmt.Compile here, which my fail to do
           an Expr.NoteWrite. *)
              ELSIF top.shallowestDynDepth < 0 THEN

              (* Arg is a non-constructor array, possibly open, but made
                 static by context from constructor.
                 Top and all descendent constructors are fully static. *)

                <* ASSERT top.firstArgDopeVal = NIL *>
(* TODO: Make do_direct work transitively through here. *)
                Expr.Prep (wArgExpr);
                EVAL Type.CheckInfo (argRepType, (*OUT*) argRepTypeInfo);
                Expr.Compile (wArgExpr);
                (* It's an array, so Prep/Compile will push an address
                   regardless of whether it's a designator. *)
                argAddrVal := CG.Pop ();
                argOpenDepth := OpenArrayType.OpenDepth (argRepType);
                IF argOpenDepth > 0
                THEN (* argAddrVal is address of arg's dope. *)
                  (* Go thru open dimensions of wArgExpr, generating needed RT
                     checks of any open & dynamic dimension against
                     this level's static length. *)
                  depthWInArg := 0;
                  LOOP
                    IF depthWInArg >= argOpenDepth THEN EXIT END;
                    depthWInTopConstr
                      := depth + 1 (*For arg*) + depthWInArg;
                    WITH openLevelInfo = top.levels^ [depthWInTopConstr] DO
                      (* Gen RT check, arg's dynamic vs. top's static length. *)
                      CG.Push (argAddrVal);
                      CG.Boost_addr_alignment (Target.Integer.align);
                      CG.Open_size (depthWInArg);
                      <* ASSERT openLevelInfo.staticLen >= 0 *>
                      CG.Load_intt (openLevelInfo.staticLen);
                      CG.Check_eq
                        (Target.Integer.cg_type, CG.RuntimeError.IncompatibleArrayShape);
                    END (*WITH openLevelInfo*);
                    INC (depthWInArg); 
                  END (*LOOP*);
                END (*IF open element.*); 
                (* Copy in the arg value. *)
                GenPushLHSEltsAddr (top, argFlatOffset, eltAlign);
                CG.Push (argAddrVal);
                IF argOpenDepth > 0 THEN
                  (* argAddrVal is the address of arg's dope: its elements. *)
                  CG.Boost_addr_alignment (Target.Address.align);
                  CG.Open_elt_ptr (eltAlign);
                END;
                <* ASSERT argLevelInfo.staticLen >= 0 *>
                CG.Copy (constrEltPack, overlap := FALSE);
                IF Expr.CopyNeedsBarrier (wArgExpr) THEN
                  GenPushLHSEltsAddr (top, argFlatOffset, eltAlign);
                  IF argOpenDepth = 0 THEN
                    RunTyme.EmitCheckLoadTracedBlock (argRepType);
                  ELSE
                    VAR pack := OpenArrayType.EltPack (argRepType);
                        n: CG.Val;
                    BEGIN
                      CG.Load_intt (constrEltPack DIV pack);
                      n := CG.Pop ();
                      RunTyme.EmitCheckLoadTracedBlock
                        (OpenArrayType.NonopenEltType (argRepType), n,
                         pack DIV Target.Byte);
                      CG.Free (n);
                    END;
                  END;
                END;
              ELSE

              (* The dynamic case.  top.shallowestDynDepth >= 0.
                 Arg is a non-constructor array.  Also, all cousin args
                 in the entire topmost constructor are open at this level
                 and, at some depth, nonstatic, thus repType of argLevel
                 and shallower levels is open array, and so is repType of
                 wArgExpr. *)

                <* ASSERT depth < top.shallowestDynDepth *>
                <* ASSERT OpenArrayType.Is (argLevelInfo.repType) *>
                <* ASSERT OpenArrayType.Is (Expr.RepTypeOf (wArgExpr)) *>
                <* ASSERT NOT constr.dots *>
                <* ASSERT top.resultKind # RKTyp.RKGlobal *>
                IF wArgExpr = top.firstArgExpr AND top.firstArgDopeVal # NIL
                THEN (* We previously compiled this arg's (dope) address. *)
                  CG.Push (top.firstArgDopeVal);
                  argAddrVal := CG.Pop ()
                ELSE (* Do so now. *)
                  EVAL Type.CheckInfo (argRepType, (*OUT*) argRepTypeInfo);
                  Expr.Prep (wArgExpr);
                  Expr.Compile (wArgExpr);
                  argAddrVal := CG.Pop ();
                  (* This is a bit daring, but no need to RT store in
                     top.firstArgDopeVal, because we won't come through here
                     again with wArgExpr = top.firstArgExpr. *)
                END;
                (* argAddrVal is address of arg's dope. *)

                eltAlign := CG.GCD
                  (top.topEltsAlign,
                   OpenArrayType.EltPack
                     (top.levels^[top.deepestDynDepth].repType))
                   MOD Target.Word.size;

                (* Go thru array dimensions of wArgExpr, generating needed
                   RT checks. *)
                <* ASSERT top.fixingInfoComputed *>
                depthWInArg := 0; (* Array depth within the argument. *)
                argOpenDepth := OpenArrayType.OpenDepth (argRepType);
                LOOP (* Through open levels of arg. *)
                  IF depthWInArg >= argOpenDepth THEN EXIT END;
                  depthWInTopConstr
                    := depth + 1 (*For arg*) + depthWInArg;
                  WITH openLevelInfo = top.levels^ [depthWInTopConstr] DO
                    <* ASSERT openLevelInfo.staticLen # Expr.lengthNonArray *>
                    IF openLevelInfo.staticLen >= 0
                    THEN (* Arg is open but statically constrained at this level. *)
                      (* Check that RT Arg length = static constraint. *)
                      CG.Push (argAddrVal);
                      CG.Boost_addr_alignment (Target.Integer.align);
                      CG.Open_size (depthWInArg);
                      CG.Load_intt (openLevelInfo.staticLen);
                      CG.Check_eq
                        (Target.Integer.cg_type,
                         CG.RuntimeError.IncompatibleArrayShape);
                    ELSE
                      top.useTargetVarLocked := TRUE;
                      IF UseTargetVar (top)
                         OR top.resultKind = RKTyp.RKDirectDoped
                         OR wArgExpr # top.firstArgExpr
                      THEN (* Arg is open and dynamically constrained at this level. *)
                        (* Gen RT check against openLevelInfo.fixingLenVal. *)
                        CG.Push (argAddrVal);
                        CG.Boost_addr_alignment (Target.Integer.align);
                        CG.Open_size (depthWInArg);
                        <* ASSERT openLevelInfo.fixingLenVal # NIL *>
                        CG.Push (openLevelInfo.fixingLenVal);
                        CG.Check_eq
                          (Target.Integer.cg_type,
                           CG.RuntimeError.IncompatibleArrayShape);
                      END;
                    END;
                  END (*WITH openLevelInfo*);
                  INC (depthWInArg); 
                END (*LOOP thru' open levels of arg. *);

                (* Copy arg into LHS and increment LHS dynamic offset. *)
                GenPushLHSEltsAddr  (top, bitOffset := 0, eltAlign := eltAlign);
                IF top.dynByteOffsetVal = NIL
                THEN (* First time. Dynamic offset is zero. *)
                  GenCopyOpenArgValueDyn (top, constr, argAddrVal, eltAlign,
                                          argRepType,
                                          Expr.CopyNeedsBarrier (wArgExpr));
                  PushDynBytesizeVal (top, depth + 1);
                  top.dynByteOffsetVal := CG.Pop ();
                ELSE
                  CG.ForceStacked ();
                  CG.Push (top.dynByteOffsetVal);
                  CG.Index_bytes (Target.Byte);
                  GenCopyOpenArgValueDyn (top, constr, argAddrVal, eltAlign,
                                          argRepType,
                                          Expr.CopyNeedsBarrier (wArgExpr));
                  IF wArgExpr # top.lastArgExpr THEN
                    CG.Push (top.dynByteOffsetVal);
                    PushDynBytesizeVal (top, depth + 1);
                    CG.Add (Target.Integer.cg_type);
                    top.dynByteOffsetVal := CG.Pop ();
                  END;
                END;

              END (*IF [non]static.*);
            END (*IF argConstr # NIL*);
          END (*IF wArgExpr # NIL..ELSE*)
        END (*WITH wArgExpr*);
      END (*FOR args*);

      IF constr.dots AND 0 < argCt AND argCt < constr.eltCt THEN 
	lArgExpr := constr.args^[argCt - 1];
	IF lArgExpr # NIL THEN

	  (* Fill in dots portion. *)
	  <* ASSERT
	       top.shallowestDynDepth < 0 OR depth + 1 = top.shallowestDynDepth *>
	  <* ASSERT NOT OpenArrayType.Is (constr.semType ) *>
	  <* ASSERT argFlatOffset >= 0 *>
          argConstr := ArrayConstrExpr (lArgExpr);
	  CASE top.resultKind OF

	  | RKTyp.RKGlobal =>
	    IF argConstr # NIL THEN
	      FOR argNo := argCt TO constr.eltCt - 1 DO
		INC (argFlatOffset, constrEltPack);
		PrepRecurse (top, argConstr, argFlatOffset, depth + 1);
	      END (*FOR*)
	    ELSE (* Not an array constructor. *)
	      Expr.PrepLiteral
		(lArgExpr, argLevelInfo.repType, top.inConstArea);
	      FOR argNo := argCt TO constr.eltCt - 1 DO
		INC (argFlatOffset, constrEltPack);
		Expr.GenLiteral
		  (lArgExpr, top.globalEltsOffset + argFlatOffset,
		   argLevelInfo.repType,
		   top.inConstArea);
	      END (*FOR*)
	    END (*IF*)
	  ELSE (* Generate a RT loop to fill in the '..' section *)
  (* TODO: Is it worth it to unroll this loop for low iteration counts, or
	     just let the back end do it? *)
	    CG.Load_intt (argCt);
	    dotSsVal := CG.Pop_temp ();
	    topLab := CG.Next_label ();
	    CG.Set_label (topLab);

	    (* Gen code for ARRAY[dotSsVal] := ARRAY[argCt-1] *)
	    WITH constrLevelInfo = top.levels^[depth] DO
	      GenPushLHSEltsAddr
	        (top, selfFlatOffset,
	         CG.GCD (top.topEltsAlign, selfFlatOffset MOD Target.Word.size));
	      (* ^The elements of this constructor, which lie selfFlatOffset
	         into those of top when it is nested. *)
	      CG.Push (dotSsVal);
	      ArrayType.GenIndex (constrLevelInfo.repType); (* Addr to store to. *)
	      GenPushLHSEltsAddr (top, argFlatOffset, eltAlign);
	      (* ^Addr to fetch from -- where last explicit arg was assigned into
		 constructor. *)
	      IF ArrayType.EltsAreBitAddressed (constrLevelInfo.repType) THEN
		CG.Load_indirect
		  (Target.Integer.cg_type, 0, constrEltPack, eltAlign);
  (* CHECK: That this won't straddle word boundary. *)
		CG.Store_indirect (Target.Integer.cg_type, 0, constrEltPack);
	      ELSE
		CG.Copy (constrEltPack, overlap := FALSE);
	      END;
	    END (* WITH constrLevelInfo*);

	    (* Gen RT code for dotSsVal := dotSsVal + 1 *)
	    CG.Push (dotSsVal);
	    CG.Load_intt (1);
	    CG.Add (Target.Integer.cg_type);
	    CG.Store_temp (dotSsVal);

	    (* Gen RT code for IF (dotSsVal < NUMBER(ARRAY) GOTO topLab *)
	    CG.Push (dotSsVal);
	    CG.Load_intt (constr.eltCt);
	    CG.If_compare (Target.Integer.cg_type, CG.Cmp.LT, topLab, CG.Likely);

	    CG.Free (dotSsVal);
	  END (*CASE*);
	END (*IF lArgExpr # NIL*)
      END (*IF dots, etc.*);
    END (*WITH argLevelInfo*);
    CG.Free (argAddrVal);
  END PrepRecurse;

(* -------------------------- Compile --------------------- *)

PROCEDURE InitLiteralDope
  (top: T; inConstArea: BOOLEAN) =
(* PRE: top.repOpenDepth > 0 *)
(* Initialize dope fields of literal. *)
  VAR shapeOffset, eltCt: INTEGER; 
  BEGIN
    <* ASSERT top.depth = 0 *>
    <* ASSERT top.resultKind = RKTyp.RKGlobal *>
    <* ASSERT top.repOpenDepth > 0 *>
    <* ASSERT top.containingUnit = Module.Current () *>
    CG.Init_var
      (top.globalOffset + M3RT.OA_elt_ptr,
       Module.GlobalData (inConstArea), top.globalEltsOffset, inConstArea);

    shapeOffset := top.globalOffset + M3RT.OA_size_0;
    FOR i := 0 TO top.repOpenDepth - 1 DO
      eltCt := top.levels^ [i].staticLen;
      CG.Init_intt (shapeOffset, Target.Integer.size, eltCt, inConstArea);
      INC (shapeOffset, Target.Integer.pack);
    END
  END InitLiteralDope;

(* Externally dispatched-to: *)
PROCEDURE CompileLV
  (top: T; <*UNUSED*>traced: BOOLEAN; StaticOnly: BOOLEAN) =
  BEGIN
    Compile (top, StaticOnly);
  END CompileLV;

(* Externally dispatched-to: *)
PROCEDURE Compile (top: T; StaticOnly: BOOLEAN) =
(* PRE: top.depth = 0 *)
(* PRE: LHS addr is on CG stack IFF UsesAssignProtocol. *)
  BEGIN
    <* ASSERT top.depth = 0 *>
    Represent (top);
    IF top.broken THEN
      CG.Load_nil ();
      top.state := StateTyp.Compiled;
      RETURN
    END;
    Classify (top);
    
    (* Allocate static space if needed. *)
    IF top.resultKind = RKTyp.RKGlobal AND top.globalOffset < 0 THEN
      top.containingUnit := Module.Current ();
      top.globalOffset 
        := Module.Allocate
             (top.totalSize, top.topRepAlign, top.inConstArea,
              tag := "ArrayExpr");
      IF top.repOpenDepth = 0 THEN (* No dope, elements only. *)
        top.globalEltsOffset := top.globalOffset;
      ELSE (* Dope and elements. *)
        top.globalEltsOffset := top.globalOffset + top.dopeSize;
        InitLiteralDope (top, top.inConstArea);
      END;
    END;
    InnerPrep (top);
    InnerCompile (top, StaticOnly);
    EVAL CheckUseFailure (top);
  END Compile;

(* Externally dispatched-to: *)
PROCEDURE GenLiteral
  (top: T; globalOffset: INTEGER; type: Type.T;
   inConstArea: BOOLEAN) =
(* PRE: top.depth = 0 *)
  VAR allocSize : INTEGER;
  BEGIN
    <* ASSERT top.depth = 0 *>
    <* ASSERT top.checked *>
    <* ASSERT Evaluate (top) # NIL *>
    <* ASSERT top.is_const *> 
    (* NOTE: top.shallowestDynDepth could be >= 0, but since top.is_const,
             this can happen only if the dynamic level(s) have no elements,
             due to empty constructor(s) somewhere, i.e. '<type>{}'.
             So we don't care here. *)
    <* ASSERT top.inConstArea = inConstArea *>

    Represent (top);
    IF top.broken THEN
      top.state := StateTyp.Compiled;
      RETURN;
    END;
    Classify (top);
    <* ASSERT top.resultKind = RKTyp.RKGlobal *>
    CompileGeneratedTypes (top);
    IF TRUE OR top.globalOffset < 0 (* Not yet computed. *)
    THEN
      top.containingUnit := Module.Current ();
      top.globalOffset := globalOffset;
      IF top.repOpenDepth <= 0
         OR (type # NIL AND NOT OpenArrayType.Is (Type.StripPacked (type)))
      THEN (* No dope.  globalOffset leads to space in a static area that our
              caller has allocated for the array elements.
              This is so too when top is represented as an open array but
              the literal is wanted as the fixed array 'type': the value of
              a named constant, ARRAY OF T {...}, initializing a variable of
              a fixed array type.  The constant is represented once, with
              dope, for its own declaration; here only its elements go into
              the variable.  (A dope went there, over the variable's first
              elements.) *)
        top.globalEltsOffset := globalOffset;
      ELSE (* globalOffset leads to space in a static area that our
              caller has allocated for the dope only.
              Allocate space for the elements now. *)
        <* ASSERT top.staticEltsSize >= 0 *>
        IF top.staticEltsSize = 0 THEN
           (* Just for safety, for a constant (thus static) empty array, let's
              allocate storage for one innermost dimension's element, thus an
              address that is unique from any other constant. *)
          allocSize
            := ArrayType.EltPack (top.levels^[LAST(top.levels^) - 1].repType);
        ELSE
          allocSize := top.staticEltsSize
        END;
        top.globalEltsOffset
          := Module.Allocate
               (allocSize, top.topEltsAlign, inConstArea,
                tag := "StaticOpenArrayElements");
        InitLiteralDope (top, inConstArea);
      END;

      top.state := StateTyp.Prepping;
      PrepRecurse (top, top, selfFlatOffset := 0, depth := 0);
      top.state := StateTyp.Prepped;
    END;
  END GenLiteral;

PROCEDURE CompileGeneratedTypes (top: T) =
(* PRE: top.depth = 0 *)
(* POST: result address on TOS, even if called > once. *)
  BEGIN
    IF top.levels # NIL THEN
      FOR i := 0 TO LAST (top.levels ^) DO
        WITH levelInfo = top.levels ^ [i] DO
          Type.Compile (levelInfo.repType);
          Type.Compile (levelInfo.repIndexType);
        END
      END
    END;
    top.semType := Type.Check (top.semType);
    Type.Compile (top.semType);
    top.repType := Type.Check (top.repType);
    Type.Compile (top.repType);
    Type.Compile (top.refType);
   END CompileGeneratedTypes;

PROCEDURE InnerCompile (top: T; StaticOnly: BOOLEAN) =
(* PRE: top.depth = 0 *)
  BEGIN
    IF top.broken THEN
      IF NOT StaticOnly THEN
        CG.Load_nil ();
      END;
      top.state := StateTyp.Compiled;
      RETURN
    END;
    CompileGeneratedTypes (top);
    
    CASE top.resultKind OF
    | RKTyp.RKUnknown => <* ASSERT FALSE *>

    | RKTyp.RKGlobal
    => IF NOT StaticOnly THEN
          Module.LoadGlobalAddr
            (top.containingUnit, offset := top.globalOffset,
             is_const := top.inConstArea)
       END;

    | RKTyp.RKDirectElts
    => <* ASSERT NOT StaticOnly *>
      CG.Push (top.buildEltsAddrVal);
      CG.Free (top.buildEltsAddrVal);

    | RKTyp.RKDirectDoped
    => <* ASSERT NOT StaticOnly *>
      CG.Push (top.buildAddrVal);
      CG.Free (top.buildAddrVal);

    | RKTyp.RKTempElts, RKTyp.RKTempStatic
    => (* We built into a static-sized temp Var. *) 
      <* ASSERT NOT StaticOnly *>
      <* ASSERT top.buildTempVar # NIL *>
      <* ASSERT (top.finalVal = NIL) = (NOT UsesAssignProtocol (top)) *>
      IF top.finalVal = NIL THEN
        CG.Load_addr_of_temp (top.buildTempVar, 0, top.topRepAlign)
      ELSE
        IF top.state < StateTyp.Compiled THEN (* Don't copy twice. *)
          CG.Push (top.finalVal);
          CG.Load_addr_of_temp (top.buildTempVar, 0, top.topRepAlign);
          CG.Copy (top.totalSize, overlap := FALSE);
        END;
        CG.Push (top.finalVal);
        CG.Free (top.finalVal);
      END;

    | RKTyp.RKTempDyn
    => (* We built into a heap-allocated, dynamic-sized, contiguous
          dope-and-elements temp. *)
      <* ASSERT NOT StaticOnly *>
      <* ASSERT (top.finalVal = NIL) = (NOT UsesAssignProtocol (top)) *>
      IF top.finalVal = NIL THEN
        CG.Push (top.buildAddrVal) (* Return the temp. *)
(* CHECK: Leave top.heapTempPtrVar alone.  If used in a WITH-binding, WithStmt
          will copy only the dope into a variable.  This will maintain only
          a pointer to the elements portion of the temporary.  Is a pointer
          to the interior of a heap object enough to protect it from GC? *)
      ELSE (* Copy the temp into the provided LHS area. *)
        IF top.state < StateTyp.Compiled THEN (* Don't copy twice. *)
(* CHECK^ Actually, do we want to copy multiple times? *)        
          CG.Push (top.finalVal);
          CG.Push (top.buildAddrVal);
          CG.Load_intt (top.levels^[0].staticFlatEltCt);
(* TODO ^Eliminate multiply by one. *)
          <* ASSERT top.shallowestDynDepth >= 0 *>
          CG.Push (top.levels^[top.shallowestDynDepth].eltBytepackVal);
          CG.Multiply (Target.Integer.cg_type);
          CG.Load_intt (top.dopeSize);
          CG.Add (Target.Integer.cg_type);
          CG.Copy_n (s := 1(*Unit size*), overlap := FALSE);
        END;
        CG.Push (top.finalVal);
        CG.Free (top.finalVal);

        (* Now we can NIL out the heap object pointer, to be collected. *)
        IF top.heapTempPtrVar # NIL THEN
          CG.Load_nil ();
          CG.Store_addr (top.heapTempPtrVar, (*Offset:=*) 0);
        END;
      END;
    END (*CASE*);
    
    top.state := StateTyp.Compiled;
  END InnerCompile;

(*EXPORTED:*)
PROCEDURE CheckStaticRTErrEval
  (expr: Expr.T; VAR(*OUT*) Code: CG.RuntimeError; VAR(*OUT*) Msg: TEXT) =
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when evaluated. *)
(* Return the first-discovered error found and stored during Check. *)
  VAR constrExpr: T;
  BEGIN
    IF Code # CG.RuntimeError.Unknown THEN RETURN END;
    constrExpr := ArrayConstrExpr (expr);
    TYPECASE constrExpr OF
    | NULL =>
    | T(top) =>
      <* ASSERT top.state >= StateTyp.Checked *>
      IF top.RTErrorCode # CG.RuntimeError.Unknown THEN
        Code := top.RTErrorCode;
        Msg := top.RTErrorMsg;
      END;
    END;
  END CheckStaticRTErrEval;

(*EXPORTED:*)
PROCEDURE CheckStaticRTErrAssign
  (lhsType: Type.T; expr: Expr.T;
   VAR(*OUT*) Code: CG.RuntimeError; VAR(*OUT*) Msg: TEXT) =
(* PRE: expr has been Checked. *)
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when assigned to a variable
   of lhsType. *)
(* Although runtime shape checks in general require the LHS variable, we
   are interested here only in statically detectable mismatches, and static
   components of the LHS shape come entirely from its type. *)
  VAR constrExpr: T;
  VAR indexType, eltType, lhsInnerType: Type.T;
  VAR arrayDepth, lhsNumber: INTEGER;
  VAR locMsg: TEXT;
  VAR b: BOOLEAN;
  BEGIN
    constrExpr := ArrayConstrExpr (expr);
    TYPECASE constrExpr OF
    | NULL =>
    | T(top) =>
      <* ASSERT top.state >= StateTyp.Checked *>
      lhsInnerType := lhsType;
      arrayDepth := LAST (top.levels^);
      FOR depth := 0 TO arrayDepth-1 DO
        WITH levelInfo = top.levels^[depth] DO
          b := ArrayType.Split (lhsInnerType, indexType, eltType);
          <* ASSERT b *>
          IF indexType # NIL AND levelInfo.staticLen >= 0 THEN
            lhsNumber := LengthOfOrdType (indexType);
            IF levelInfo.staticLen # lhsNumber
            THEN (* Found a static runtime shape mismatch. *)
              locMsg := "Shape mismatch";
              IF arrayDepth > 1 THEN
                locMsg := locMsg & ", dimension " & Fmt . Int (depth);
              END;
              locMsg
                := locMsg & ", is " & Fmt.Int (levelInfo.staticLen)
                   & ", must be " & Fmt.Int (lhsNumber) & "(2.3.1.)";
              Error.Warn
                (2, "Will raise runtime error if executed: " & locMsg);
              IF Code = CG.RuntimeError.Unknown THEN (* It's the first. *)
                Code := CG.RuntimeError.IncompatibleArrayShape;
                Msg := locMsg;
              END
            END
          END
        END;
        lhsInnerType := eltType;
      END;
    END;
  END CheckStaticRTErrAssign;

(* Externally dispatched-to: *)
PROCEDURE CheckUseFailure (top: T): BOOLEAN =
  BEGIN
    <* ASSERT top.state >= StateTyp.Checked *>
    IF AssignStmt.DoGenRTAbort (top.RTErrorCode) AND Evaluate (top) # NIL THEN
      CG.Comment
        (top.globalOffset, top.inConstArea,
         "Use of array constructor with statically detected runtime error: ",
         top.RTErrorMsg);
      CG.Abort (top.RTErrorCode);
      RETURN FALSE;
    ELSE RETURN TRUE;
    END;
  END CheckUseFailure;

PROCEDURE CheckUseFailureMSIR (top: T): BOOLEAN =
(* MSIR analogue of CheckUseFailure: a use of an array constructor with a
   statically detected runtime error (DoGenRTAbort, e.g. an out-of-range
   element) faults unconditionally.  Called where the constructor is used
   (named-const uses materialized by ConstArrayMSIR, p270) and from
   LValueMSIR_MSIR; fires per use, not de-duped. *)
  BEGIN
    IF top.state >= StateTyp.Checked
       AND AssignStmt.DoGenRTAbort (top.RTErrorCode) THEN
      MSIRBuilder.EmitFault (ORD (top.RTErrorCode));
      RETURN FALSE;
    END;
    RETURN TRUE;
  END CheckUseFailureMSIR;

PROCEDURE DynOpenConstructorMSIR (p: T;  innerT: Type.T;
                                  e0: MSIR.Value): MSIR.Value =
(* An open-typed constructor whose elements are DYNAMIC open-array values —
   dereferenced heap arrays (V[0,0]^) or nested constructors of such (p269
   Dynamic.m3 T6{T5{V[0,0]^,...}, ..., O5Changed^, ...}).  Mirrors the CG
   path's dynamic case (fixingLenVal): the FIRST element's runtime shape
   fixes the constructor's element shape; every other element's logical
   dimensions are runtime-checked against it (IncompatibleArrayShape — this
   is what makes a wrong-shaped element like O5Changed^ fault), then each
   element's data is copied into a dynamically-sized flat temp.  Returns a
   pointer to a freshly built dope {data, nElts, dims...} — the same shape
   every downstream open-array consumer already handles.
   Static levels BELOW an element's dope rank (a rank-3 value used where a
   rank-5 open type is expected) come from the element's MSIR fixed levels;
   the deepest level of a sub-byte-packed element is a byte array, so its
   logical count is len*8 DIV packBits, NOT FixedArrayLen (the byte-count
   trap). *)
  VAR
    elemDepth := OpenArrayType.OpenDepth (innerT);
    nOuter    := p.eltCt;
    intT      := MSIR.TI (Target.Integer.size);
    shapeB       := M3RT.OA_sizes DIV Target.Byte;
    ipB       := Target.Integer.size DIV Target.Byte;
    dims      : REF ARRAY OF MSIR.Value;
    elemBytes : MSIR.Value := NIL;
    flat      : MSIR.Value := NIL;
    packBits  : INTEGER;
    eltMsirT  : MSIR.T;
    deepest, idxT, sub : Type.T;
    blk       : MSIR.Block;
  BEGIN
    IF elemDepth <= 0 OR nOuter <= 0 THEN
      MSIRBuilder.Abandon ("open constructor: element not open");
      RETURN NIL;
    END;
    dims := NEW (REF ARRAY OF MSIR.Value, elemDepth);
    (* Descend to the deepest open level; its EltPack is the nonopen block's
       packed bit size. *)
    deepest := innerT;
    FOR k := 1 TO elemDepth - 1 DO
      IF NOT ArrayType.Split (Type.Base (deepest), idxT, sub) THEN EXIT END;
      deepest := sub;
    END;
    packBits := OpenArrayType.EltPack (Type.Base (deepest));
    IF packBits < 0 THEN  (* 0: elements of no size, and no bytes to copy *)
      MSIRBuilder.Abandon ("open constructor: unknown element pack");
      RETURN NIL;
    END;
    eltMsirT := MSIRType.Translate
                  (OpenArrayType.NonopenEltType (Type.Base (innerT)));
    IF eltMsirT = NIL THEN eltMsirT := MSIR.TI (Target.Byte) END;

    FOR i := 0 TO nOuter - 1 DO
      VAR lvI, dopeI, dataI : MSIR.Value;
          lvK  : MSIR.TypeKind;
          eltK : MSIR.T;
          mRank: INTEGER := 0;
          wt   : MSIR.T := NIL;
      BEGIN
        IF i = 0 AND e0 # NIL
          THEN lvI := e0;
          ELSE lvI := Expr.LValueMSIR (p.args^[MIN (i, LAST (p.args^))]);
        END;
        IF lvI = NIL THEN
          MSIRBuilder.Abandon ("open constructor: dynamic element has no lvalue");
          RETURN NIL;
        END;
        lvK := MSIR.Kind (MSIR.ValueType (lvI));
        IF lvK # MSIR.TypeKind.Ptr AND lvK # MSIR.TypeKind.GcRef THEN
          MSIRBuilder.Abandon ("open constructor: element lvalue not a pointer");
          RETURN NIL;
        END;
        eltK := MSIR.EltType (MSIR.ValueType (lvI));
        blk  := MSIRBuilder.CurrentBlock ();
        IF MSIR.Kind (eltK) = MSIR.TypeKind.OpenArray THEN
          dopeI := MSIR.BuildLoad (blk, "", eltK, lvI);
          dataI := MSIRBuilder.OpenArrayDataPtr (blk, dopeI);
          mRank := MSIR.OpenArrayRank (eltK);
          wt    := MSIR.OpenArrayElt (eltK);
        ELSE
          (* A concrete (fixed) element mixed in among dynamics. *)
          dopeI := NIL;
          dataI := MSIR.RetypeValue (lvI, MSIR.TPtr (MSIR.TVoid ()));
          mRank := 0;
          wt    := eltK;
        END;
        (* Logical dims of this element: runtime from the dope for the first
           mRank levels, static from the MSIR fixed levels below. *)
        FOR k := 0 TO elemDepth - 1 DO
          VAR szK : MSIR.Value;
          BEGIN
            IF k < mRank THEN
              blk := MSIRBuilder.CurrentBlock ();
              szK := MSIR.BuildOpenArraySize (blk, "", dopeI, k);
            ELSE
              IF wt = NIL OR MSIR.Kind (wt) # MSIR.TypeKind.FixedArray THEN
                MSIRBuilder.Abandon
                  ("open constructor: element shallower than the element type");
                RETURN NIL;
              END;
              VAR len := MSIR.FixedArrayLen (wt);
              BEGIN
                IF k = elemDepth - 1 AND 0 < packBits
                   AND packBits < Target.Byte THEN
                  (* Sub-byte-packed deepest level: the MSIR rep is a byte
                     array, FixedArrayLen is the BYTE count. *)
                  len := len * Target.Byte DIV packBits;
                END;
                szK := MSIR.ConstInt (intT, len);
                wt  := MSIR.FixedArrayElt (wt);
              END;
            END;
            IF i = 0 THEN
              dims[k] := szK;
            ELSE
              blk := MSIRBuilder.CurrentBlock ();
              MSIRBuilder.EmitShapeCheck
                (szK, dims[k], ORD (CG.RuntimeError.IncompatibleArrayShape));
            END;
          END;
        END;
        IF i = 0 THEN
          (* elemBytes := (prod dims) * packBits / 8;  flat := alloca. *)
          VAR tot := dims[0];
          BEGIN
            blk := MSIRBuilder.CurrentBlock ();
            FOR k := 1 TO elemDepth - 1 DO
              tot := MSIR.BuildIMul (blk, "", tot, dims[k]);
            END;
            IF packBits MOD Target.Byte = 0 THEN
              elemBytes := MSIR.BuildIMul (blk, "", tot,
                             MSIR.ConstInt (intT, packBits DIV Target.Byte));
            ELSE
              elemBytes := MSIR.BuildILShr (blk, "",
                             MSIR.BuildIMul (blk, "", tot,
                               MSIR.ConstInt (intT, packBits)),
                             MSIR.ConstInt (intT, 3));
            END;
            flat := MSIR.BuildAllocaDyn (blk, "",
                      MSIR.BuildIMul (blk, "", elemBytes,
                        MSIR.ConstInt (intT, nOuter)));
          END;
        END;
        blk := MSIRBuilder.CurrentBlock ();
        VAR dstI := MSIR.BuildPtrAddDyn (blk, "", flat,
                      MSIR.BuildIMul (blk, "", MSIR.ConstInt (intT, i),
                                      elemBytes));
            arg  := p.args^[MIN (i, LAST (p.args^))];
        BEGIN
          MSIRBuilder.EmitMemcpyDyn (dstI, dataI, elemBytes);
          (* The block read barrier on the element's copy where the front
             end decides (#1388): its leaf elements, elemBytes apart in all
             (packBits each). *)
          IF packBits MOD Target.Byte = 0 AND packBits > 0
             AND Expr.CopyNeedsBarrier (arg) THEN
            blk := MSIRBuilder.CurrentBlock ();
            MSIRBuilder.EmitLoadBlock (
              dstI, Type.Base (deepest),
              MSIR.BuildIDiv (blk, "", elemBytes,
                MSIR.ConstInt (intT, packBits DIV Target.Byte)),
              packBits DIV Target.Byte);
          END;
        END;
      END;
    END;

    (* Result dope: {data=flat, n0=nOuter, n1..=first element's dims}. *)
    VAR resT    := MSIR.TOpenArray (elemDepth + 1, eltMsirT);
        resDope : MSIR.Value;
    BEGIN
      blk     := MSIRBuilder.CurrentBlock ();
      resDope := MSIR.BuildAlloca (blk, "", resT);
      MSIR.BuildStore (blk, flat, MSIR.BuildPtrAdd (blk, "", resDope, 0));
      MSIR.BuildStore (blk, MSIR.ConstInt (intT, nOuter),
                       MSIR.BuildPtrAdd (blk, "", resDope, shapeB));
      FOR k := 0 TO elemDepth - 1 DO
        MSIR.BuildStore (blk, dims[k],
                         MSIR.BuildPtrAdd (blk, "", resDope,
                                           shapeB + (k + 1) * ipB));
      END;
      RETURN resDope;
    END;
  END DynOpenConstructorMSIR;

(* An argument of constructor p whose shape an earlier argument fixed, as
   PrepRecurse's "made static by context from constructor": the address of
   arg's elements, of MSIR type ceT.  src is arg's lvalue.  Where arg is an
   open array (a constant one is a fixed array to MSIR, and is src itself),
   src is its dope: check each open dimension against the constructor's
   static length at that level, then take the elements' address. *)
PROCEDURE StaticEltsOfMSIR (p: T;  arg: Expr.T;  src: MSIR.Value;
                            ceT: MSIR.T): MSIR.Value =
  VAR vt := MSIR.ValueType (src);
      argT: Type.T;
      intT := MSIR.TI (Target.Integer.size);
      top := p.top;  depth, want: INTEGER;  b: MSIR.Block;  n: MSIR.Value;
      lenT := ceT;
  BEGIN
    IF vt # NIL AND MSIR.Kind (vt) = MSIR.TypeKind.Ptr
       AND MSIR.EltType (vt) # NIL
       AND MSIR.Kind (MSIR.EltType (vt)) = MSIR.TypeKind.FixedArray THEN
      RETURN src;
    END;
    IF vt # NIL
       AND (MSIR.Kind (vt) = MSIR.TypeKind.Ptr
            OR MSIR.Kind (vt) = MSIR.TypeKind.GcRef)
       AND MSIR.EltType (vt) # NIL
       AND MSIR.Kind (MSIR.EltType (vt)) = MSIR.TypeKind.OpenArray THEN
      (* a dope by its MSIR type: an open designator, or a nested
         constructor built dynamically (DynOpenConstructorMSIR) *)
      depth := MSIR.OpenArrayRank (MSIR.EltType (vt));
    ELSIF ArrayConstrExpr (arg) # NIL THEN
      (* a constructor that built concrete storage of the shape it has *)
      RETURN src;
    ELSE
      argT := Expr.RepTypeOf (arg);
      IF argT = NIL THEN argT := Expr.TypeOf (arg) END;
      depth := OpenArrayType.OpenDepth (argT);
    END;
    IF depth <= 0 THEN RETURN src END;
    IF top = NIL THEN top := p END;
    FOR k := 0 TO depth - 1 DO
      (* The constructor's static length here, as PrepRecurse reads it; the
         element type's own if the levels are not there. *)
      want := -1;
      IF top.levels # NIL AND p.depth + 1 + k <= LAST (top.levels^) THEN
        want := top.levels^ [p.depth + 1 + k].staticLen;
      END;
      IF want < 0 AND lenT # NIL
         AND MSIR.Kind (lenT) = MSIR.TypeKind.FixedArray THEN
        want := MSIR.FixedArrayLen (lenT);
      END;
      IF want < 0 THEN
        MSIRBuilder.Abandon ("open constructor: open element of unknown length");
        RETURN NIL;
      END;
      b := MSIRBuilder.CurrentBlock ();
      n := MSIR.BuildLoad (b, "", intT,
             MSIRBuilder.BuildPtrByteOff (b, "", src,
               (M3RT.OA_sizes + k * Target.Integer.pack) DIV Target.Byte));
      MSIRBuilder.EmitShapeCheck (n, MSIR.ConstInt (intT, want),
                                  ORD (CG.RuntimeError.IncompatibleArrayShape));
      IF lenT # NIL AND MSIR.Kind (lenT) = MSIR.TypeKind.FixedArray THEN
        lenT := MSIR.EltType (lenT);
      END;
    END;
    b := MSIRBuilder.CurrentBlock ();
    RETURN MSIR.BuildLoad (b, "", MSIR.TPtr (ceT),
             MSIRBuilder.BuildPtrByteOff (b, "", src,
                                          M3RT.OA_elt_ptr DIV Target.Byte));
  END StaticEltsOfMSIR;

(* The constructor that p is, or is nested in, has a statically detected
   runtime error: its use faults (CheckUseFailureMSIR), and the CG walk
   compiles no element of it, so no check of one, nor that check's
   warning. *)
PROCEDURE StaticallyFails (p: T): BOOLEAN =
  VAR top := p.top;
  BEGIN
    IF top = NIL THEN top := p END;
    RETURN top.state >= StateTyp.Checked
       AND AssignStmt.DoGenRTAbort (top.RTErrorCode);
  END StaticallyFails;

PROCEDURE LValueMSIR_MSIR (p: T;  <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
(* Materialize the array constructor into a fresh alloca and return its address.
   Handles 1-D and multi-D constructors where each element is a simple expression
   or a nested ArrayExpr.  Abandons on keyword/range elements or unsupported types. *)
VAR
  b        : MSIR.Block;
  arrT     : MSIR.T;
  eltT     : MSIR.T;
  alloca   : MSIR.Value;
  elemAddr, elemVal : MSIR.Value;
  indexT, innerT : Type.T;
  nElts    : INTEGER;
  intT     : MSIR.T;
  baseType : Type.T;
BEGIN
  (* An array constructor with a statically out-of-range element is a checked
     runtime error (CT-warned), raised by the CG path via CheckUseFailure ->
     CG.Abort.  Emit the MSIR analogue (unconditional ReportFault); execution
     falls through to build the now-unreachable array.  Mirrors SetExpr. *)
  EVAL CheckUseFailureMSIR (p);
  nElts := p.eltCt;
  IF nElts < 0 THEN
    MSIRBuilder.Abandon ("ArrayExpr: element count not computed");
    RETURN NIL;
  END;
  (* Use repType (set by Represent) for the concrete type if available, else semType. *)
  baseType := p.repType;
  IF baseType = NIL THEN baseType := p.type END;
  (* Split to get element type. *)
  IF NOT ArrayType.Split (baseType, indexT, innerT) THEN
    MSIRBuilder.Abandon ("ArrayExpr: cannot split array type");
    RETURN NIL;
  END;
  (* An open-typed constructor (e.g. OpenValue : ARRAY OF ARRAY OF T {Row0, ...},
     or p277's ARRAY OF OArr {OArr{...}, ...}) splits to an OPEN element type,
     which Translate maps to OpenArray -> the eltBits<0/OpenArray NIL bail below,
     silently dropping the constructor into a zeroed target (p269 LVarInitOpen :=
     OpenValue; p277 OArrsInOArr).  The declared element type is open, so it has
     no sized slot and CheckInfo(innerT) fails; but every element compiles to a
     CONCRETE fixed array (only the outermost level carries the open element
     type — each inner constructor splits to its fixed leaf and builds a packed
     [K x i8]).  Build element 0 to discover the concrete element MSIR type, then
     allocate [nElts x concreteElt] and copy each element in by a typed aggregate
     load/store.  Mirrors CG laying out the flat data of an open constructor,
     sizing from the (m3front-derived) element type.  Recurses naturally for
     deeper open nesting (each level's element build re-enters here). *)
  IF innerT # NIL AND OpenArrayType.Is (innerT)
     AND p.args # NIL AND p.eltCt > 0 THEN
    VAR e0 := Expr.LValueMSIR (p.args^[0]);
    BEGIN
      IF e0 # NIL AND MSIR.Kind (MSIR.ValueType (e0)) = MSIR.TypeKind.Ptr THEN
        VAR ceT := MSIR.EltType (MSIR.ValueType (e0));
        BEGIN
          IF MSIR.Kind (ceT) = MSIR.TypeKind.FixedArray THEN
            (* ceT is the element's concrete storage type, already sized from the
               m3front type by the recursive element build (its sub-byte path
               sizes itself via Type.CheckInfo, declared padding included).  Copy
               each element by a typed aggregate load/store of ceT — no re-derived
               byte count needed; the type carries the size. *)
            VAR nOuter  := p.eltCt;
                oArrT   := MSIRBuilder.TFixedArrayI (nOuter, ceT);
                oB      := MSIRBuilder.CurrentBlock ();
                oAlloca := MSIR.BuildAlloca (oB, "", oArrT);
                oIntT   := MSIR.TI (Target.Integer.size);
            BEGIN
              FOR i := 0 TO nOuter - 1 DO
                VAR bb  := MSIRBuilder.CurrentBlock ();
                    ea  := MSIR.BuildArrayElemAddr (bb, "", oAlloca,
                             MSIR.ConstInt (oIntT, i));
                    src : MSIR.Value;
                BEGIN
                  IF i = 0 THEN src := e0
                  ELSE src := Expr.LValueMSIR (p.args^[MIN (i, LAST (p.args^))]);
                  END;
                  IF src # NIL AND i > 0 THEN
                    src := StaticEltsOfMSIR (p, p.args^[MIN (i, LAST (p.args^))],
                                             src, ceT);
                  END;
                  IF src = NIL THEN
                    MSIRBuilder.Abandon
                      ("open constructor: concrete element has no lvalue");
                    RETURN NIL;
                  END;
                  bb := MSIRBuilder.CurrentBlock ();
                  MSIR.BuildStore (bb, MSIR.BuildLoad (bb, "", ceT, src), ea);
                END;
              END;
              RETURN oAlloca;
            END;
          END;
        END;
      END;
      (* Elements are DYNAMIC open-array values (dereferenced heap arrays, or
         nested constructors of such — p269 Dynamic.m3).  No static concrete
         element type exists; build a dynamically-sized flat temp + dope. *)
      RETURN DynOpenConstructorMSIR (p, innerT, e0);
    END;
  END;
  (* An empty constructor of open arrays (ARRAY OF ARRAY OF T {}) has no
     elements to give its inner levels a length: they have length zero, as
     ArrayExpr's representation gives them.  So it is a zero-length fixed
     array, one level for each open level of its elements. *)
  IF innerT # NIL AND OpenArrayType.Is (innerT) AND p.eltCt = 0 THEN
    eltT := MSIRType.Translate (OpenArrayType.NonopenEltType (innerT));
    IF eltT = NIL THEN
      MSIRBuilder.Abandon ("ArrayExpr: unsupported element type");
      RETURN NIL;
    END;
    FOR k := 0 TO OpenArrayType.OpenDepth (innerT) DO
      eltT := MSIRBuilder.TFixedArrayI (0, eltT);
    END;
    RETURN MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", eltT);
  END;
  eltT := MSIRType.Translate (innerT);
  IF eltT = NIL THEN
    MSIRBuilder.Abandon ("ArrayExpr: unsupported element type");
    RETURN NIL;
  END;
  (* Apply EltPack correction, matching TranslateFixedArray: compact subranges
     like [0..15] are stored as i8 in arrays, not as i64 (the base INTEGER type).
     For element types with no scalar bit width (BitWidth <= 0):
       - Ptr/GcRef/GcSlot: keep the natural pointer type (procedure values etc.).
       - OpenArray/FixedArray: return NIL — cannot build constructor in MSIR yet.
         Callers (CompileMSIR_MSIR, UserInit initAllocated path) handle NIL.
     For sub-byte elements (eltPack < Target.Byte): TranslateFixedArray uses
     ByteArrayFallback [N × i8], but we would build [N × iK] with K < 8, which
     mismatches the consumer's expected slot type.  Return NIL so callers
     handle the missing value gracefully (assignment/init silently skipped). *)
  VAR eltPack := ArrayType.EltPack (baseType);
      eltBits := MSIR.BitWidth (eltT);
  BEGIN
    IF eltBits < 0 THEN
      VAR k := MSIR.Kind (eltT); BEGIN
        IF k = MSIR.TypeKind.OpenArray THEN
          RETURN NIL;  (* cannot build open-array elements inline *)
        END;
        (* FixedArray elements (array-of-arrays): built below by memcpy'ing each
           element's array into its slot.  Ptr/GcRef/GcSlot: keep eltT as-is. *)
      END;
    ELSIF eltPack > 0 AND eltPack # eltBits THEN
      eltT := MSIR.TI (eltPack);
    END;
    (* eltBits > 0 restricts this to SCALAR sub-byte elements.  A multi-dim
       packed array (ARRAY OF ARRAY OF BITS 4) reports the same innermost
       eltPack but has nested-array elements (eltBits < 0); those are built by
       the per-element memcpy loop below, each inner row packed by its own
       recursive LValueMSIR_MSIR (p277 OArrsInOArr). *)
    IF eltPack > 0 AND eltBits > 0
       AND (eltPack < Target.Byte OR ArrayType.EltsAreBitAddressed (baseType)) THEN
      (* Bit-addressed elements, under a byte or not a multiple of the
         array's alignment (BITS 12 FOR ..., five to a word): the array is
         bytes (ByteArrayFallback) and each element goes in at its bit
         offset.  Build using InsertBitField.
         Size the byte array by the type's DECLARED storage (CheckInfo.size, the
         same source CG's Declare_temp sizing derives from), not the dense
         nElts*eltPack bit count: the declared size can be padded larger (p277:
         ARRAY[0..3] OF BITS 5 = 20 dense bits, 4-byte declared storage), and
         every consumer — by-value call formals (Translate(Arr) = [N x i8]),
         record fields, array-element strides — is typed by the declared width.
         Padding bytes are zeroed below. *)
      IF nElts < 0 THEN nElts := 0 END;
      VAR curB   := MSIRBuilder.CurrentBlock ();  (* must fetch before use *)
          totalBits := nElts * eltPack;
          denseBytes := (totalBits + Target.Byte - 1) DIV Target.Byte;
          declInfo  : Type.Info;
          nBytes    : INTEGER;
          baT       : MSIR.T;
          bAlloca   : MSIR.Value;
      BEGIN
        EVAL Type.CheckInfo (baseType, declInfo);
        nBytes := MAX (denseBytes,
                       (declInfo.size + Target.Byte - 1) DIV Target.Byte);
        baT     := MSIR.TFixedArray (nBytes, MSIR.TI (Target.Byte));
        bAlloca := MSIR.BuildAlloca (curB, "", baT);
        (* Zero the alloca first. *)
        FOR j := 0 TO nBytes - 1 DO
          curB := MSIRBuilder.CurrentBlock ();
          MSIR.BuildStore (curB, MSIR.ConstInt (MSIR.TI (Target.Byte), 0),
                           MSIRBuilder.BuildPtrByteOff (curB, "", bAlloca, j));
        END;
        (* Insert each element at its bit offset.  Each explicit element is
           evaluated once and checked as an assignment to an element is
           (AssignStmt.DoEmit in PrepRecurse); '..' repeats the last. *)
        VAR ev: MSIR.Value := NIL;
        BEGIN
          FOR i := 0 TO nElts - 1 DO
            IF p.args # NIL AND i <= LAST (p.args^) THEN
              ev := Expr.CompileMSIR (p.args^[i]);
              IF ev = NIL THEN RETURN NIL END;
              IF NOT StaticallyFails (p) THEN
                ev := AssignStmt.EmitRTCheckMSIR (innerT, p.args^[i], ev);
              END;
            END;
            IF ev = NIL THEN
              MSIRBuilder.Abandon ("ArrayExpr: packed constructor has no elements");
              RETURN NIL;
            END;
            MSIRBuilder.InsertBitField (bAlloca, i * eltPack, eltPack, ev);
          END;
        END;
        RETURN bAlloca;
      END;
    END;
  END;
  IF nElts < 0 THEN nElts := 0 END;
  (* Keep nElts = 0 for an empty constructor (ARRAY OF T {}): LLVM accepts a
     zero-length array alloca, and the [0 x T] type must be preserved so a
     consumer (e.g. a VALUE open-array arg) reads FixedArrayLen = 0 — clamping
     to 1 gave NUMBER() = 1 with a garbage element. *)
  arrT := MSIRBuilder.TFixedArrayI (nElts, eltT);
  b := MSIRBuilder.CurrentBlock ();
  alloca := MSIR.BuildAlloca (b, "", arrT);
  intT := MSIR.TI (Target.Integer.size);
  (* Array-of-arrays: each element is itself an array, copied by memcpy rather
     than a scalar store.  Compute the inner element byte size from the M3
     element type. *)
  VAR isArrayElt := MSIR.Kind (eltT) = MSIR.TypeKind.FixedArray;
      eltBytes   := 0;
      fillVal    : MSIR.Value := NIL;  (* last explicit scalar element, for '..' *)
      fillAddr   : MSIR.Value := NIL;  (* where the last explicit array element
                                          was stored, for '..' *)
  BEGIN
    IF isArrayElt THEN
      VAR info: Type.Info;
      BEGIN
        EVAL Type.CheckInfo (innerT, info);
        eltBytes := info.size DIV Target.Char.size;
      END;
    END;
    FOR i := 0 TO p.eltCt - 1 DO
      b        := MSIRBuilder.CurrentBlock ();
      elemAddr := MSIR.BuildArrayElemAddr (b, "", alloca,
                    MSIR.ConstInt (intT, i));
      IF isArrayElt THEN
        (* Copy the element array into its slot.  The element expression (a
           named constant array, a variable, or a nested constructor) has an
           lvalue; memcpy from it.  '..' repeat reuses the last explicit arg. *)
        IF p.args = NIL THEN
          MSIRBuilder.Abandon ("ArrayExpr: array elements but no arguments");
          RETURN NIL;
        END;
        IF i <= LAST (p.args^) THEN
          (* An explicit element: evaluated once.  An open array among
             fixed ones is checked against the element's shape and its
             elements, not its dope, copied (StaticEltsOfMSIR). *)
          VAR arg := p.args^[i];
              src := Expr.LValueMSIR (arg);
          BEGIN
            IF src = NIL THEN
              MSIRBuilder.Abandon ("ArrayExpr: array element has no lvalue");
              RETURN NIL;
            END;
            src := StaticEltsOfMSIR (p, arg, src, eltT);
            IF src = NIL THEN RETURN NIL END;
            b := MSIRBuilder.CurrentBlock ();
            elemAddr := MSIR.BuildArrayElemAddr (b, "", alloca,
                          MSIR.ConstInt (intT, i));
            IF eltBytes > 0 THEN
              MSIRBuilder.EmitMemcpy (elemAddr, src, eltBytes);
              (* The block read barrier on the element's copy where the
                 front end decides (#1388), as Compile's. *)
              IF NOT OpenArrayType.Is (Expr.TypeOf (arg))
                 AND Expr.CopyNeedsBarrier (arg) THEN
                MSIRBuilder.EmitLoadBlock (elemAddr, Expr.TypeOf (arg));
              END;
            END;
            fillAddr := elemAddr;
          END;
        ELSIF eltBytes > 0 AND fillAddr # NIL THEN
          (* '..': the last explicit element, as it was stored *)
          MSIRBuilder.EmitMemcpy (elemAddr, fillAddr, eltBytes);
        END;
      ELSE
        IF p.args = NIL OR i > LAST (p.args^) THEN
          (* '..' region: M3 semantics repeat the LAST explicit element, not
             zero (TInt.MOne = Int{16_FF,..} became {FF,0,..} = +255 in the
             stage-2 compiler: LAST of empty subranges 255, NUMBER 256, p009).
             The element was evaluated exactly once above — CG parity. *)
          elemVal := fillVal;
          IF elemVal = NIL THEN
            elemVal := MSIR.ConstZero (eltT);  (* no explicit args at all *)
            IF elemVal = NIL THEN RETURN NIL END;
          END;
        ELSE
          elemVal := Expr.CompileMSIR (p.args^[i]);
          IF elemVal = NIL THEN RETURN NIL END;
          (* checked as an assignment to an element is (AssignStmt.DoEmit in
             PrepRecurse): range, NARROW, nested procedure *)
          IF NOT StaticallyFails (p) THEN
            elemVal := AssignStmt.EmitRTCheckMSIR (innerT, p.args^[i], elemVal);
            IF elemVal = NIL THEN RETURN NIL END;
          END;
          (* its slot, now: the check may have ended the block *)
          b := MSIRBuilder.CurrentBlock ();
          elemAddr := MSIR.BuildArrayElemAddr (b, "", alloca,
                        MSIR.ConstInt (intT, i));
          (* Truncate/ZExt element value to match packed element width. *)
          b := MSIRBuilder.CurrentBlock ();
          VAR srcBits := MSIR.BitWidth (MSIR.ValueType (elemVal));
              dstBits := MSIR.BitWidth (eltT);
          BEGIN
            IF srcBits > 0 AND dstBits > 0 AND srcBits # dstBits THEN
              IF srcBits > dstBits
                THEN elemVal := MSIR.BuildINarrow (b, "", elemVal, eltT);
                ELSE elemVal := MSIR.BuildZExt  (b, "", elemVal, eltT);
              END;
            END;
          END;
          IF i = LAST (p.args^) THEN fillVal := elemVal END;
        END;
        b := MSIRBuilder.CurrentBlock ();
        MSIR.BuildStore (b, elemVal, elemAddr);
      END;
    END;
  END;
  RETURN alloca;
END LValueMSIR_MSIR;

PROCEDURE GenLiteralMSIR (p: T;  ft: MSIR.T): MSIR.Value =
(* Static/global-initializer constant: inline ConstAggArray for a fixed-array
   field (ConstAggMSIR). *)
  BEGIN
    IF ft # NIL AND MSIR.Kind (ft) = MSIR.TypeKind.FixedArray THEN
      RETURN ConstAggMSIR (p, Expr.TypeOf (p), ft);
    END;
    RETURN NIL;
  END GenLiteralMSIR;

PROCEDURE CompileMSIR_MSIR (p: T): MSIR.Value =
  VAR addr: MSIR.Value;  arrT: MSIR.T;
  BEGIN
    addr := Expr.LValueMSIR (p);
    IF addr = NIL THEN RETURN NIL END;
    arrT := MSIR.EltType (MSIR.ValueType (addr));  (* TFixedArray(n, eltT) *)
    RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", arrT, addr);
  END CompileMSIR_MSIR;

PROCEDURE Capture (p: T;  ca: CaptureAnalysis.T) =
  BEGIN
    IF p.args # NIL THEN
      FOR i := 0 TO LAST (p.args^) DO
        Expr.Capture (p.args[i], ca);
      END;
    END;
  END Capture;

(* ---- Constant images (global/static initializers) ----------------------

   A constant array constructor is lowered to a pure constant MSIR value (no
   IR): an inline ConstAggArray for a nested or field initializer
   (genLiteralMSIR), or a private constant global for a named CONST array
   (ConstArrayMSIR).  Element i of a constructor with fewer elements than its
   type repeats the last explicit element ('..'). *)

PROCEDURE ConstElt (p: T;  i: INTEGER): Expr.T =
  BEGIN
    RETURN p.args^[MIN (i, LAST (p.args^))];
  END ConstElt;

PROCEDURE ConstLength (p: T;  indexT: Type.T): INTEGER =
(* The number of elements of p's value: its index type's, or, when that is
   open, the number of explicit elements. *)
  VAR n: INTEGER;
  BEGIN
    IF indexT = NIL OR NOT TInt.ToInt (Type.Number (indexT), n) OR n <= 0 THEN
      n := NUMBER (p.args^);
    END;
    RETURN n;
  END ConstLength;

PROCEDURE PackedConstBytes (p: T;  n, eltPack, nBytes: INTEGER)
  : REF ARRAY OF MSIR.Value =
(* The n sub-byte (BITS eltPack FOR, eltPack < 8) elements of p bit-packed
   into nBytes bytes, zero-padded: the little-endian bit-within-byte layout
   InsertBitField uses on the runtime constructor path, so the packed reads
   (ExtractBitField) see the same bits.  NIL (after Abandon) if an element is
   not a constant integer. *)
  VAR
    byteVals := NEW (REF ARRAY OF INTEGER, nBytes);
    belts    := NEW (REF ARRAY OF MSIR.Value, nBytes);
    ev       : MSIR.Value;
  BEGIN
    FOR j := 0 TO nBytes - 1 DO byteVals[j] := 0 END;
    FOR i := 0 TO n - 1 DO
      ev := Expr.CompileMSIR (ConstElt (p, i));
      IF ev = NIL OR MSIR.GetValueKind (ev) # MSIR.ValueKind.ConstInt THEN
        MSIRBuilder.Abandon ("ConstArray: packed element is not a constant integer");
        RETURN NIL;
      END;
      MSIRBuilder.PackConstBits (byteVals, i * eltPack, eltPack,
                                 MSIR.GetIntVal (ev));
    END;
    FOR j := 0 TO nBytes - 1 DO
      belts[j] := MSIR.ConstInt (MSIR.TI (Target.Byte), byteVals[j]);
    END;
    RETURN belts;
  END PackedConstBytes;

(* EXPORTED: *)
PROCEDURE PackConstMSIR (e: Expr.T;  t: Type.T;  bitOff: INTEGER;
                         bytes: REF ARRAY OF INTEGER): BOOLEAN =
  VAR p := ArrayConstrExpr (e);  indexT, eltT: Type.T;  n, pack: INTEGER;
  BEGIN
    IF p = NIL THEN RETURN FALSE END;
    IF NOT ArrayType.Split (t, indexT, eltT) OR indexT = NIL THEN
      RETURN FALSE;  (* a fixed array type only: its elements' spacing *)
    END;
    IF p.args = NIL OR NUMBER (p.args^) = 0 THEN RETURN TRUE END;
    n := ConstLength (p, indexT);
    pack := ArrayType.EltPack (t);
    IF pack <= 0 THEN RETURN n = 0 END;
    FOR i := 0 TO n - 1 DO
      IF NOT RecordExpr.PackConstMSIR (ConstElt (p, i), eltT,
                                       bitOff + i * pack, bytes) THEN
        RETURN FALSE;
      END;
    END;
    RETURN TRUE;
  END PackConstMSIR;

(* The image of the constant constructor p, of the fixed array type arrT
   whose elements are addressed by bits (BITS 12 FOR ..., or records of
   such), as nBytes bytes: the elements at ArrayType.EltPack (arrT) bits
   apart, zero-padded.  NIL if some element has no image as bits. *)
PROCEDURE BitAddressedConstBytes (p: T;  arrT: Type.T;  nBytes: INTEGER)
  : REF ARRAY OF MSIR.Value =
  VAR
    bytes := NEW (REF ARRAY OF INTEGER, MAX (nBytes, 1));
    belts := NEW (REF ARRAY OF MSIR.Value, nBytes);
  BEGIN
    FOR j := 0 TO LAST (bytes^) DO bytes[j] := 0 END;
    IF NOT PackConstMSIR (p, arrT, 0, bytes) THEN RETURN NIL END;
    FOR j := 0 TO nBytes - 1 DO
      belts[j] := MSIR.ConstInt (MSIR.TI (Target.Byte), bytes[j]);
    END;
    RETURN belts;
  END BitAddressedConstBytes;

PROCEDURE ConcreteConstAggType (elt: Expr.T): MSIR.T =
(* For a (possibly multi-dimensional OPEN) array-constructor element, return the
   concrete flat MSIR FixedArray type [n0 x [n1 x ... leaf]] matching the
   constructor's actual per-level element counts.  MSIRType.Translate of an open
   type yields a dope {ptr,size}; a const array of open-typed elements must
   instead materialise as nested fixed DATA (the dopes are built at the use site
   from that flat data).  Recurse when the inner element type is itself open, so
   ARRAY OF ARRAY OF ARRAY OF T does not leave a {ptr,size} at the middle level
   (p280 TestArrayMO const array-of-dopes / GenOpenArgMSIR depth mismatch). *)
  VAR ae := ArrayConstrExpr (elt);
      idxT, innerEltT: Type.T;  n: INTEGER;  innerMsir: MSIR.T;
  BEGIN
    IF ae = NIL OR NOT ArrayType.Split (Expr.TypeOf (elt), idxT, innerEltT) THEN
      RETURN MSIRType.Translate (Expr.TypeOf (elt));
    END;
    n := ConstLength (ae, idxT);
    innerMsir := MSIRType.Translate (innerEltT);
    IF innerMsir # NIL AND MSIR.Kind (innerMsir) = MSIR.TypeKind.OpenArray
       AND NUMBER (ae.args^) > 0 THEN
      innerMsir := ConcreteConstAggType (ae.args^[0]);
    ELSIF n > 0 AND Type.IsOrdinal (innerEltT) THEN
      (* A row of elements under a byte: the bytes that hold them, as
         ConstAggMSIR packs them.  (As so many of the element's own type,
         three BITS 1 FOR BOOLEAN were three i1, and the packed bytes
         5, 0, 0 stored in them were 1, 0, 0.) *)
      VAR pack := ArrayType.EltPack (Expr.TypeOf (elt));
      BEGIN
        IF 0 < pack AND pack < Target.Byte THEN
          RETURN MSIR.TFixedArray ((n * pack + Target.Byte - 1) DIV Target.Byte,
                                   MSIR.TI (Target.Byte));
        END;
      END;
    END;
    IF innerMsir = NIL OR n <= 0 THEN RETURN NIL END;
    RETURN MSIR.TFixedArray (n, innerMsir);
  END ConcreteConstAggType;

PROCEDURE ConstEltMSIR (elt: Expr.T;  eltMsir: MSIR.T): MSIR.Value =
(* A compile-time-constant MSIR value for one element of a constant array:
   nested fixed-array constructors recurse to an inline ConstAggArray, record
   constructors give a ConstStruct, scalars come from Expr.CompileMSIR.
   NIL (after Abandon) for a value that cannot appear in a global constant
   initializer. *)
  VAR ae: T;  cv, v: MSIR.Value;  folded: Expr.T;  addr: Target.Int;
  BEGIN
    (* Resolve named CONST references (NamedExpr wrapping an ArrayExpr) so that
       nested arrays like b = {c, c, ...} where c is a CONST are inlined as
       ConstAggArray values rather than triggering an abandon (p081). *)
    folded := Expr.ConstValue (elt);
    IF folded # NIL AND folded # elt THEN elt := folded END;
    ae := ArrayConstrExpr (elt);
    IF ae # NIL AND MSIR.Kind (eltMsir) = MSIR.TypeKind.FixedArray THEN
      (* Nested fixed-array element: naturally aligned, OR sub-byte packed
         (bit-addressed, declared [N x i8]) — ConstAggMSIR's packed branch
         bit-packs the latter under eltMsir's declared byte count (p277
         CArrsInCArr: a const array whose elements are const packed arrays). *)
      RETURN ConstAggMSIR (ae, Expr.TypeOf (elt), eltMsir);
    END;
    IF ae # NIL
       AND NOT ArrayType.EltsAreBitAddressed (Expr.TypeOf (elt))
       AND MSIR.Kind (eltMsir) = MSIR.TypeKind.OpenArray THEN
      (* Element declared as open array (e.g. CONST b = ARRAY OF ARRAY OF INTEGER {c,...},
         or p280's ARRAY OF ARRAY OF ARRAY OF INTEGER).  Materialise it as nested
         fixed DATA using the constructor's concrete per-level counts — recursing
         so a middle open dimension does not leave a {ptr,size} dope (p081, p280). *)
      VAR concreteArrT := ConcreteConstAggType (elt);
      BEGIN
        IF concreteArrT # NIL
           AND MSIR.Kind (concreteArrT) = MSIR.TypeKind.FixedArray THEN
          RETURN ConstAggMSIR (ae, Expr.TypeOf (elt), concreteArrT);
        END;
      END;
    END;
    IF RecordExpr.Is (elt) THEN
      cv := Expr.GenLiteralMSIR (elt, MSIRType.Translate (Expr.TypeOf (elt)));
      IF cv # NIL THEN RETURN cv END;
      IF MSIRBuilder.CurrentBlock () = NIL THEN
        (* a global's initializer: there is no block to build the record in *)
        MSIRBuilder.Abandon ("ConstArray: record element has no constant image");
        RETURN NIL;
      END;
    END;
    IF AddressExpr.Split (Expr.ConstValue (elt), addr) THEN
      (* an address constant: its static image (other than NIL it has no
         value without a block to convert in) *)
      cv := Expr.ConstLiteralMSIR (elt, eltMsir);
      IF cv # NIL THEN RETURN cv END;
    END;
    IF SetExpr.Is (Expr.ConstValue (elt)) THEN
      (* A constant set, as data: CompileMSIR builds a multi-word set from
         set intrinsics, and a global's initializer has no block for them
         (sgml's SymSet, an array of SET OF Symbol). *)
      cv := Expr.ConstLiteralMSIR (elt, eltMsir);
      IF cv # NIL THEN RETURN cv END;
    END;
    v := Expr.CompileMSIR (elt);
    IF v = NIL THEN RETURN NIL END;  (* e.g. sub-byte packed element *)
    (* Coerce integer constants to the declared element type (IntegerExpr
       produces TI(64) for literals even when the element type is narrower). *)
    IF MSIR.GetValueKind (v) = MSIR.ValueKind.ConstInt AND
       NOT MSIR.Equal (MSIR.ValueType (v), eltMsir) THEN
      v := MSIR.ConstIntT (eltMsir, MSIR.GetTIntVal (v));
    END;
    CASE MSIR.GetValueKind (v) OF
    | MSIR.ValueKind.ConstInt, MSIR.ValueKind.ConstFloat,
      MSIR.ValueKind.ConstNil, MSIR.ValueKind.ConstProc,
      MSIR.ValueKind.ConstTextLit, MSIR.ValueKind.ConstStruct,
      MSIR.ValueKind.ConstAggArray,
      MSIR.ValueKind.GlobalRef, MSIR.ValueKind.StructFieldRef => (* OK *)
    ELSE
      MSIRBuilder.Abandon ("ConstArray: element has non-constant value (kind "
                           & Fmt.Int (ORD (MSIR.GetValueKind (v)))
                           & ") — cannot emit global");
      RETURN NIL;
    END;
    RETURN v;
  END ConstEltMSIR;

PROCEDURE ConstAggMSIR (p: T;  arrType: Type.T;  arrMsir: MSIR.T): MSIR.Value =
(* An inline ConstAggArray for the fixed-array constructor p of Modula-3
   type arrType (MSIR type arrMsir). *)
  VAR
    indexT, eltT: Type.T;
    eltMsir: MSIR.T;
    nTotal: INTEGER;
    elts: REF ARRAY OF MSIR.Value;
    eltPack := ArrayType.EltPack (arrType);
  BEGIN
    IF NOT ArrayType.Split (arrType, indexT, eltT) THEN
      MSIRBuilder.Abandon ("ConstArray: nested element is not an array type");
      RETURN NIL;
    END;
    (* Use the outer array's declared MSIR element type (which incorporates
       EltPack overrides for BOOLEAN/subrange) rather than re-translating eltT
       from scratch.  Without this, BOOLEAN elements in [N x i8] arrays emit
       as i1 constants — causing an LLVM type mismatch. *)
    IF MSIR.Kind (arrMsir) = MSIR.TypeKind.FixedArray THEN
      eltMsir := MSIR.FixedArrayElt (arrMsir);
    ELSE
      eltMsir := MSIRType.Translate (eltT);
    END;
    IF eltMsir = NIL THEN
      MSIRBuilder.Abandon ("ConstArray: nested element has unsupported element type");
      RETURN NIL;
    END;
    nTotal := ConstLength (p, indexT);
    (* Sub-byte packed element array (BITS n FOR, n < 8): the declared storage is
       a byte array [nBytes x i8] with elements bit-packed, so emitting one
       ConstInt per logical element is a type mismatch (p279 ARRAY[2..6] OF
       BITS 6; p277 BITS 5/4 arrays).  Only the SCALAR-element case is packed
       here: ArrayType.EltPack returns the INNERMOST element pack, so a
       multi-dim packed array (ARRAY OF ARRAY OF BITS 4) also reports pack < 8,
       but its direct elements are sub-arrays, which recurse through the
       element loop below (p269 Constants). *)
    IF eltPack > 0 AND eltPack < Target.Byte AND Type.IsOrdinal (eltT) THEN
      (* Emit under the caller's declared type: arrMsir is [N x i8] derived
         from the declared type at a safe (pre-codegen) time, and N can exceed
         the dense byte count when the storage is padded (p277: ARRAY[0..3] OF
         BITS 5 = 3 dense bytes in [4 x i8]).  NOTE: do NOT query
         Type.CheckInfo/MSIRType.Translate here for the declared size — fresh
         type queries at MSIR-codegen time corrupted later SubscriptExpr
         codegen (p269); arrMsir is already in hand. *)
      VAR denseBytes := (nTotal * eltPack + Target.Byte - 1) DIV Target.Byte;
          nBytes     := denseBytes;
      BEGIN
        IF MSIR.Kind (arrMsir) = MSIR.TypeKind.FixedArray THEN
          nBytes := MSIR.FixedArrayLen (arrMsir);
          IF nBytes < denseBytes THEN
            MSIRBuilder.Abandon ("ConstArray: packed constructor larger than declared type");
            RETURN NIL;
          END;
        END;
        elts := PackedConstBytes (p, nTotal, eltPack, nBytes);
        IF elts = NIL THEN RETURN NIL END;
        RETURN MSIR.ConstAggArray (arrMsir, elts^);
      END;
    END;
    (* Elements addressed by bits but not smaller than a byte (BITS 12 FOR
       ...): the declared storage is bytes all the same, and one constant
       per element would lay them a byte apart. *)
    IF indexT # NIL AND ArrayType.EltsAreBitAddressed (arrType)
       AND MSIR.Kind (arrMsir) = MSIR.TypeKind.FixedArray
       AND MSIR.BitWidth (MSIR.FixedArrayElt (arrMsir)) = Target.Byte THEN
      elts := BitAddressedConstBytes (p, arrType, MSIR.FixedArrayLen (arrMsir));
      IF elts # NIL THEN RETURN MSIR.ConstAggArray (arrMsir, elts^) END;
    END;
    elts := NEW (REF ARRAY OF MSIR.Value, nTotal);
    FOR i := 0 TO nTotal - 1 DO
      elts[i] := ConstEltMSIR (ConstElt (p, i), eltMsir);
      IF elts[i] = NIL THEN RETURN NIL END;
    END;
    IF nTotal > 0 AND MSIR.Kind (eltMsir) = MSIR.TypeKind.FixedArray
       AND MSIR.Kind (MSIR.ValueType (elts[0])) = MSIR.TypeKind.Struct THEN
      (* images that are structs of byte runs and pointers (see
         ConstArrayMSIR): the constant has their type *)
      RETURN MSIR.ConstAggArray (
               MSIRBuilder.TFixedArrayI (nTotal, MSIR.ValueType (elts[0])),
               elts^);
    END;
    RETURN MSIR.ConstAggArray (arrMsir, elts^);
  END ConstAggMSIR;

(* NOTE on open-array type propagation: CONST b = ARRAY OF ARRAY OF T {c,...}
   declares b with an open type (ARRAY OF ARRAY OF T), so Constant.Check stores
   valExpr.tipe as the open type.  ArrayType.Split on this open type yields
   eltT = ARRAY OF T (also open), causing eltMsir = OpenArray instead of FixedArray.
   ConstArrayMSIR works around this (it uses the first element's concrete type,
   and takes the element MSIR type from the built elements).  The root fix would
   be in Constant.Check, storing the concrete inferred type. *)

TYPE ConstArrayEntry = RECORD key: Value.T;  val: MSIR.Value END;
VAR
  constArrays     : REF ARRAY OF ConstArrayEntry := NIL;
  constArraysN    : INTEGER := 0;
  constArraysUnit : MSIR.Module := NIL;

(* The byte image of the constant p of the bit-addressed fixed array type
   arrT, at the size the type is declared with; FALSE if it has none. *)
PROCEDURE BitAddressedDecl (arrT: Type.T;  p: T;
                            VAR elts: REF ARRAY OF MSIR.Value): BOOLEAN =
  VAR declT := MSIRType.Translate (arrT);
  BEGIN
    IF declT = NIL OR MSIR.Kind (declT) # MSIR.TypeKind.FixedArray
       OR MSIR.BitWidth (MSIR.FixedArrayElt (declT)) # Target.Byte THEN
      RETURN FALSE;
    END;
    elts := BitAddressedConstBytes (p, arrT, MSIR.FixedArrayLen (declT));
    RETURN elts # NIL;
  END BitAddressedDecl;

(* EXPORTED: *)
PROCEDURE IsFlatMSIR (lv: MSIR.Value): BOOLEAN =
  VAR t: MSIR.T;
  BEGIN
    IF lv = NIL THEN RETURN FALSE END;
    t := MSIR.ValueType (lv);
    RETURN MSIR.Kind (t) = MSIR.TypeKind.Ptr
       AND MSIR.Kind (MSIR.EltType (t)) = MSIR.TypeKind.FixedArray;
  END IsFlatMSIR;

PROCEDURE FlatLevelLen (e: Expr.T;  level: INTEGER;  VAR n: INTEGER): BOOLEAN =
(* The number of elements of dimension "level" of e, where e's source says:
   the length Check found for that level of e's constructor, or e's
   concrete type if e is not a constructor.  (Not a constructor's concrete
   type: asking for it fixes its layout, which the MSIR walk has not.) *)
  VAR c := ArrayConstrExpr (e);  t, ixT, etT: Type.T;
  BEGIN
    IF c # NIL THEN
      IF c.top = NIL OR c.top.levels = NIL THEN RETURN FALSE END;
      level := c.depth + level;
      IF level > LAST (c.top.levels^) THEN RETURN FALSE END;
      n := c.top.levels^[level].staticLen;
      RETURN n >= 0;
    END;
    t := Expr.RepTypeOf (e);
    FOR i := 0 TO level DO
      IF t = NIL THEN RETURN FALSE END;
      t := Type.StripPacked (t);
      IF OpenArrayType.Is (t) OR NOT ArrayType.Split (t, ixT, etT)
         OR ixT = NIL THEN
        RETURN FALSE;
      END;
      IF i = level THEN RETURN TInt.ToInt (Type.Number (ixT), n) END;
      t := etT;
    END;
    RETURN FALSE;
  END FlatLevelLen;

(* EXPORTED: *)
PROCEDURE FlatSizesMSIR (flat: MSIR.Value;  e: Expr.T;  skip, eltPack: INTEGER;
                         VAR sizes: ARRAY OF INTEGER): BOOLEAN =
  VAR
    inner := MSIR.EltType (MSIR.ValueType (flat));
    total := 1;
    elt   : MSIR.T;
    n     : INTEGER;
  BEGIN
    FOR k := 0 TO LAST (sizes) DO
      IF total = 0 THEN
        n := 0;  (* below an empty level: nothing to measure *)
      ELSIF MSIR.Kind (inner) # MSIR.TypeKind.FixedArray THEN
        MSIRBuilder.Abandon ("open array laid out flat: too few dimensions");
        RETURN FALSE;
      ELSE
        elt := MSIR.FixedArrayElt (inner);
        IF NOT FlatLevelLen (e, skip + k, n) THEN
          (* The MSIR length; of elements under a byte, it is a number of
             bytes. *)
          n := VAL (MSIR.FixedArrayLen (inner), INTEGER);
          IF eltPack > 0 AND eltPack < Target.Byte
             AND (MSIR.Kind (elt) = MSIR.TypeKind.I8
                  OR MSIR.Kind (elt) = MSIR.TypeKind.W8) THEN
            n := n * Target.Byte DIV eltPack;
          END;
        END;
        inner := elt;
      END;
      sizes[k] := n;
      total := total * n;
    END;
    RETURN TRUE;
  END FlatSizesMSIR;

CONST RowChunk = 56;  (* bits copied at a time: 7 + 56 <= 64 *)

(* Whether the array laid out flat at "flat", of the given sizes, has rows
   that do not fill their bytes, so that its layout is not a dope's; and if
   so the number of rows, the bits of each row's elements, and the bytes
   from one row to the next. *)
PROCEDURE PaddedRows (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                      eltPack: INTEGER;
                      VAR rows, rowBits, rowBytes: INTEGER): BOOLEAN =
  VAR d := NUMBER (sizes);  rowT: MSIR.T;  wb: INTEGER;
  BEGIN
    IF eltPack <= 0 OR eltPack >= Target.Byte OR d < 2 THEN RETURN FALSE END;
    rows := 1;
    FOR k := 0 TO d - 2 DO rows := rows * sizes[k] END;
    rowBits := sizes[d - 1] * eltPack;
    IF rows <= 1 THEN RETURN FALSE END;
    (* The bytes from one row to the next: those of the row's type, which
       are the bytes its elements fill, or more. *)
    rowBytes := (rowBits + Target.Byte - 1) DIV Target.Byte;
    rowT := MSIR.EltType (MSIR.ValueType (flat));
    FOR k := 0 TO d - 2 DO
      IF rowT # NIL AND MSIR.Kind (rowT) = MSIR.TypeKind.FixedArray
        THEN rowT := MSIR.FixedArrayElt (rowT);
        ELSE rowT := NIL;
      END;
    END;
    IF rowT # NIL AND MSIR.Kind (rowT) = MSIR.TypeKind.FixedArray THEN
      wb := MSIR.BitWidth (MSIR.FixedArrayElt (rowT));
      IF 0 < wb AND wb <= Target.Byte THEN  (* bytes, or a BOOLEAN in each *)
        rowBytes := MAX (rowBytes, MSIR.FixedArrayLen (rowT));
      END;
    END;
    RETURN rowBytes * Target.Byte # rowBits;
  END PaddedRows;

(* EXPORTED: *)
PROCEDURE FlatDataMSIR (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                        eltPack: INTEGER): MSIR.Value =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    rows, rowBits, rowBytes, total, full, tail, wb: INTEGER;
    b: MSIR.Block;  copy, r, c, src, pos, at, v: MSIR.Value;
    l, lc: MSIRBuilder.CountedLoop;
  BEGIN
    IF NOT PaddedRows (flat, sizes, eltPack, rows, rowBits, rowBytes) THEN
      RETURN flat;
    END;
    total    := (rows * rowBits + Target.Byte - 1) DIV Target.Byte;
    full     := rowBits DIV RowChunk;
    tail     := rowBits MOD RowChunk;
    b := MSIRBuilder.CurrentBlock ();
    IF b = NIL THEN RETURN NIL END;
    copy := MSIR.BuildAlloca (b, "", MSIR.TI (Target.Byte));
    IF total > 1 THEN MSIR.AllocaSetCount (copy, total) END;
    MSIRBuilder.EmitZeroBytes (copy, total);
    r := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, rows), l);
    IF r = NIL THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    src := MSIR.BuildPtrAddDyn (b, "", flat,
             MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBytes)));
    pos := MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBits));
    IF full > 0 THEN
      c := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, full), lc);
      IF c = NIL THEN RETURN NIL END;
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.BuildIMul (b, "", c, MSIR.ConstInt (intT, RowChunk));
      v := MSIRBuilder.ExtractRawAt (src, at, RowChunk);
      MSIRBuilder.InsertBitsAt (copy,
        MSIR.BuildIAdd (MSIRBuilder.CurrentBlock (), "", pos, at), RowChunk, v);
      MSIRBuilder.EndCountedLoop (lc);
    END;
    IF tail > 0 THEN
      v := MSIRBuilder.ExtractRawBits (src, full * RowChunk, tail, wb);
      MSIRBuilder.InsertBitsAt (copy,
        MSIR.BuildIAdd (MSIRBuilder.CurrentBlock (), "", pos,
                        MSIR.ConstInt (intT, full * RowChunk)),
        tail, v);
    END;
    MSIRBuilder.EndCountedLoop (l);
    RETURN copy;
  END FlatDataMSIR;

(* EXPORTED: *)
PROCEDURE UnflatDataMSIR (dst, src: MSIR.Value;
                          READONLY sizes: ARRAY OF INTEGER;  eltPack: INTEGER) =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    rows, rowBits, rowBytes, full, tail, n: INTEGER;
    b: MSIR.Block;  r, c, row, pos, at, v: MSIR.Value;
    l, lc: MSIRBuilder.CountedLoop;
  BEGIN
    IF NOT PaddedRows (dst, sizes, eltPack, rows, rowBits, rowBytes) THEN
      n := 1;
      FOR k := 0 TO LAST (sizes) DO n := n * sizes[k] END;
      IF eltPack > 0 THEN
        MSIRBuilder.EmitMemcpy (dst, src, (n * eltPack + Target.Byte - 1)
                                            DIV Target.Byte);
      END;
      RETURN;
    END;
    full := rowBits DIV RowChunk;
    tail := rowBits MOD RowChunk;
    r := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, rows), l);
    IF r = NIL THEN RETURN END;
    b := MSIRBuilder.CurrentBlock ();
    row := MSIR.BuildPtrAddDyn (b, "", dst,
             MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBytes)));
    pos := MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBits));
    IF full > 0 THEN
      c := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, full), lc);
      IF c = NIL THEN RETURN END;
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.BuildIMul (b, "", c, MSIR.ConstInt (intT, RowChunk));
      v := MSIRBuilder.ExtractRawAt (src, MSIR.BuildIAdd (b, "", pos, at),
                                     RowChunk);
      MSIRBuilder.InsertBitsAt (row, at, RowChunk, v);
      MSIRBuilder.EndCountedLoop (lc);
    END;
    IF tail > 0 THEN
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.ConstInt (intT, full * RowChunk);
      v := MSIRBuilder.ExtractRawAt (src, MSIR.BuildIAdd (b, "", pos, at), tail);
      MSIRBuilder.InsertBitsAt (row, at, tail, v);
    END;
    MSIRBuilder.EndCountedLoop (l);
  END UnflatDataMSIR;

VAR constDopeSeq := 0;  (* unique names for the static dopes of constants *)

(* EXPORTED: *)
PROCEDURE DopeOverFlatMSIR (flat: MSIR.Value;  e: Expr.T;
                            skip, depth, eltPack: INTEGER;
                            static := FALSE): MSIR.Value =
  VAR
    ptrT  := MSIR.TPtr (MSIR.TVoid ());
    intT  := MSIR.TI (Target.Integer.size);
    szB   := M3RT.OA_sizes DIV Target.Byte;
    ipB   := Target.Integer.size DIV Target.Byte;
    sizes := NEW (REF ARRAY OF INTEGER, depth);
    flds  := NEW (REF ARRAY OF MSIR.Field, 1 + depth);
    b     : MSIR.Block;
    dope  : MSIR.Value;
    data  : MSIR.Value;
    m     : MSIR.Module;
    g     : MSIR.Global;
  BEGIN
    IF NOT FlatSizesMSIR (flat, e, skip, eltPack, sizes^) THEN RETURN NIL END;
    data := FlatDataMSIR (flat, sizes^, eltPack);
    IF data = NIL THEN RETURN NIL END;
    IF data # flat THEN static := FALSE END;  (* a copy, made at each use *)
    flds[0] := MSIR.Field {name := "", type := ptrT};
    FOR k := 0 TO depth - 1 DO
      flds[1 + k] := MSIR.Field {name := "", type := intT};
    END;
    b := MSIRBuilder.CurrentBlock ();
    m := MSIREmit.CurrentModule ();
    IF static AND m # NIL THEN
      (* The address and the sizes are constants, so storing them again at
         each use is safe in recursion and across threads. *)
      g := MSIR.NewGlobal ("constdope_" & Fmt.Int (constDopeSeq),
                           MSIR.TStruct ("", flds^), isTraced := FALSE);
      INC (constDopeSeq);
      MSIR.GlobalSetPrivate (g);
      MSIR.ModuleAddGlobal (m, g);
      dope := MSIR.GlobalValue (g);
    ELSE
      dope := MSIR.BuildAlloca (b, "", MSIR.TStruct ("", flds^));
    END;
    MSIR.BuildStore (b, data, MSIRBuilder.BuildPtrByteOff (b, "", dope, 0));
    FOR k := 0 TO depth - 1 DO
      MSIR.BuildStore (b, MSIR.ConstInt (intT, sizes[k]),
                       MSIRBuilder.BuildPtrByteOff (b, "", dope, szB + ipB * k));
    END;
    RETURN dope;
  END DopeOverFlatMSIR;

(* EXPORTED: *)
PROCEDURE OpenLValueMSIR (e: Expr.T;  VAR container: MSIR.Value): MSIR.Value =
  VAR
    lv := Expr.HeapLValueMSIR (e, container);
    t: Type.T;  mt: MSIR.T;  depth: INTEGER;  dope: MSIR.Value;
  BEGIN
    IF NOT IsFlatMSIR (lv) THEN RETURN lv END;
    t := Type.Base (Expr.TypeOf (e));
    depth := OpenArrayType.OpenDepth (t);
    IF depth < 1 THEN RETURN lv END;
    dope := DopeOverFlatMSIR (lv, e, 0, depth, OpenArrayType.EltPack (t),
                              static := Expr.ConstValue (e) # NIL
                                        AND NamedExpr.Is (e));
    IF dope = NIL THEN RETURN NIL END;
    container := NIL;
    mt := MSIRType.Translate (t);
    IF mt = NIL OR MSIR.Kind (mt) # MSIR.TypeKind.OpenArray THEN
      RETURN MSIRBuilder.BuildPtrByteOff (MSIRBuilder.CurrentBlock (), "",
                                          dope, 0);
    END;
    RETURN MSIR.RetypeValue (dope, MSIR.TPtr (mt));
  END OpenLValueMSIR;

(* EXPORTED: *)
PROCEDURE FlatLengthMSIR (e: Expr.T;  flat: MSIR.Value;
                          eltPack: INTEGER): INTEGER =
  VAR sizes: ARRAY [0 .. 0] OF INTEGER;
  BEGIN
    IF NOT FlatSizesMSIR (flat, e, 0, eltPack, sizes) THEN RETURN 0 END;
    RETURN sizes[0];
  END FlatLengthMSIR;

(* EXPORTED: *)
PROCEDURE ConstDopeMSIR (key: Value.T;  constExpr: Expr.T): MSIR.Value =
(* The dope of an open-array constant, {data, n0, .., n(depth-1)}, as
   Constant.SetGlobals lays it out for CG, with the data ConstArrayMSIR
   builds (the elements flattened, as ArrayExpr.GenLiteral does).  n0 is the
   number of elements; an inner size is the length of the first element's
   concrete type at that level, or, where that level is open too, the
   number of elements of its constructor. *)
  VAR p := ArrayConstrExpr (constExpr);  elts: MSIR.Value;  dopeT: MSIR.T;
      depth := OpenArrayType.OpenDepth (Expr.TypeOf (constExpr));
      intT  := MSIR.TI (Target.Integer.size);
  BEGIN
    IF p = NIL OR depth < 1 THEN RETURN NIL END;
    VAR fields := NEW (REF ARRAY OF MSIR.Field, depth + 1);
        vals   := NEW (REF ARRAY OF MSIR.Value, depth + 1);
        e      : Expr.T := constExpr;
        ep     : T;
        t, indexT, eltT: Type.T;
        n      : INTEGER;
        total  : INTEGER := 1;
    BEGIN
      FOR k := 0 TO depth - 1 DO
        IF total = 0 THEN
          n := 0;  (* below an empty level: no element to measure *)
        ELSE
          (* e: an element at level k (the constant itself at level 0) *)
          ep := ArrayConstrExpr (e);
          t  := Expr.TypeOf (e);
          IF NOT OpenArrayType.Is (t) AND ArrayType.Split (t, indexT, eltT)
             AND TInt.ToInt (Type.Number (indexT), n) THEN
            (* a concrete fixed array at this level *)
          ELSIF ep # NIL THEN
            n := NUMBER (ep.args^);
          ELSE
            RETURN NIL;  (* an open level of unknown length *)
          END;
        END;
        fields[k + 1] := MSIR.Field {"n" & Fmt.Int (k), intT};
        vals[k + 1]   := MSIR.ConstInt (intT, n);
        total := total * n;
        IF k < depth - 1 AND total # 0 THEN
          IF ep = NIL OR NUMBER (ep.args^) = 0 THEN RETURN NIL END;
          e := ep.args^[0];
        END;
      END;
      IF total = 0 THEN
        (* no elements (A2 = ARRAY OF ARRAY OF INTEGER {ARRAY OF INTEGER {}},
           p281): the data is never read, but point it at storage, not NIL *)
        elts := MSIRBuilder.ConstArrayGlobal (intT,
                  ARRAY OF MSIR.Value {MSIR.ConstInt (intT, 0)});
      ELSE
        elts := ConstArrayMSIR (key, constExpr);
      END;
      IF elts = NIL THEN RETURN NIL END;
      fields[0] := MSIR.Field {"data", MSIR.TPtr (MSIR.TVoid ())};
      vals[0]   := elts;
      dopeT := MSIR.TStruct ("", fields^);
      RETURN MSIRBuilder.ConstArrayGlobal (dopeT, ARRAY OF MSIR.Value {
               MSIR.ConstStruct (dopeT, vals^) });
    END;
  END ConstDopeMSIR;

PROCEDURE ConstArrayMSIR (key: Value.T;  constExpr: Expr.T): MSIR.Value =
  VAR
    p        := ArrayConstrExpr (constExpr);
    arrT     := Expr.TypeOf (constExpr);
    m        := MSIREmit.CurrentModule ();
    indexT, eltT: Type.T;
    eltMsir  : MSIR.T;
    elts     : REF ARRAY OF MSIR.Value;
    n        : INTEGER;
    eltPack  : INTEGER;
    v        : MSIR.Value;
  BEGIN
    IF NOT MSIREmit.IsEnabled () OR m = NIL THEN RETURN NIL END;
    (* One global per CONST and unit. *)
    IF m # constArraysUnit THEN constArraysUnit := m;  constArraysN := 0 END;
    FOR i := 0 TO constArraysN - 1 DO
      IF constArrays[i].key = key THEN RETURN constArrays[i].val END;
    END;
    IF p = NIL THEN
      MSIRBuilder.Abandon ("ConstArray: not an array constructor");  RETURN NIL;
    END;
    IF NOT ArrayType.Split (arrT, indexT, eltT) THEN
      MSIRBuilder.Abandon ("ConstArray: not an array type");  RETURN NIL;
    END;
    (* An open-array eltT (see the NOTE above): use the concrete element type
       of the first explicit element instead (ARRAY [0..1] OF INTEGER).  p081. *)
    IF eltT # NIL AND OpenArrayType.Is (eltT) AND NUMBER (p.args^) > 0 THEN
      VAR concreteElt := Expr.TypeOf (p.args^[0]);
      BEGIN
        IF concreteElt # NIL AND NOT OpenArrayType.Is (concreteElt) THEN
          eltT := concreteElt;
        END;
      END;
    END;
    n := ConstLength (p, indexT);
    eltPack := ArrayType.EltPack (arrT);
    IF eltPack > 0 AND eltPack < Target.Byte AND Type.IsOrdinal (eltT) THEN
      (* Sub-byte packed element array: the PACKED byte image, zero-padded to
         the declared storage width, NOT one slot per logical element — every
         reader addresses these constants with ExtractBitField bit offsets and
         byte-blob copies (p277 CArrsInOArr). *)
      VAR nBytes := (n * eltPack + Target.Byte - 1) DIV Target.Byte;
          declT  := MSIRType.Translate (arrT);
      BEGIN
        IF declT # NIL AND MSIR.Kind (declT) = MSIR.TypeKind.FixedArray THEN
          nBytes := MAX (nBytes, MSIR.FixedArrayLen (declT));
        END;
        eltMsir := MSIR.TI (Target.Byte);
        elts := PackedConstBytes (p, n, eltPack, nBytes);
      END;
    ELSIF indexT # NIL AND ArrayType.EltsAreBitAddressed (arrT)
          AND BitAddressedDecl (arrT, p, elts) THEN
      (* elements addressed by bits, a byte or more each: the byte image *)
      eltMsir := MSIR.TI (Target.Byte);
    ELSE
      eltMsir := MSIRType.Translate (eltT);
      IF eltMsir = NIL THEN
        MSIRBuilder.Abandon ("ConstArray: unsupported element type");
        RETURN NIL;
      END;
      elts := NEW (REF ARRAY OF MSIR.Value, n);
      FOR i := 0 TO n - 1 DO
        elts[i] := ConstEltMSIR (ConstElt (p, i), eltMsir);
        IF elts[i] = NIL THEN RETURN NIL END;
      END;
      (* Open eltMsir, but the built elements are fixed arrays (see the NOTE
         above): use their concrete type for the outer array.  p081. *)
      IF MSIR.Kind (eltMsir) = MSIR.TypeKind.OpenArray AND n > 0
         AND MSIR.Kind (MSIR.ValueType (elts[0])) = MSIR.TypeKind.FixedArray THEN
        eltMsir := MSIR.ValueType (elts[0]);
      END;
      (* A multi-word set is one wide integer as a value but [N x i64] words
         as data (SetExpr.GenLiteralMSIR; Constant.DeclareGlobalMSIR does the
         same): use the literal's type, which also has M3's stride where the
         wide integer's alignment would pad it (i192). *)
      IF MSIR.Kind (eltMsir) = MSIR.TypeKind.IWide AND n > 0
         AND MSIR.Kind (MSIR.ValueType (elts[0])) = MSIR.TypeKind.FixedArray THEN
        eltMsir := MSIR.ValueType (elts[0]);
      END;
    END;
    IF elts = NIL THEN RETURN NIL END;
    IF n > 0 AND MSIR.Kind (eltMsir) = MSIR.TypeKind.FixedArray
       AND MSIR.Kind (MSIR.ValueType (elts[0])) = MSIR.TypeKind.Struct THEN
      (* Records laid out as bits whose images are structs of byte runs and
         pointers (RecordExpr.TryPackedRecordConstMSIR): the data has the
         images' type; its address has the declared one, bytes, as every
         reader expects. *)
      v := MSIR.RetypeValue (
             MSIRBuilder.ConstArrayGlobal (MSIR.ValueType (elts[0]), elts^),
             MSIR.TPtr (MSIRBuilder.TFixedArrayI (n, eltMsir)));
    ELSE
      v := MSIRBuilder.ConstArrayGlobal (eltMsir, elts^);
    END;
    IF constArrays = NIL THEN
      constArrays := NEW (REF ARRAY OF ConstArrayEntry, 16);
    ELSIF constArraysN = NUMBER (constArrays^) THEN
      VAR bigger := NEW (REF ARRAY OF ConstArrayEntry, 2 * constArraysN);
      BEGIN
        SUBARRAY (bigger^, 0, constArraysN) := constArrays^;
        constArrays := bigger;
      END;
    END;
    constArrays[constArraysN] := ConstArrayEntry {key, v};
    INC (constArraysN);
    RETURN v;
  END ConstArrayMSIR;


BEGIN
END ArrayExpr.
