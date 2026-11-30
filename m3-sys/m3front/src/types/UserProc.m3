(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: UserProc.m3                                           *)
(* Last Modified On Tue Jun 20 15:59:11 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 12:16:47 PDT 1995 By ericv      *)

MODULE UserProc;

IMPORT M3ID, CG, Type, Expr, ExprRep, ProcType, Formal;
IMPORT Procedure, NamedExpr, Variable, QualifyExpr, Value;
IMPORT CallExpr, ProcExpr, Marker, ErrType;
IMPORT MSIR, MSIRBuilder, MSIRType, CaptureAnalysis;

(* Externally dispatched-to, using a field of Methods: *)
PROCEDURE TypeOf (ce: CallExpr.T): Type.T =
  VAR t: Type.T;  proc := ce.proc;
  BEGIN
    t := Expr.TypeOf (proc);
    IF (t = ErrType.T) THEN RETURN t; END;
    IF (t = NIL) THEN t := QualifyExpr.MethodType (proc) END;
    RETURN ProcType.Result (Type.Base (t));
  END TypeOf;

(* Externally dispatched-to, using a field of Methods: *)
PROCEDURE NeedsAddress (<*UNUSED*> ce: CallExpr.T) =
  BEGIN
    (* ya, my result is a structure that needs an address... *)
  END NeedsAddress;

(* Externally dispatched-to, using a field of Methods: *)
PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR t: Type.T;  formals: Value.T;
  BEGIN
    t := Expr.TypeOf (ce.proc);
    IF (t = NIL) THEN t := QualifyExpr.MethodType(ce.proc) END;
    t := Type.Base (t);
    formals := ProcType.Formals (t);
    IF Formal.CheckArgs (cs, ce.args, formals, ce.proc) THEN END;
    ce.type := ProcType.Result (t);
  END Check;

PROCEDURE InnerPrep (ce: CallExpr.T) =
  VAR
    proc         : Expr.T    := ce.proc;
    args         : Expr.List := ce.args;
    p_value      : Value.T;
    p_type       : Type.T;
    p_temp       : CG.Val;
    t_result     : Type.T;
    cg_result    : CG.Type;
    tmp_result   : CG.Var;
    lhs_result   : CG.Val := NIL;
    align_result : INTEGER;
    large_result : BOOLEAN := FALSE;
    formals, v   : Value.T;
    n            : INTEGER;
    result_info  : Type.Info;
    callConv     : CG.CallingConvention;
    handler      : CG.Label;
    handler_body : CG.Label;
    info         : CG.Var;
  BEGIN
    (* If this is a direct structure return, the LHS has already
     * been prepped and compiled -- save it.  *)
    IF ce.doDirectAssign THEN lhs_result := CG.Pop (); END;

    p_type := Expr.TypeOf (proc);
    IF (p_type = NIL) THEN p_type := QualifyExpr.MethodType (proc); END;
    p_type := Type.Base (p_type);

    (* grab the formals list *)
    formals := ProcType.Formals (p_type);
    callConv := ProcType.CallConv (p_type);

    (* prep the target *)
    IF NOT IsProcedureLiteral (proc, p_value) THEN
      Expr.Prep (proc);
      p_value := NIL;
    END;

    (* prep the actuals *)
    IF callConv.args_left_to_right THEN
      v := formals;  n := 0;
      WHILE (v # NIL) DO
        Formal.PrepArg (v, args[n]);
        v := v.next;  INC (n);
      END;
    ELSE
      (* use the runtime stack to reverse the list... *)
      PrepRightToLeft (formals, args, 0);
    END;

    (* get the result type and allocate the temp for return results *)
    t_result     := Type.CheckInfo (ProcType.Result (p_type), result_info);
    cg_result    := ProcType.CGResult (p_type);
    align_result := result_info.alignment;
    large_result := ProcType.LargeResult (t_result);
    IF large_result AND NOT ce.doDirectAssign THEN
      tmp_result := CG.Declare_temp (result_info.size, align_result,
                                     CG.Type.Struct, in_memory := TRUE);
    END;

    (* start the call *)
    IF (p_value # NIL) THEN
      Procedure.StartCall (p_value);
    ELSIF CouldBeClosure (proc) THEN
      Expr.Compile (proc);
      p_temp := CG.Pop_temp ();
      CG.Start_call_indirect (cg_result, callConv);
    ELSE
      Expr.Compile (proc);
      p_temp := CG.Pop ();
      CG.Start_call_indirect (cg_result, callConv);
    END;

    (* pass the arguments *)
    IF large_result AND
      (callConv.args_left_to_right = callConv.results_on_left) THEN
      GenResultArg (lhs_result, tmp_result, align_result);
    END;
    IF callConv.args_left_to_right THEN
      EVAL QualifyExpr.PassObject (proc);
      v := formals;  n := 0;
      WHILE (v # NIL) DO
        Formal.EmitArg (proc, v, args[n]);
        v := v.next;  INC (n);
      END;
    ELSE (* evaluate args right to left *)
      (* use the runtime stack to reverse the list... *)
      EmitRightToLeft (proc, formals, args, 0);
      EVAL QualifyExpr.PassObject (proc);
    END;
    IF large_result AND
      (callConv.args_left_to_right # callConv.results_on_left) THEN
      GenResultArg (lhs_result, tmp_result, align_result);
    END;

    (* generate the call *)
    IF (p_value # NIL) THEN
      ce.tmp := Procedure.EmitValueCall (p_value);
    ELSIF CouldBeClosure (proc) THEN
      ce.tmp := GenClosureCall (p_temp, cg_result, p_type, callConv);
      CG.Free (p_temp);
    ELSE
      CG.Push (p_temp);
      IF Marker.NextHandler(handler, handler_body, info) THEN
        CG.Invoke_indirect(cg_result, callConv, handler);
        Marker.Invoked();
      ELSE
        CG.Gen_Call_indirect (cg_result, callConv);
      END;
      ce.tmp := Marker.EmitExceptionTest (p_type, need_value := TRUE);
      CG.Free (p_temp);
    END;

    ce.align := align_result;
    IF (large_result) THEN
      <*ASSERT ce.tmp = NIL *>
      IF ce.doDirectAssign THEN
        ce.tmp := lhs_result;
      ELSE
        CG.Load_addr_of_temp (tmp_result, 0, align_result);
        ce.tmp := CG.Pop ();
      END;
    END;
  END InnerPrep;

(* Externally dispatched-to, using a field of Methods: *)
PROCEDURE Prep (ce: CallExpr.T) =
  BEGIN
    IF NOT ce.doDirectAssign
    THEN InnerPrep (ce)
 (* ELSE postpone InnerPrep until Compile, when LHS will have been pushed. *)
    END;
  END Prep;

(* Externally dispatched-to: *)
PROCEDURE Compile (ce: CallExpr.T) =
  BEGIN
    IF ce.doDirectAssign
    THEN (* InnerPrep was postponed until now. *)
      InnerPrep (ce)
    END;
    IF (ce.tmp # NIL) THEN
      CG.Push (ce.tmp);
      CG.Boost_addr_alignment (ce.align);
      CG.Free (ce.tmp);
      ce.tmp := NIL;
    END;
  END Compile;

PROCEDURE PrepRightToLeft (formal: Value.T;  args: Expr.List;  cnt: INTEGER) =
  BEGIN
    IF (formal # NIL) THEN
      PrepRightToLeft (formal.next, args, cnt+1);
      Formal.PrepArg (formal, args[cnt]);
    END;
  END PrepRightToLeft;

PROCEDURE EmitRightToLeft (proc: Expr.T;  formal: Value.T;
                           args: Expr.List;  cnt: INTEGER) =
  BEGIN
    IF (formal # NIL) THEN
      EmitRightToLeft (proc, formal.next, args, cnt+1);
      Formal.EmitArg (proc, formal, args[cnt]);
    END;
  END EmitRightToLeft;

PROCEDURE GenResultArg (lhs: CG.Val;  tmp: CG.Var;  align: CG.Alignment) =
  BEGIN
    IF (lhs # NIL)
      THEN CG.Push (lhs);
      ELSE CG.Load_addr_of (tmp, 0, align);
    END;
    CG.Pop_param (CG.Type.Addr);
  END GenResultArg;

PROCEDURE GenClosureCall (p_temp: CG.Val;  result: CG.Type;
                          sig: Type.T;  cc: CG.CallingConvention): CG.Val =
  VAR skip := CG.Next_label ();
      handler,handler_body : CG.Label;
      info : CG.Var;
      link : CG.Val;
  BEGIN
    (* The static link must be DEFINED on both paths.

       The indirect call below reads the static link unconditionally,
       but only the closure arm used to write it, so when the value was
       a top-level procedure the static link was read having never been
       written.  A back end that lowers a never-written local to an
       undefined value may then treat the two arms as interchangeable
       and fold away the closure test itself.  The C back end plus
       clang -O2 does exactly that: SimplifyCFG demotes the CL_marker
       comparison to llvm.assume, after which every suitably aligned
       non-NIL procedure value takes the closure path and is called
       through a word read out of its own instruction stream.

       For a top-level procedure the value is a don't-care, since the
       callee ignores it -- but "don't care" and "undefined" are not
       the same thing to an optimizer.

       Pop_static_link spills the stack top to a fresh temporary each
       time it is called, so it is not enough to call it twice: the
       second call allocates a second temp and the first store is dead.
       One temp is written on both arms and popped once after the
       join. *)
    CG.Load_nil ();
    link := CG.Pop_temp ();
    CG.If_closure (p_temp, CG.No_label, skip, CG.Maybe);
    CG.Push (p_temp);
    CG.Closure_frame ();
    CG.Store_temp (link);
    CG.Push (p_temp);
    CG.Closure_proc ();
    CG.Store_temp (p_temp);
    CG.Set_label (skip);
    CG.Push (link);
    CG.Pop_static_link ();
    CG.Free (link);
    CG.Push (p_temp);
    IF Marker.NextHandler(handler, handler_body, info) THEN
      CG.Invoke_indirect(result, cc, handler);
      Marker.Invoked();
    ELSE
      CG.Gen_Call_indirect (result, cc);
    END;
    RETURN Marker.EmitExceptionTest (sig, need_value := TRUE);
  END GenClosureCall;

PROCEDURE CouldBeClosure (proc: Expr.T): BOOLEAN =
  VAR name: M3ID.T;  value: Value.T;
  BEGIN
    RETURN (NamedExpr.Split (proc, name, value))
        AND (Value.ClassOf (value) = Value.Class.Var)
        AND (Variable.HasClosure (value));
  END CouldBeClosure;

(* EXPORTED: *)
PROCEDURE IsProcedureLiteral (e: Expr.T;  VAR proc: Value.T): BOOLEAN =
  VAR name: M3ID.T;  v: Value.T;  vc: Value.Class;
  BEGIN
    e := Expr.ConstValue (e);
    IF (e = NIL) THEN RETURN FALSE END;
    IF NOT (NamedExpr.Split (e, name, v)
            OR QualifyExpr.Split (e, v)
            OR ProcExpr.Split (e, v)) THEN RETURN FALSE END;
    vc := Value.ClassOf (v);
    IF (vc = Value.Class.Procedure)
      THEN  proc := Value.Base (v);  RETURN TRUE;
      ELSE  RETURN FALSE;
    END;

    (*******
    RETURN (NamedExpr.Split (e, name, proc)
              OR QualifyExpr.Split (e, proc)
              OR ProcExpr.Split (e, proc))
          AND (Value.ClassOf (proc) = Value.Class.Procedure);
    *******)
  END IsProcedureLiteral;

(* EXPORTED: *)
TYPE
  MethodArgs = QualifyExpr.ArgsMSIR OBJECT
    formals : Value.T;
    args    : Expr.List;
  OVERRIDES
    compile := CompileMethodArgs;
  END;

PROCEDURE NewMethodArgs (procType: Type.T;  args: Expr.List): MethodArgs =
  BEGIN
    RETURN NEW (MethodArgs, formals := ProcType.Formals (procType), args := args);
  END NewMethodArgs;

PROCEDURE CompileMethodArgs (self: MethodArgs): REF ARRAY OF MSIR.Value =
  (* The explicit actuals, passed by their formals' modes. *)
  VAR r := NEW (REF ARRAY OF MSIR.Value, NUMBER (self.args^));
      fv := self.formals;
  BEGIN
    FOR i := 0 TO LAST (r^) DO
      <* ASSERT fv # NIL *>
      r[i] := Formal.EmitArgMSIR (fv, self.args[i]);
      IF r[i] = NIL THEN RETURN NIL END;
      fv := fv.next;
    END;
    RETURN r;
  END CompileMethodArgs;

PROCEDURE CompileMSIR (p: CallExpr.T): MSIR.Value =
  (* MSIR handler for user procedure calls — direct, virtual, and nested.
     Dispatched through methods.compileMSIR by CallExpr.CompileMSIR. *)
  VAR
    v:          Value.T;
    procType    : Type.T;
    msirCallee: MSIR.Proc;
    argVals:    REF ARRAY OF MSIR.Value;
    n:          INTEGER;
    argVal:     MSIR.Value;
    isNested:   BOOLEAN;
  BEGIN
    (* Expr.TypeOf returns NIL for method expressions (obj.method cannot be
       used as a first-class value).  Fall back to QualifyExpr.MethodType. *)
    VAR t := Expr.TypeOf (p.proc); BEGIN
      IF t = NIL THEN t := QualifyExpr.MethodType (p.proc) END;
      procType := Type.Base (t);
    END;
    IF NOT IsProcedureLiteral(p.proc, v) THEN
      (* Method call, obj.m(...) or T.m(...): QualifyExpr owns the receiver
         and the dispatch. *)
      VAR res: MSIR.Value;  margs := NewMethodArgs (procType, p.args);
      BEGIN
        IF QualifyExpr.CompileMethodCallMSIR (p.proc, margs,
                                              ProcType.Result (procType), res)
        THEN
          IF res = NIL THEN RETURN NIL END;
          RETURN MSIRBuilder.WidenCallResult (res, ProcType.Result (procType));
        END;
      END;
      (* Indirect call through a procedure-typed variable or expression.  The
         result comes back by value (native large-result ABI); EmitClosureCall
         handles the closure-vs-plain-pointer dispatch. *)
      VAR
        fnVal   : MSIR.Value;
        rtype   : MSIR.T;
        iArgVals: REF ARRAY OF MSIR.Value;
        procResult := ProcType.Result(procType);
      BEGIN
        fnVal := Expr.CompileMSIR(p.proc);
        IF fnVal = NIL THEN RETURN NIL END;
        n := NUMBER(p.args^);
        iArgVals := NEW(REF ARRAY OF MSIR.Value, n);
        VAR fv := ProcType.Formals(procType); BEGIN
          FOR i := 0 TO n - 1 DO
            <* ASSERT fv # NIL *>
            argVal := Formal.EmitArgMSIR(fv, p.args[i], p.proc);
            fv := fv.next;
            IF argVal = NIL THEN RETURN NIL END;
            iArgVals[i] := argVal;
          END;
        END;
        rtype := MSIRType.TranslateResult(procResult);
        RETURN MSIRBuilder.WidenCallResult(
          MSIRBuilder.EmitClosureCall("", fnVal, rtype, iArgVals^,
                                        MSIRBuilder.CallConvOf(procType)),
          procResult);
      END;
    END;
    Procedure.NoteUsedMSIR (v);  (* as Compile's StartCall *)
    msirCallee := MSIRBuilder.LookupOrCreateProc(v, procType);
    IF msirCallee = NIL THEN RETURN NIL END;
    isNested := Procedure.IsNested(v);
    n       := NUMBER(p.args^);
    argVals := NEW(REF ARRAY OF MSIR.Value, n);
    VAR fv := ProcType.Formals(procType);
    BEGIN
      FOR i := 0 TO n - 1 DO
        <* ASSERT fv # NIL *>
        argVal := Formal.EmitArgMSIR(fv, p.args[i], p.proc);
        fv := fv.next;
        IF argVal = NIL THEN RETURN NIL END;
        argVals[i] := argVal;
      END;
    END;
    (* Result returned by value (native large-result ABI). *)
    VAR callResult : MSIR.Value;
    BEGIN
      IF isNested THEN
        callResult := MSIRBuilder.EmitNestedCall("", msirCallee,
                                                 Procedure.Captures (v), argVals^);
      ELSE
        callResult := MSIRBuilder.EmitCall("", msirCallee, argVals^);
      END;
      RETURN MSIRBuilder.WidenCallResult(callResult, ProcType.Result(procType));
    END;
  END CompileMSIR;

PROCEDURE LValueMSIR (p: CallExpr.T;  <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
  (* Return the address of the call result so it can be passed READONLY by-ref. *)
  VAR
    v         : Value.T;
    procType  : Type.T;
    msirCallee: MSIR.Proc;
    argVals   : REF ARRAY OF MSIR.Value;
    n         : INTEGER;
    argVal    : MSIR.Value;
  BEGIN
    VAR t := Expr.TypeOf(p.proc); BEGIN
      IF t = NIL THEN t := QualifyExpr.MethodType(p.proc) END;
      procType := Type.Base(t);
    END;
    IF NOT IsProcedureLiteral(p.proc, v) OR Procedure.IsNested(v) THEN
      (* Method, indirect or nested call: compile it as a value (arguments by
         their formals' modes; a nested callee gets its captures, as in
         CompileMSIR) and spill the result to a fresh alloca. *)
      VAR
        resultMsirT := MSIRType.Translate (ProcType.Result (procType));
        callVal     : MSIR.Value;
        slot        : MSIR.Value;
      BEGIN
        IF resultMsirT = NIL THEN
          MSIRBuilder.Abandon ("call lvalue: result type not translatable");
          RETURN NIL;
        END;
        callVal := CompileMSIR (p);
        IF callVal = NIL THEN RETURN NIL END;
        slot := MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", resultMsirT);
        MSIR.BuildStore (MSIRBuilder.CurrentBlock (), callVal, slot);
        RETURN slot;
      END;
    END;
    Procedure.NoteUsedMSIR (v);  (* as Compile's StartCall *)
    msirCallee := MSIRBuilder.LookupOrCreateProc(v, procType);
    IF msirCallee = NIL THEN RETURN NIL END;
    n := NUMBER(p.args^);
    argVals := NEW(REF ARRAY OF MSIR.Value, n);
    VAR fv := ProcType.Formals(procType);
    BEGIN
      FOR i := 0 TO n - 1 DO
        <* ASSERT fv # NIL *>
        argVal := Formal.EmitArgMSIR(fv, p.args[i], p.proc);
        fv := fv.next;
        IF argVal = NIL THEN RETURN NIL END;
        argVals[i] := argVal;
      END;
    END;
    VAR procResult    := ProcType.Result(procType);
        isLargeResult := FALSE (* native by-value large results — see MSIRBuilder.BeginProc *);
        resultMsirT   : MSIR.T;
    BEGIN
      resultMsirT := MSIRType.Translate(procResult);
      IF resultMsirT = NIL THEN
        MSIRBuilder.Abandon("proc lvalue: result type not translatable");
        RETURN NIL;
      END;
      IF isLargeResult THEN
        (* Hidden-ptr convention: alloca slot, prepend as arg, call, return slot. *)
        VAR actualArgs := NEW(REF ARRAY OF MSIR.Value, 1 + n);
            resultSlot := MSIR.BuildAlloca(MSIRBuilder.CurrentBlock(), "", resultMsirT);
        BEGIN
          actualArgs[0] := resultSlot;
          FOR i := 0 TO n - 1 DO actualArgs[1 + i] := argVals[i] END;
          EVAL MSIRBuilder.EmitCall("", msirCallee, actualArgs^);
          RETURN resultSlot;
        END;
      ELSE
        (* Small result: call, alloca temp, store, return temp address. *)
        VAR callResult := MSIRBuilder.EmitCall("", msirCallee, argVals^);
            tmpSlot    : MSIR.Value;
        BEGIN
          IF callResult = NIL THEN RETURN NIL END;
          tmpSlot := MSIR.BuildAlloca(MSIRBuilder.CurrentBlock(), "", resultMsirT);
          MSIR.BuildStore(MSIRBuilder.CurrentBlock(), callResult, tmpSlot);
          RETURN tmpSlot;
        END;
      END;
    END;
  END LValueMSIR;

PROCEDURE Capture (ce: CallExpr.T;  ca: CaptureAnalysis.T) =
  (* Capture proc and call arguments using formal parameter modes. *)
  VAR
    procType := Expr.TypeOf (ce.proc);
    formal   : Value.T;
    finfo    : Formal.Info;
  BEGIN
    (* a method call's formals, as Check finds them *)
    IF procType = NIL THEN procType := QualifyExpr.MethodType (ce.proc) END;
    procType := Type.Base (procType);
    (* A procedure named as the callee is called directly, and its captures
       are added below.  Anything else is a value: a variable, a method, or
       a nested procedure whose closure this procedure builds. *)
    VAR lit: Value.T;
    BEGIN
      IF NOT IsProcedureLiteral (ce.proc, lit) THEN Expr.Capture (ce.proc, ca) END;
    END;
    formal := ProcType.Formals(procType);
    FOR i := 0 TO LAST(ce.args^) DO
      IF formal # NIL THEN
        Formal.Split(formal, finfo);
        formal := formal.next;
      ELSE
        finfo.mode := Formal.Mode.mVALUE;  (* extra args beyond formal list *)
      END;
      IF finfo.mode = Formal.Mode.mVAR THEN
        Expr.CaptureLV(ce.args[i], ca);
      ELSE
        Expr.Capture(ce.args[i], ca);
      END;
    END;
    (* Transitively add sibling nested-proc captures so the caller can forward
       outer-scope vars the callee needs.  Example: P0_0 calls Dump0 which needs
       P0.LVisitNo; adding Dump0's captures to P0_0's set ensures P0 passes
       LVisitNo to P0_0 (via an extra capture param) and P0_0 forwards it to Dump0.
       Uses the captures (Procedure.Captures) set by the first pre-registration round;
       fires on the second round where that data is already available.
       IMPORTANT: skip module-scope globals (v.global = TRUE).  Those are always
       accessible via LookupVar/LookupVarAddr through globalMap without lambda-lifting.
       Adding them as value captures would shadow the globalMap lookup and break
       LookupVarAddr for callers that need the write address (e.g. VAR params). *)
    VAR calleeV: Value.T;
    BEGIN
      IF IsProcedureLiteral(ce.proc, calleeV) AND Procedure.IsNested(calleeV) THEN
        VAR siblCaps := Procedure.Captures (calleeV);
        BEGIN
          IF siblCaps # NIL THEN
            FOR i := 0 TO NUMBER(siblCaps^) - 1 DO
              VAR sv := siblCaps[i].var;
                  svType: Type.T;  svGlobal, svIndirect, svTraced: BOOLEAN;
              BEGIN
                Variable.Split(sv, svType, svGlobal, svIndirect, svTraced);
                IF NOT svGlobal THEN
                  CaptureAnalysis.Note(ca, sv, siblCaps[i].written);
                END;
              END;
            END;
          END;
        END;
      END;
    END;
  END Capture;

PROCEDURE Initialize () =
  BEGIN
    Methods := CallExpr.NewMethodList (0, 99999, FALSE, TRUE, TRUE, NIL,
                                 TypeOf,
                                 TypeOf,
                                 NeedsAddress,
                                 Check,
                                 Prep,
                                 Compile,
                                 CallExpr.NoLValue,
                                 CallExpr.NoLValue,
                                 CallExpr.PrepNoBranch,
                                 CallExpr.NoBranch,
                                 CallExpr.NoValue,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    CallExpr.SetMethodMSIR      (Methods, CompileMSIR);
    CallExpr.SetMethodLValueMSIR(Methods, LValueMSIR);
    CallExpr.SetMethodCapture   (Methods, Capture);
  END Initialize;

BEGIN
END UserProc.
