(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: UserProc.m3                                           *)
(* Last Modified On Tue Jun 20 15:59:11 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 12:16:47 PDT 1995 By ericv      *)

MODULE UserProc;

IMPORT M3ID, Type, Expr, ExprRep, ProcType, Formal;
IMPORT Procedure, NamedExpr, Variable, QualifyExpr, Value;
IMPORT CallExpr, ProcExpr, ErrType, Loophole, Host;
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
    RETURN NEW (MethodArgs, formals := ProcType.Formals (procType), args := args,
                modes := MSIRType.ArgModes (ProcType.Formals (procType),
                                               NUMBER (args^)));
  END NewMethodArgs;

PROCEDURE CompileMethodArgs (self: MethodArgs): REF ARRAY OF MSIR.Value =
  (* The explicit actuals, passed by their formals' modes. *)
  VAR r := NEW (REF ARRAY OF MSIR.Value, NUMBER (self.args^));
      fv := self.formals;
  BEGIN
    FOR i := 0 TO LAST (r^) DO
      <* ASSERT fv # NIL *>
      r[i] := Formal.EmitArg (fv, self.args[i]);
      IF r[i] = NIL THEN RETURN NIL END;
      fv := fv.next;
    END;
    RETURN r;
  END CompileMethodArgs;

PROCEDURE Compile (p: CallExpr.T): MSIR.Value =
  (* MSIR handler for user procedure calls — direct, virtual, and nested.
     Dispatched through methods.compiler by CallExpr.Compile. *)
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
        IF QualifyExpr.CompileMethodCall (p.proc, margs,
                                              ProcType.Result (procType), res)
        THEN
          IF res = NIL THEN RETURN NIL END;
          RETURN MSIRBuilder.WidenCallResult (
                   res, MSIRType.ComputeType (ProcType.Result (procType)));
        END;
      END;
      (* Indirect call through a procedure-typed variable or expression.
         Only a formal of procedure type can hold a closure (a nested
         procedure passed as an actual), or in UNSAFE code a LOOPHOLE of one
         to a procedure type, so only a call through one of those needs
         EmitClosureCall's closure test, as on master (CouldBeClosure,
         GenClosureCall).  Any other value, a constant (NIL included), a
         variable, a field or an element, is a plain procedure pointer. *)
      VAR
        fnVal   : MSIR.Value;
        rtype   : MSIR.T;
        iArgVals: REF ARRAY OF MSIR.Value;
        procResult := ProcType.Result(procType);
      BEGIN
        fnVal := Expr.Compile(p.proc);
        IF fnVal = NIL THEN RETURN NIL END;
        n := NUMBER(p.args^);
        iArgVals := NEW(REF ARRAY OF MSIR.Value, n);
        VAR fv := ProcType.Formals(procType); BEGIN
          FOR i := 0 TO n - 1 DO
            <* ASSERT fv # NIL *>
            argVal := Formal.EmitArg(fv, p.args[i], p.proc);
            fv := fv.next;
            IF argVal = NIL THEN RETURN NIL END;
            iArgVals[i] := argVal;
          END;
        END;
        rtype := MSIRType.TranslateResult(procResult);
        IF CouldBeClosure (p.proc) THEN
          RETURN MSIRBuilder.WidenCallResult(
            MSIRBuilder.EmitClosureCall("", fnVal, rtype, iArgVals^,
                                          MSIRType.CallConv(procType),
                                          MSIRType.ArgModes(ProcType.Formals(procType), n)),
            MSIRType.ComputeType(procResult));
        ELSE
          RETURN MSIRBuilder.WidenCallResult(
            MSIRBuilder.EmitCallIndirect("", fnVal, rtype, iArgVals^,
                                           MSIRType.CallConv(procType),
                                           MSIRType.ArgModes(ProcType.Formals(procType), n)),
            MSIRType.ComputeType(procResult));
        END;
      END;
    END;
    msirCallee := Procedure.CGName (v);
    IF msirCallee = NIL THEN RETURN NIL END;
    isNested := Procedure.IsNested(v);
    n       := NUMBER(p.args^);
    argVals := NEW(REF ARRAY OF MSIR.Value, n);
    VAR fv := ProcType.Formals(procType);
    BEGIN
      FOR i := 0 TO n - 1 DO
        <* ASSERT fv # NIL *>
        argVal := Formal.EmitArg(fv, p.args[i], p.proc);
        fv := fv.next;
        IF argVal = NIL THEN RETURN NIL END;
        argVals[i] := argVal;
      END;
    END;
    VAR callResult : MSIR.Value;
    BEGIN
      IF isNested THEN
        callResult := MSIRBuilder.EmitNestedCall("", msirCallee,
                                                 Procedure.CapturesMSIR (v), argVals^);
      ELSE
        callResult := MSIRBuilder.EmitCall("", msirCallee, argVals^);
      END;
      RETURN MSIRBuilder.WidenCallResult(
               callResult, MSIRType.ComputeType(ProcType.Result(procType)));
    END;
  END Compile;

(* A nested procedure can be passed as an actual but not assigned (2.3.1),
   so in safe code only a formal of procedure type can hold a closure
   (Variable.HasClosure): a record of a marker word, the procedure and its
   static link, whose address the value holds encoded as
   Target.Closure_encoding says (O18).  A value or READONLY formal, and a VAR
   formal too, since a value formal holding a closure can be passed by
   VAR.  A call through such a formal tests for
   a closure (EmitClosureCall, as master's GenClosureCall); a call
   through any other expression -- a variable, a field, an element, a
   call's result -- is a plain indirect call; and assigning the formal
   tests it too, faulting if it is a closure.

   In UNSAFE code LOOPHOLE could carry a closure elsewhere.  A LOOPHOLE to
   a procedure type of an operand of a procedure type carries one as it
   is, so LOOPHOLE (p, P) and LOOPHOLE (LOOPHOLE (p, Q), P), with p such a
   formal, could each be a closure, and a call through one tests as a call
   through p does (#1835), and assigning one is checked as assigning p is.
   A LOOPHOLE to any other type of a closure has no meaning (a closure is an
   accident of cm3's implementation) and is refused at run time as
   assignment is (Loophole.Compile), so a LOOPHOLE of an operand of any
   other type -- LOOPHOLE (a, P) with a an ADDRESS -- cannot carry a
   closure made by Modula-3 code, and gets no test.  The parser keeps no parentheses, so
   (LOOPHOLE (p, P)) (i) is the same expression. *)

PROCEDURE IsProc (t: Type.T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND ProcType.Is (Type.Base (t));
  END IsProc;

(* EXPORTED: *)
PROCEDURE ClosureSource (e: Expr.T): Expr.T =
  VAR arg: Expr.T;
  BEGIN
    WHILE Loophole.Split (e, arg)
      AND IsProc (Expr.TypeOf (e)) AND IsProc (Expr.TypeOf (arg)) DO
      e := arg;
    END;
    RETURN e;
  END ClosureSource;

PROCEDURE CouldBeClosure (proc: Expr.T): BOOLEAN =
  (* TRUE if proc could hold a closure: a call through it must test for
     one before calling. *)
  VAR name: M3ID.T;  value: Value.T;
  BEGIN
    proc := ClosureSource (proc);
    RETURN (NamedExpr.Split (proc, name, value))
        AND (Value.ClassOf (value) = Value.Class.Var)
        AND (Variable.HasClosure (value));
  END CouldBeClosure;

(* EXPORTED: *)
PROCEDURE IsNestedConstant (e: Expr.T;  VAR proc: Value.T): BOOLEAN =
  VAR name: M3ID.T;
  BEGIN
    e := ClosureSource (e);
    IF NOT (NamedExpr.Split (e, name, proc)
            OR QualifyExpr.Split (e, proc)
            OR ProcExpr.Split (e, proc)) THEN
      RETURN FALSE;
    END;
    proc := Value.Base (proc);
    RETURN (Value.ClassOf (proc) = Value.Class.Procedure)
       AND Procedure.IsNested (proc);
  END IsNestedConstant;

(* EXPORTED: *)
PROCEDURE ClosureCheckKind (e: Expr.T): ClosureCheck =
  VAR proc: Value.T;
  BEGIN
    IF NOT Host.doNarrowChk THEN RETURN ClosureCheck.None END;
    IF IsNestedConstant (e, proc) THEN RETURN ClosureCheck.Fail END;
    IF CouldBeClosure (e) THEN RETURN ClosureCheck.Conditional END;
    RETURN ClosureCheck.None;
  END ClosureCheckKind;

PROCEDURE CompileLV (p: CallExpr.T;  <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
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
         Compile) and spill the result to a fresh alloca. *)
      VAR
        resultMsirT := MSIRType.Translate (ProcType.Result (procType));
        callVal     : MSIR.Value;
        slot        : MSIR.Value;
      BEGIN
        IF resultMsirT = NIL THEN
          MSIRBuilder.Abandon ("call lvalue: result type not translatable");
          RETURN NIL;
        END;
        callVal := Compile (p);
        IF callVal = NIL THEN RETURN NIL END;
        (* a large result is already in a temporary of the call's own *)
        slot := MSIRBuilder.CallResultAddr (callVal);
        IF slot # NIL THEN RETURN slot END;
        slot := MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", resultMsirT);
        MSIR.BuildStore (MSIRBuilder.CurrentBlock (), callVal, slot);
        RETURN slot;
      END;
    END;
    msirCallee := Procedure.CGName (v);
    IF msirCallee = NIL THEN RETURN NIL END;
    n := NUMBER(p.args^);
    argVals := NEW(REF ARRAY OF MSIR.Value, n);
    VAR fv := ProcType.Formals(procType);
    BEGIN
      FOR i := 0 TO n - 1 DO
        <* ASSERT fv # NIL *>
        argVal := Formal.EmitArg(fv, p.args[i], p.proc);
        fv := fv.next;
        IF argVal = NIL THEN RETURN NIL END;
        argVals[i] := argVal;
      END;
    END;
    VAR resultMsirT := MSIRType.Translate(ProcType.Result(procType));
        callResult  : MSIR.Value;
        tmpSlot     : MSIR.Value;
    BEGIN
      IF resultMsirT = NIL THEN
        MSIRBuilder.Abandon("proc lvalue: result type not translatable");
        RETURN NIL;
      END;
      (* Call, then the address of the result: a large one is already in a
         temporary of the call's own; any other is stored to one. *)
      callResult := MSIRBuilder.EmitCall("", msirCallee, argVals^);
      IF callResult = NIL THEN RETURN NIL END;
      tmpSlot := MSIRBuilder.CallResultAddr(callResult);
      IF tmpSlot # NIL THEN RETURN tmpSlot END;
      tmpSlot := MSIR.BuildAlloca(MSIRBuilder.CurrentBlock(), "", resultMsirT);
      MSIR.BuildStore(MSIRBuilder.CurrentBlock(), callResult, tmpSlot);
      RETURN tmpSlot;
    END;
  END CompileLV;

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
    (* A nested procedure called directly needs its captures, which this
       procedure passes on (Procedure.CaptureCallee). *)
    VAR calleeV: Value.T;
    BEGIN
      IF IsProcedureLiteral (ce.proc, calleeV) THEN
        Procedure.CaptureCallee (calleeV, ca);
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
                                 Compile,
                                 CompileLV,
                                 CallExpr.NoValue,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable, (* noteWriter *)
                                 capturer := Capture);
  END Initialize;

BEGIN
END UserProc.
