(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: UserProc.m3                                           *)
(* Last Modified On Tue Jun 20 15:59:11 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 12:16:47 PDT 1995 By ericv      *)

MODULE UserProc;

IMPORT M3ID, CG, Type, Expr, ExprRep, ProcType, Formal;
IMPORT Procedure, NamedExpr, Variable, QualifyExpr, Value;
IMPORT CallExpr, ProcExpr, Marker, ErrType, Loophole, Host;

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

(* A nested procedure can be passed as an actual but not assigned (2.3.1),
   so in safe code only a formal of procedure type can hold a closure
   (Variable.HasClosure): a pointer to the CL_marker word, then the
   procedure and its static link.  A value or READONLY formal, and a VAR
   formal too, since a value formal holding a closure can be passed by
   VAR.  A call through such a formal tests for
   the marker (GenClosureCall); a call through any other expression -- a
   variable, a field, an element, a call's result -- is a plain indirect
   call; and assigning the formal tests it too, faulting if it is a
   closure.

   In UNSAFE code LOOPHOLE could carry a closure elsewhere.  A LOOPHOLE to
   a procedure type of an operand of a procedure type carries one as it
   is, so LOOPHOLE (p, P) and LOOPHOLE (LOOPHOLE (p, Q), P), with p such a
   formal, could each be a closure, and a call through one tests as a call
   through p does (#1835), and assigning one is checked as assigning p is.
   A LOOPHOLE to any other type of a closure has no meaning (a closure is an
   accident of cm3's implementation) and is refused at run time as
   assignment is (Loophole.Prep), so a LOOPHOLE of an operand of any other
   type -- LOOPHOLE (a, P) with a an ADDRESS -- cannot carry a closure made
   by Modula-3 code, and gets no test.  The parser keeps no parentheses, so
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
     the CL_marker word before calling. *)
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

(* EXPORTED: *)
PROCEDURE EmitClosureFault (v: CG.Val) =
  VAR ok := CG.Next_label ();
  BEGIN
    CG.If_closure (v, CG.No_label, ok, CG.Always);
    CG.Abort (CG.RuntimeError.NarrowFailed);
(* TODO^ I think we need another runtime error code for assigning a nested
         procedure. *)
    CG.Set_label (ok);
  END EmitClosureFault;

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
  END Initialize;

BEGIN
END UserProc.
