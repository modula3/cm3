(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Loophole.m3                                           *)
(* Last Modified On Tue May  3 16:36:31 PDT 1994 By kalsow     *)
(*      Modified On Sat Dec  8 00:57:40 1990 By muller         *)

MODULE Loophole;

IMPORT CallExpr, Expr, ExprRep, Type, Procedure, LoopholeExpr;
IMPORT Int, Module, TypeExpr, Error, ProcType, UserProc, Value, CG;

VAR Z: CallExpr.MethodList;

PROCEDURE TypeOf (ce: CallExpr.T): Type.T =
  VAR t: Type.T := Int.T;
  BEGIN
    IF TypeExpr.Split (ce.args[1], t) THEN (*ok*) END;
    RETURN t;
  END TypeOf;

PROCEDURE RepTypeOf (ce: CallExpr.T): Type.T =
  VAR t: Type.T := Int.T;
  BEGIN
    IF TypeExpr.Split (ce.args[1], t) THEN (*ok*) END;
    RETURN LoopholeExpr.RepType (ce.args[0], t);
  END RepTypeOf;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR t: Type.T;
  BEGIN
    IF NOT TypeExpr.Split (ce.args[1], t) THEN
      Error.Msg ("LOOPHOLE: second argument must be a type");
      t := Int.T;
    END;
    ce.args[0] := LoopholeExpr.New (ce.args[0], t);
    IF Module.IsSafe () THEN Error.Msg ("LOOPHOLE: unsafe operation") END;
    Expr.TypeCheck (ce.args[0], cs);
    ce.type := t;
    ce.repType := LoopholeExpr.RepType (ce.args[0], t);
    CheckClosure (ce);
  END Check;

(* A closure (a nested procedure passed as an actual) may be passed on, but
   neither assigned nor kept (2.3.1).  The language gives a LOOPHOLE of one
   to a type that is not a procedure type no meaning, and cm3's closures
   are an accident of its implementation, so such a LOOPHOLE is a checked
   runtime error, as assignment of one is: of a nested procedure, a static
   warning and an unconditional fault; of a value that could hold a closure
   (UserProc.ClosureCheckKind), a test of it.  A LOOPHOLE to a procedure
   type carries a closure as it is (UserProc.ClosureSource). *)

PROCEDURE RefusesClosure (ce: CallExpr.T;  VAR arg: Expr.T): BOOLEAN =
  (* TRUE iff ce takes arg, of a procedure type, to a type that is not
     one. *)
  VAR t: Type.T;
  BEGIN
    arg := LoopholeExpr.Operand (ce.args[0]);
    t := Expr.TypeOf (arg);
    RETURN (t # NIL) AND ProcType.Is (Type.Base (t))
       AND (ce.type # NIL) AND NOT ProcType.Is (Type.Base (ce.type));
  END RefusesClosure;

PROCEDURE CheckClosure (ce: CallExpr.T) =
  VAR arg: Expr.T;  proc: Value.T;
  BEGIN
    IF RefusesClosure (ce, arg) AND UserProc.IsNestedConstant (arg, proc) THEN
      Error.WarnID (2, Value.CName (proc),
        "Nested procedure not LOOPHOLEable to a non-procedure type"
        & " at runtime (2.3.1).");
    END;
  END CheckClosure;

PROCEDURE PrepClosureCheck (ce: CallExpr.T) =
  (* PRE: the CG stack is empty. *)
  VAR arg: Expr.T;  v: CG.Val;
  BEGIN
    IF NOT RefusesClosure (ce, arg) THEN RETURN END;
    CASE UserProc.ClosureCheckKind (arg) OF
    | UserProc.ClosureCheck.Fail =>
        CG.Abort (CG.RuntimeError.NarrowFailed);
    | UserProc.ClosureCheck.Conditional =>
        (* The formal under any LOOPHOLEs to procedure types, which leave
           its bits as they are; loading it again has no effect. *)
        arg := UserProc.ClosureSource (arg);
        Expr.Prep (arg);
        Expr.Compile (arg);
        v := CG.Pop ();
        UserProc.EmitClosureFault (v);
        CG.Free (v);
    | UserProc.ClosureCheck.None =>
    END;
  END PrepClosureCheck;

PROCEDURE NeedsAddress (ce: CallExpr.T) =
  BEGIN
    Expr.NeedsAddress (ce.args[0]);
  END NeedsAddress;

PROCEDURE LoopholeExprAlign (ce: CallExpr.T): Type.BitAlignT =
  BEGIN
    RETURN Expr.Alignment(ce.args[0]);
  END LoopholeExprAlign;

PROCEDURE Prep (ce: CallExpr.T) =
  BEGIN
    PrepClosureCheck (ce);
    Expr.Prep (ce.args[0]);
  END Prep;

PROCEDURE Compile (ce: CallExpr.T) =
  BEGIN
    Expr.Compile (ce.args[0]);
  END Compile;

PROCEDURE PrepLV (ce: CallExpr.T; traced: BOOLEAN) =
  BEGIN
    Expr.PrepLValue (ce.args[0], traced);
  END PrepLV;

PROCEDURE CompileLV (ce: CallExpr.T; traced: BOOLEAN) =
  BEGIN
    Expr.CompileLValue (ce.args[0], traced);
  END CompileLV;

PROCEDURE IsWritable (ce: CallExpr.T;  lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsWritable (ce.args[0], lhs);
  END IsWritable;

PROCEDURE IsDesignator (ce: CallExpr.T;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsDesignator (ce.args[0]);
  END IsDesignator;

PROCEDURE NoteWrites (ce: CallExpr.T) =
  BEGIN
    Expr.NoteWrite (ce.args[0]);
  END NoteWrites;

PROCEDURE Split (e: Expr.T;  VAR arg: Expr.T): BOOLEAN =
  BEGIN
    IF (Z = NIL) OR NOT CallExpr.IsCallOn (e, Z) THEN RETURN FALSE END;
    arg := LoopholeExpr.Operand (NARROW (e, CallExpr.T).args[0]);
    RETURN TRUE;
  END Split;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (2, 2, TRUE, FALSE, TRUE, NIL,
                                 TypeOf,
                                 RepTypeOf,
                                 NeedsAddress,
                                 Check,
                                 Prep,
                                 Compile,
                                 PrepLV,
                                 CompileLV,
                                 CallExpr.PrepNoBranch,
                                 CallExpr.NoBranch,
                                 CallExpr.NoValue, (*fold*)
                                 CallExpr.NoBounds,
                                 IsWritable,
                                 IsDesignator,
                                 NoteWrites,
                                 LoopholeExprAlign);
    Procedure.DefinePredefined ("LOOPHOLE", Z, TRUE);
  END Initialize;

BEGIN
END Loophole.
