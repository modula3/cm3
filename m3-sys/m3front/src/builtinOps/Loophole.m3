(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Loophole.m3                                           *)
(* Last Modified On Tue May  3 16:36:31 PDT 1994 By kalsow     *)
(*      Modified On Sat Dec  8 00:57:40 1990 By muller         *)

MODULE Loophole;

IMPORT CallExpr, Expr, ExprRep, Type, Procedure, LoopholeExpr;
IMPORT CaptureAnalysis;
IMPORT Int, Module, TypeExpr, Error, ProcType, UserProc, Value;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, M3CG;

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

PROCEDURE EmitClosureCheck (ce: CallExpr.T) =
  VAR arg: Expr.T;  v: MSIR.Value;
  BEGIN
    IF NOT RefusesClosure (ce, arg) THEN RETURN END;
    CASE UserProc.ClosureCheckKind (arg) OF
    | UserProc.ClosureCheck.Fail =>
        MSIRBuilder.EmitFault (ORD (M3CG.RuntimeError.NarrowFailed));
    | UserProc.ClosureCheck.Conditional =>
        (* The formal under any LOOPHOLEs to procedure types, which leave
           its bits as they are; loading it again has no effect. *)
        v := Expr.Compile (UserProc.ClosureSource (arg));
        MSIRBuilder.EmitClosureFault (v, ORD (M3CG.RuntimeError.NarrowFailed));
    | UserProc.ClosureCheck.None =>
    END;
  END EmitClosureCheck;

PROCEDURE NeedsAddress (ce: CallExpr.T) =
  BEGIN
    Expr.NeedsAddress (ce.args[0]);
  END NeedsAddress;

PROCEDURE LoopholeExprAlign (ce: CallExpr.T): Type.BitAlignT =
  BEGIN
    RETURN Expr.Alignment(ce.args[0]);
  END LoopholeExprAlign;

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

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  (* Check transforms ce.args[0] into a LoopholeExpr; delegate to it. *)
  BEGIN
    EmitClosureCheck (ce);
    RETURN Expr.Compile (ce.args[0]);
  END Compile;

PROCEDURE BitLoc (ce: CallExpr.T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN Expr.BitLoc (ce.args[0], loc);
  END BitLoc;

PROCEDURE CompileLV (ce: CallExpr.T;  VAR container: MSIR.Value): MSIR.Value =
  BEGIN
    RETURN Expr.HeapLValue (ce.args[0], container);
  END CompileLV;

(* LOOPHOLE reinterprets its operand where it lies, and as a designator is
   stored through: a nested procedure needs an up-level operand itself, not
   a copy of its value. *)
PROCEDURE Capture (ce: CallExpr.T;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.CaptureLV (ce.args[0], ca);
  END Capture;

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
                                 Compile,
                                 CompileLV,
                                 CallExpr.NoValue, (*fold*)
                                 CallExpr.NoBounds,
                                 IsWritable,
                                 IsDesignator,
                                 NoteWrites,
                                 LoopholeExprAlign,
                                 compilerBitLoc := BitLoc,
                                 capturer := Capture);
    Procedure.DefinePredefined ("LOOPHOLE", Z, TRUE);
  END Initialize;

BEGIN
END Loophole.
