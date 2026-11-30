(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Loophole.m3                                           *)
(* Last Modified On Tue May  3 16:36:31 PDT 1994 By kalsow     *)
(*      Modified On Sat Dec  8 00:57:40 1990 By muller         *)

MODULE Loophole;

IMPORT CallExpr, Expr, ExprRep, Type, Procedure, LoopholeExpr;
IMPORT CaptureAnalysis;
IMPORT Int, Module, TypeExpr, Error;
IMPORT MSIR, MSIRBitLoc;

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
    RETURN Type.StripPacked (t);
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
  END Check;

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

PROCEDURE CompileMSIR (ce: CallExpr.T): MSIR.Value =
  (* Check transforms ce.args[0] into a LoopholeExpr; delegate to it. *)
  BEGIN
    RETURN Expr.CompileMSIR (ce.args[0]);
  END CompileMSIR;

PROCEDURE BitLocMSIR (ce: CallExpr.T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN Expr.BitLocMSIR (ce.args[0], loc);
  END BitLocMSIR;

PROCEDURE LValueMSIR (ce: CallExpr.T;  VAR container: MSIR.Value): MSIR.Value =
  BEGIN
    RETURN Expr.HeapLValueMSIR (ce.args[0], container);
  END LValueMSIR;

(* LOOPHOLE reinterprets its operand where it lies, and as a designator is
   stored through: a nested procedure needs an up-level operand itself, not
   a copy of its value. *)
PROCEDURE Capture (ce: CallExpr.T;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.CaptureLV (ce.args[0], ca);
  END Capture;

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
    CallExpr.SetMethodMSIR      (Z, CompileMSIR);
    CallExpr.SetMethodLValueMSIR(Z, LValueMSIR);
    CallExpr.SetMethodBitLocMSIR(Z, BitLocMSIR);
    CallExpr.SetMethodCapture   (Z, Capture);
    Procedure.DefinePredefined ("LOOPHOLE", Z, TRUE);
  END Initialize;

BEGIN
END Loophole.
