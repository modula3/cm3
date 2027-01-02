(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Inc.m3                                                *)
(* Last Modified On Tue May 23 15:31:58 PDT 1995 By kalsow     *)
(*      Modified On Tue Apr  2 03:47:06 1991 By muller         *)

MODULE Inc;

IMPORT CallExpr, Expr, Procedure, Dec;
IMPORT MSIR;
IMPORT CaptureAnalysis;

VAR Z: CallExpr.MethodList;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  BEGIN
    Dec.DoCheck ("INC", ce, cs);
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  BEGIN
    RETURN Dec.Update (ce, dec := FALSE);
  END Compile;

PROCEDURE Capture (ce: CallExpr.T;  ca: CaptureAnalysis.T) =
  (* INC writes its first argument; any increment expression is a read. *)
  BEGIN
    Expr.CaptureLV (ce.args[0], ca);
    FOR i := 1 TO LAST (ce.args^) DO Expr.Capture (ce.args[i], ca) END;
  END Capture;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (1, 2, FALSE, FALSE, TRUE, NIL,
                                 NIL, NIL,
                                 CallExpr.NotAddressable,
                                 Check,
                                 Compile,
                                 NIL,
                                 CallExpr.NoValue,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable, (* noteWriter *)
                                 capturer := Capture);
    Procedure.DefinePredefined ("INC", Z, TRUE);
  END Initialize;

BEGIN
END Inc.
