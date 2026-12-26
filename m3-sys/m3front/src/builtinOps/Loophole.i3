(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Loophole.i3                                           *)
(* Last Modified On Fri Jun 30 08:48:26 1989 By kalsow         *)

INTERFACE Loophole;

IMPORT Expr;

PROCEDURE Initialize ();

PROCEDURE Split (e: Expr.T;  VAR arg: Expr.T): BOOLEAN;
(* TRUE iff e is a call LOOPHOLE (arg, T), as opposed to the name
   LOOPHOLE; then arg is its operand. *)

END Loophole.
