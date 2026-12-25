(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Loophole.i3                                           *)
(* Last Modified On Fri Jun 30 08:48:26 1989 By kalsow         *)

INTERFACE Loophole;

IMPORT Expr;

PROCEDURE Initialize ();

PROCEDURE Is (e: Expr.T): BOOLEAN;
(* TRUE iff e is a call LOOPHOLE (a, T). *)

END Loophole.
