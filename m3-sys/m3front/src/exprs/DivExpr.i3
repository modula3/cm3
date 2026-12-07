(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: DivExpr.i3                                            *)
(* Last Modified On Thu Dec 15 13:46:12 PST 1994 By kalsow     *)

INTERFACE DivExpr;

IMPORT CG, Expr, MSIR;

PROCEDURE New (a, b: Expr.T): Expr.T;

PROCEDURE MayOverflow (a, b: Expr.T;  t: CG.Type): BOOLEAN;
(* TRUE if t is INTEGER's or LONGINT's stack type and a DIV b or a MOD b
   could be FIRST (t) DIV -1 or FIRST (t) MOD -1, judging by the bounds of
   a and b.  Hardware and C division trap or are undefined there. *)

PROCEDURE CompileWrappedMSIR (a, b: MSIR.Value;  div: BOOLEAN): MSIR.Value;
(* CompileWrapped's counterpart for the MSIR front end: a DIV b or a MOD b,
   with FIRST DIV -1 wrapping around and FIRST MOD -1 = 0, no trap. *)

END DivExpr.
