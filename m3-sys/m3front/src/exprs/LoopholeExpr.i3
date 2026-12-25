(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: LoopholeExpr.i3                                           *)
(* Last Modified On Thu Apr 30 13:24:03 PDT 1992 By kalsow     *)

INTERFACE LoopholeExpr;

IMPORT Expr, Type;

PROCEDURE New (a: Expr.T;  t: Type.T): Expr.T;

PROCEDURE Operand (e: Expr.T): Expr.T;
(* a, if e is New (a, t); otherwise e itself. *)

PROCEDURE RepType (a: Expr.T;  t: Type.T): Type.T;
(* The representation type of LOOPHOLE (a, t), a either the argument or
   the LOOPHOLE expression New made of it.  Of a designator held in fewer
   bits than t less its BITS FOR (a packed field or element), it is t
   itself, and the designator's bits are loaded and stored as t; otherwise
   it is t less its BITS FOR, as it is too until a is checked. *)

END LoopholeExpr.
