(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Constant.i3                                           *)
(* Last Modified On Tue Dec 20 14:57:43 PST 1994 By kalsow     *)
(*      Modified On Thu Dec 13 01:35:56 1990 By muller         *)

INTERFACE Constant;

IMPORT Expr, Decl, Value, MSIR;

TYPE
  T <: Value.T;

PROCEDURE ParseDecl (READONLY att: Decl.Attributes);

PROCEDURE Declare (name: TEXT;  value: Expr.T;  reserved: BOOLEAN): T;
(* Declare in the current scope. *)

PROCEDURE DeclareGlobal (name: TEXT;  valExpr: Expr.T;  reserved := FALSE): T;

PROCEDURE LoadLValue (t: Value.T): MSIR.Value;
(* MSIR: the address of the named constant t, where an lvalue is needed:
   an array constant's image, the constructor's own lvalue, or a temporary
   holding its value.  The counterpart of Variable.LoadLValue; master's
   CompileLV calls Load, which in M3CG pushes a structured constant's
   address.  t must be a Constant.T. *)

END Constant.
