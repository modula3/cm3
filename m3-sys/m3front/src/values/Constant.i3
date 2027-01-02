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
(* The address of the named constant t, where one is needed (to subscript it,
   or to pass it READONLY): an array constant's image, the constructor's own
   address, or a temporary holding its value.  Nothing may be stored there.
   Named as Variable.LoadLValue.  Master has no such procedure: its CompileLV
   calls Load, which pushes a structured constant's address, while here Load
   gives the value itself.  t must be a Constant.T. *)

END Constant.
