(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: RecordExpr.i3                                         *)
(* Last Modified On Fri Jun 24 08:48:36 PDT 1994 By kalsow         *)

INTERFACE RecordExpr;
(* A record constructor. *) 

IMPORT M3ID, Type, Expr, M3CG;

PROCEDURE New (type: Type.T;  args: Expr.List): Expr.T;

PROCEDURE Is (e: Expr.T): BOOLEAN;
(* Purely syntactic. Will not look through a ConsExpr. *)

PROCEDURE Qualify (record: Expr.T;  id: M3ID.T;  VAR e: Expr.T): BOOLEAN;

PROCEDURE PackConstMSIR (e: Expr.T;  t: Type.T;  bitOff: INTEGER;
                         bytes: REF ARRAY OF INTEGER): BOOLEAN;
(* The image, as bits, of the constant e, a value of type t: OR it into
   bytes (one byte an element) from bit bitOff on.  e may be a record or
   array constructor, to any depth, or a scalar.  FALSE if e is not constant
   or has no image as bits (an address other than NIL).  For constants laid
   out as bytes because something in them is packed. *)

PROCEDURE CheckStaticRTErrEval
  (expr: Expr.T; VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT);
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when evaluated. *)

END RecordExpr.
