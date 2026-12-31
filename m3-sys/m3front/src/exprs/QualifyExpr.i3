(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: QualifyExpr.i3                                        *)
(* Last Modified On Fri Jun 24 08:57:39 PDT 1994 By kalsow     *)
(*      Modified On Sat Aug 18 01:13:38 1990 By muller         *)

INTERFACE QualifyExpr;

IMPORT M3ID, Expr, Value, Type;

PROCEDURE New (a: Expr.T;  id: M3ID.T): Expr.T;

PROCEDURE Split (e: Expr.T; VAR v: Value.T): BOOLEAN;

PROCEDURE SplitQID (e: Expr.T; VAR module, item: M3ID.T): BOOLEAN;

PROCEDURE PassObject (e: Expr.T): BOOLEAN;

PROCEDURE MethodType (e: Expr.T): Type.T;

PROCEDURE Container (fields: Value.T;  align, first, end: INTEGER;
                     offset: INTEGER;  type: Type.T): INTEGER;
(* The widest containers (CG.Limit_addr_alignment) for the packed field or
   element of the given type, at bit offset of storage aligned to align bits,
   that are in the storage's bits first to end - 1 and have none of an
   unpacked field.  The offsets of the fields, a list, are from first. *)

END QualifyExpr.
