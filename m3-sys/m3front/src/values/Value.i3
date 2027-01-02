(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Value.i3                                              *)
(* Last modified on Tue Feb 28 17:00:17 PST 1995 by kalsow     *)
(*      modified on Fri Dec  7 05:12:46 1990 by muller         *)

INTERFACE Value;

IMPORT M3, M3ID, MSIR;

TYPE
  T = M3.Value;
  CheckState = M3.CheckState;

TYPE
  Class = {Expr, Var, Type, Exception, Procedure,
           Module, Field, Method, Formal, Error};

PROCEDURE TypeCheck (t: T;  VAR cs: CheckState);

PROCEDURE TypeOf (t: T): M3.Type;
(* returns the (semantic) type of 't' *)

PROCEDURE RepTypeOf (t: T): M3.Type;
(* returns the representation type of 't' *)

PROCEDURE SetGlobals (t: T);
(* assign offsets to any needed global data. *)

PROCEDURE Load (t: T): MSIR.Value;
(* generate code to load 't'; MSIR has no evaluation stack, so the value
   is returned *)

PROCEDURE LoadLValue (t: T;  VAR container: MSIR.Value): MSIR.Value;
(* The address of 't': a variable's, that of a constant's copy in the unit's
   data, or that of a temporary that holds the value of anything else.  It is
   a byte address: NIL for a WITH alias of a packed field or element, which
   Expr.BitLoc reaches.  container is the heap object that a WITH alias over a
   heap designator keeps, so that a store through it dirties the object, and
   otherwise NIL.  No read barrier is added: the expression decides it.

   Master has only Variable.LoadLValue, as its Load pushes the address of a
   structured constant; and that may give a location with a bit position. *)

PROCEDURE Capture (t: T;  ca: M3.CaptureSet;  written: BOOLEAN);
(* MSIR: note in ca (a CaptureAnalysis.T) what a procedure that names 't'
   from an enclosing procedure captures; written if it assigns 't'. *)

PROCEDURE CaptureInit (t: T;  ca: M3.CaptureSet);
(* MSIR: note in ca what the initializer of the declaration 't' reads. *)

PROCEDURE Declare (t: T);
(* generate the C declaration for t *)

PROCEDURE ConstInit (t: T);
(* generate the static initializations needed by 't' *)

PROCEDURE NeedsInit (t: T): BOOLEAN;
(* returns TRUE if 't' needs runtime code to be initialized *)

PROCEDURE LangInit (t: T);
(* The language-required initialization of t, if Declare and ConstInit did
   none (lang_init); a no-op by default. *)

PROCEDURE UserInit (t: T);
(* The user-specified initialization of t (user_init); a no-op by
   default. *)


PROCEDURE ClassOf          (t: T): Class;
PROCEDURE IsExternal       (t: T): BOOLEAN;
PROCEDURE IsImported       (t: T): BOOLEAN;
PROCEDURE IsWritable       (t: T;  traced: BOOLEAN): BOOLEAN;
PROCEDURE ToExpr           (t: T): M3.Expr;
PROCEDURE ToType           (t: T): M3.Type;
PROCEDURE Base             (t: T): T;
PROCEDURE CName            (t: T): M3ID.T;
PROCEDURE GlobalName       (t: T;  dots := TRUE; with_module := TRUE): TEXT;
PROCEDURE IllegalRecursion (t: T);

PROCEDURE AddFPTag   (t: T;  VAR x: M3.FPInfo): CARDINAL;
PROCEDURE AddFPEdges (t: T;  VAR x: M3.FPInfo;  n: CARDINAL): CARDINAL;

PROCEDURE Reset ();

PROCEDURE SetModule (t: T): T;
(* sets the current module's list of values to 't' and
   returns the previouse module's value list.  This routine
   is only called when the "current" module changes. *)

PROCEDURE Reuse (t: T);
(* prepares the values on list 't' for reuse in another
   compilation ==> reset a bunch of flags *)

END Value.
