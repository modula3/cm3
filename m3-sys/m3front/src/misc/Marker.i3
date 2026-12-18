(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Marker.i3                                             *)
(* Last Modified On Wed Oct 25 11:39:40 PDT 1995 by ericv      *)
(*      Modified On Fri May 19 07:41:46 PDT 1995 by kalsow     *)
(*      Modified On Sat Jun 10 18:44:15 PDT 1989 by muller     *)

INTERFACE Marker;

IMPORT Type, Variable, MSIR;

PROCEDURE Pop ();

(* TRY-EXCEPT *)
PROCEDURE PushTry     (msirScope: MSIR.Scope := NIL);
PROCEDURE PushTryElse (msirElse: MSIR.Block := NIL;  msirScope: MSIR.Scope := NIL);
(* Check passes nothing; the MSIR walk passes the ELSE code, where an EXIT
   or RETURN in the protected body goes, and the EH scope of the protected
   body (as for PushTry and PushFinally). *)

(* TRY-FINALLY *)
PROCEDURE PushFinally (msirScope: MSIR.Scope := NIL);
(* LOCK-END *)
PROCEDURE PushLock ();

(* LOOP-EXIT *)
PROCEDURE PushExit (msirExit: MSIR.Block := NIL);
(* Check passes nothing; the MSIR walk passes the loop's exit block. *)
PROCEDURE ExitOK   (): BOOLEAN;

(* PROCEDURE-RETURN *)
PROCEDURE PushProcedure (t: Type.T;  v: Variable.T);
PROCEDURE ReturnVar     (VAR(*OUT*) t: Type.T;  VAR(*OUT*) v: Variable.T);
PROCEDURE ReturnOK      (): BOOLEAN;

(* code generation *)
PROCEDURE EmitExit ();
(* EXIT: to the innermost loop's exit block, or an enclosing TRY EXCEPT
   ELSE's ELSE code if nearer.  FINALLY and LOCK
   code on the way runs through the EH scopes (D26). *)
PROCEDURE EmitReturn (v: MSIR.Value);
(* RETURN, with v the result (NIL for none): to an enclosing TRY EXCEPT
   ELSE's ELSE code, which drops v, or out of the procedure. *)
PROCEDURE Reset ();

END Marker.
