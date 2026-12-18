(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Tracer.i3                                             *)
(* Last Modified On Tue Jun 28 09:56:36 PDT 1994 by kalsow     *)
(*      Modified On Tue Jan 19 10:54:35 PST 1993 by mjordan    *)

INTERFACE Tracer;

TYPE T = BRANDED "Tracer.T" OBJECT next: T
           METHODS
             apply () := NoOp;                 (* MSIR code-gen callback, default no-op *)
           END;

PROCEDURE NoOp (self: T);
(* default no-op for apply; exported so subclasses may re-use it *)

PROCEDURE Schedule (t: T);
(* schedule 't' to be called during the next 'EmitPending' *)

PROCEDURE Push (t: T);
PROCEDURE Pop (t: T);
(* delimits the region of code that's to be traced by 't'. *)

PROCEDURE EmitPending ();
(* generate all pending trace calls *)

TYPE Saved = RECORD pending, stack: T := NIL END;

PROCEDURE Suspend (): Saved;
PROCEDURE Resume (READONLY s: Saved);
(* Suspend sets the pending and persistent traces aside, and Resume restores
   them.  A nested procedure compiled inside its parent's initialization
   (inline_nested_procs) is compiled in the middle of the parent's body, so
   Procedure.GenBody brackets it with these: the parent's traces belong to
   the parent, in their declaration order, and are not emitted into the
   nested procedure. *)

PROCEDURE Reset ();

END Tracer.
