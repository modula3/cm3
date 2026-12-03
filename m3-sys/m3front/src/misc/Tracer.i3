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
             apply ();                         (* CG code-gen callback *)
             msir_apply () := NoOpMSIR;        (* MSIR code-gen callback, default no-op *)
           END;

PROCEDURE NoOpMSIR (self: T);
(* default no-op for msir_apply; exported so subclasses may re-use it *)

PROCEDURE Schedule (t: T);
(* schedule 't' to be called during the next 'EmitPending' *)

PROCEDURE Push (t: T);
PROCEDURE Pop (t: T);
(* delimits the region of code that's to be traced by 't'. *)

PROCEDURE EmitPending ();
(* generate all pending CG trace calls *)

PROCEDURE EmitPendingMSIR ();
(* generate all pending MSIR trace calls (mirrors EmitPending for the MSIR pass) *)

TYPE Saved = RECORD pending, stack: T := NIL END;

PROCEDURE Suspend (): Saved;
PROCEDURE Resume (READONLY s: Saved);
(* Suspend sets the pending and persistent traces aside, and Resume restores
   them.  The MSIR walk compiles a nested procedure's body in the middle of its
   enclosing procedure's, so it brackets that body with these: the enclosing
   procedure's traces belong to it and are not emitted into the nested one. *)

PROCEDURE SetAside (): T;
PROCEDURE Restore (saved: T);
(* SetAside returns the pending trace calls, which are then no longer
   pending; Restore makes them pending again, ahead of any scheduled
   since.  A nested procedure compiled inside its parent's initialization
   (inline_nested_procs) sets the parent's aside: emitting them there
   would trace them out of their declaration order. *)

PROCEDURE Reset ();

END Tracer.
