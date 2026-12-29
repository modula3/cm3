INTERFACE Child;

(* Each case dereferences NIL, which is a checked runtime error (2.6.3) that
   ends the process, so each runs in a process of its own: this program,
   called with the names of the version and the case. *)

TYPE Proc = PROCEDURE ();

PROCEDURE Case (version, name: TEXT;  p: Proc);
(* In the parent, run the case in a child and print what came of it:
   "reported", "late" (after Passed was called) or "MISSED".  In the child,
   call p if it is the one asked for. *)

PROCEDURE Passed ();
(* Called by a case once it is past the dereference. *)

END Child.
