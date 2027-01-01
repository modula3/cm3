(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIREHPlan -- planning a procedure's EH scopes (D26) for the back ends
   that lower them to control flow and frames themselves (MSIRToM3CG, and
   MSIRToC, MSIR-design O24), as against MSIREH's invoke/landingpad form
   for MSIRToLLVM.  Back-end neutral: which scopes are protected, whose
   handler code a scope is, which Finally scope an exit enters first, every
   outcome each Finally scope's end_finally must continue (its selector
   codes), and the class of an ex_frame frame.

   Leaving a protected scope needs code only for a Finally scope: the exit
   records its outcome in the scope's selector and runs its FINALLY code,
   whose end_finally continues the outcome: Sel_Exc re-raises the saved
   activation, Sel_Return returns the saved value, and FirstTarget + k goes
   on to the scope's k-th target. *)

INTERFACE MSIREHPlan;

IMPORT MSIR, RefSeq, M3RT;

CONST
  Sel_Exc     = 1;
  Sel_Return  = 2;
  FirstTarget = 3;              (* + k: the k-th distinct unwind_to target *)

TYPE
  Exits = REF RECORD
    targets : RefSeq.T := NIL;  (* Finally: MSIR.Block per code *)
    returns := FALSE;           (* Finally: a RETURN passes it *)
  END;
  T = REF ARRAY OF Exits;       (* per scope, by MSIR.ScopeIndex *)

PROCEDURE Plan (p: MSIR.Proc): T;
(* The outcomes of p's Finally scopes, before anything is emitted. *)

PROCEDURE TargetCode (x: Exits;  target: MSIR.Block): INTEGER;
(* The selector code that continues to target from a Finally scope with
   exits x, adding it if it is new. *)

PROCEDURE IsProtected (s: MSIR.Scope): BOOLEAN;
(* An Except or Finally scope. *)

PROCEDURE HasPad (s: MSIR.Scope): BOOLEAN;
(* Under ex_frame: does an exception in protected scope s come back to the
   procedure, by longjmp?  Not if the runtime runs its FINALLY code itself
   (MSIR.ScopeCleanup) or releases its mutex (MSIR.ScopeMutex). *)

PROCEDURE HandlerOwner (s: MSIR.Scope): MSIR.Scope;
(* The protected scope whose handler or FINALLY code s is in, the nearest
   if several enclose s: an Except scope for handler code, a Finally scope
   for FINALLY code; NIL if neither encloses s.  handler.activation reads
   its activation. *)

PROCEDURE Depth (s: MSIR.Scope): INTEGER;
(* The number of scopes from s out, s included. *)

PROCEDURE FirstFinally (from: MSIR.Scope;  target: MSIR.Block;
                        isReturn: BOOLEAN): MSIR.Scope;
(* The Finally scope that leaving 'from' for target (or returning) enters
   first, or NIL if the exit leaves no Finally scope. *)

PROCEDURE FrameClass (s: MSIR.Scope): M3RT.HandlerClass;
(* The class of protected scope s's ex_frame frame: Cleanup, Lock (these
   have no pad), Finally, ExceptElse (it has an ELSE handler), or Except (it handles the exceptions its
   handler list names). *)

END MSIREHPlan.
