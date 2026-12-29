(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIROutline -- moving FINALLY code into a procedure of its own.

   Finally moves the code of a TRY FINALLY's FINALLY clause (a FinallyCode
   scope, D26) out of its procedure p into a new procedure q, and leaves in
   its place a call of q followed by what the FINALLY code did when it
   finished.  MSIRToC does it on the SEH targets for FINALLY code that
   holds a TRY EXCEPT, whose __except may not be lexically inside the
   __finally (MSVC's C2702 on ARM64; MSIR-design O24 step 7o, Tony's
   decision of 2026-12-29), but the transformation is MSIR to MSIR and
   knows nothing of C or of a target.

   q is lambda-lifted as m3front lifts a nested procedure (D15): every value
   of p's that the FINALLY code uses is a parameter of q, by value; a
   variable is an alloca, so q gets its address and reads and writes p's
   variable itself.  The blocks of the FINALLY code, and the EH scopes in
   it, move into q unchanged, but for their uses of p's values and their
   ways out.

   Each way out of the FINALLY code is a code that q returns, and p
   continues from the code as the FINALLY code would have:
   - 0, the end of the FINALLY code (end_finally): p's end_finally resumes
     what entered the FINALLY code, as before;
   - a RETURN (ret_through_envelope v): q stores v in a slot of p's, whose
     address it is passed, and p returns the slot's value through its
     envelopes;
   - an EXIT, or any unwind_to a block outside the FINALLY code: q stores
     the branch's arguments, if any, in slots, and p unwinds to the target
     with them.
   q returns with ret_through_envelope when it leaves EH scopes of its own,
   so that their FINALLY code runs first, as before.  An exception leaves
   q as it left the FINALLY code.  If the FINALLY code has only one way
   out, q returns nothing and p continues it; if it has none at all, p's
   call is followed by unreachable. *)

INTERFACE MSIROutline;

IMPORT MSIR;

PROCEDURE Finally (m: MSIR.Module;  p: MSIR.Proc;  fc: MSIR.Scope): MSIR.Proc;
(* Move FinallyCode scope fc of p, with its blocks and the scopes in it,
   into a new procedure, added to m with internal linkage, and return it.
   fc stays in p, its owner's FINALLY code now a call of the new procedure
   and the continuation of each of its outcomes.  No value fc's blocks
   define may be used outside them, and no branch may enter them. *)

END MSIROutline.
