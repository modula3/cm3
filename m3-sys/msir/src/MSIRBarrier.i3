(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRBarrier -- which reads of a traced reference need no read barrier
   (MSIR-design O26).

   The front end gives every read of a traced reference that may need the
   read barrier one (gc.load), judging the expression by itself.  Resolve
   finds those that need none for what the code around them does, before
   MSIRRuntime.Expand writes the barriers:

   - A slot read before, that nothing the procedure does may have changed
     since: the reference read then is used again.  It needs no second
     barrier because the procedure holds it.  A flip cleans every page that
     a thread's stack or registers refer to before the thread goes on, so a
     reference that is held never comes to refer to a gray object.  (It is
     the reference that must be used again: reading the slot again and
     leaving out the barrier would not do, for nothing holds what another
     thread may have stored there since.)  Another thread's store may be
     missed, as the memory model lets any ordinary read miss it: a lock, a
     wait or an atomic operation is a call or an atomic instruction, and
     nothing read before one is used after it.

   - A reference that is only compared, or tested for NIL: the barrier is
     for reaching the object. *)

INTERFACE MSIRBarrier;

IMPORT MSIR;

PROCEDURE Resolve (m: MSIR.Module);
(* Before MSIRNil.Resolve, which judges by the accesses that are left. *)

TYPE Counts = RECORD loads, reused, compared, checks := 0 END;
VAR counts: Counts;
(* What Resolve has done so far: the gc.loads it saw, those it replaced by an
   earlier one's value, those it made plain loads, and the NIL checks it
   removed, of a reference already used to reach its object. *)

END MSIRBarrier.
