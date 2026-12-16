(* MSIREH -- lowering of EH scopes (D26) to the C++ EH form MSIRToLLVM emits.

   Rewrites a procedure whose blocks carry EH scopes into one with no scopes,
   in which exceptions flow through invoke / landingpad / resume and calls of
   the runtime's re-raise hook, as m3front built them before D26:
   - a call in a protected block becomes an invoke unwinding to its scope's
     landing pad;
   - an Except scope's landing pad, and the RAISES check's, catch every
     Modula-3 exception (_M3Exc), so phase 1 of the Itanium search stops in
     this frame;
   - a Finally scope's (TRY FINALLY, LOCK) is a cleanup, which phase 1
     passes over, so that an exception nothing handles is reported at the
     RAISE before any FINALLY or LOCK clause runs (#1637, 2.3.7); but a
     catch, as an Except scope's, when the exception is caught in the same
     frame anyway;
   - a catching pad only peeks at the M3 activation
     (__cxa_get_exception_ptr); a handler claims the exception with
     __cxa_begin_catch on entry and releases it with __cxa_end_catch on every
     way out;
   - an unmatched exception is re-raised by RTHooks.ResumeRaiseEx, invoked
     to the enclosing landing pad in the same frame (resume would skip it),
     or called when there is none;
   - FINALLY code runs from a selector: each way into it stores a code, and
     end_finally dispatches on it to continue the exit, return the saved
     value, or continue the exception: a cleanup's goes on to the enclosing
     cleanup in the frame or resumes, a catch's re-raises the saved
     activation.

   The output contains invoke, landingpad, extractvalue and resume, which
   only this pass may produce (MSIRVerifier rejects them in front-end MSIR). *)

INTERFACE MSIREH;

IMPORT MSIR;

PROCEDURE LowerProc (m: MSIR.Module;  p: MSIR.Proc);
PROCEDURE LowerModule (m: MSIR.Module);

END MSIREH.
