(* Copyright (C) 2026, the Critical Mass Modula-3 contributors.       *)
(* See the file COPYRIGHT for a full description.                     *)

(* ex_seh: Modula-3 exceptions as Windows structured exceptions (AMD64_NT
   with M3_EX_SEH).  A raise is RaiseException (RTWinExc.M3Code, ...) with
   the activation's address (RTException.Raise, in RTExSeh.m3).  The
   filters run in the search phase, on the raiser's stack, before anything
   is unwound, and copy the activation into the handler's frame.

   The C back end (M3C) keeps the front end's ex_stack lowering: each TRY
   EXCEPT, TRY FINALLY, LOCK and RAISES check is a __try whose __except
   filter is Except (info, M3CAny, act), which takes every Modula-3
   exception; the handler code then tests the exception and re-raises one
   it does not handle, as under ex_stack.  "act" is a buffer of ActWords
   words in the handler's frame.  M3C's filters cannot tell which
   exceptions their TRY handles (a TRY with ELSE gives its landing pad the
   enclosing TRYs' exceptions), so they cannot take a hardware fault
   lazily, only where a handler wants it: by default they take none, and
   a fault is reported where it happens, as under ex_stack and on every
   other target; with @M3sehfaults they take every one, as RuntimeError.E,
   so that a fault in any protected region (TRY, FINALLY, LOCK, a RAISES
   check) becomes a Modula-3 exception there.

   Raises and Blocked serve a lowering that keeps FINALLY and LOCK as
   __finally and checks a RAISES clause in the filter (MSIRToC's, on the
   msir branch's msirc-seh), so that its units can link with this
   runtime. *)

UNSAFE INTERFACE RTExSeh;

(* The C compiler's filter values, EXCPT.H's *)
CONST
  ContinueSearch = 0;   (* EXCEPTION_CONTINUE_SEARCH *)
  ExecuteHandler = 1;   (* EXCEPTION_EXECUTE_HANDLER *)

CONST
  M3CAny = 1;
  (* As Except's "handles": M3C's filter, any Modula-3 exception, and a
     hardware fault only under @M3sehfaults. *)

  ActWords = 9;
  (* The size, in words, of the activation buffer M3C declares for each
     __except (M3C.RaiseActivationWords): BYTESIZE (RT0.RaiseActivation),
     which the module body checks. *)

(* The filters raise nothing: a filter that raised would raise from the
   search phase, over the raiser's frames. *)

PROCEDURE Except (info, handles, act: ADDRESS): INTEGER;
(* The filter of a TRY EXCEPT, "info" GetExceptionInformation()'s
   EXCEPTION_POINTERS.  "handles" is the TRY's exceptions, a list of uids
   ended by 0, or NIL for any (a TRY with ELSE or a FINALLY lowered as a
   handler), or M3CAny (above).  ExecuteHandler, with the activation copied to "act" (an
   RT0.RaiseActivation), if the exception is
   - a Modula-3 exception "handles" names or, with NIL, any;
   - a hardware fault RTWinExc.SysErrs lists, if "handles" names
     RuntimeError.E or is NIL: the fault becomes RuntimeError.E, its
     argument the fault's RuntimeError.T, its pc the fault's (the lazy
     rule: a fault is a Modula-3 exception only where a handler takes it).
   Else ContinueSearch: C++'s exceptions and other foreign ones, stack
   overflow, and a breakpoint or other fault, are never taken. *)

PROCEDURE Raises (info, raises, act: ADDRESS): INTEGER;
(* The filter of a procedure's RAISES check, "raises" its RAISES list (a
   list of uids ended by 0, or NIL for RAISES {}).  ExecuteHandler, with
   the activation copied to "act", for a Modula-3 exception the clause does
   not let out (neither <*IMPLICIT*> nor listed); else ContinueSearch.
   The exception then unwinds to the procedure's boundary, its FINALLYs
   running, and Blocked reports it there, as RTExFrame reports it. *)

PROCEDURE Blocked (act: ADDRESS) RAISES ANY;
(* The handler of a RAISES check: invoke the backstop for the activation at
   "act", as blocked by a RAISES clause. *)

END RTExSeh.
