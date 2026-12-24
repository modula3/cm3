(* Copyright (C) 2026, the Critical Mass Modula-3 contributors.       *)
(* See the file COPYRIGHT for a full description.                     *)

(* ex_seh: Modula-3 exceptions as Windows structured exceptions, in C
   (AMD64_NT and ARM64_NT with M3_EX_SEH; MSIR-design O24, decision 1 as
   amended 2026-12-24).  A raise is RaiseException (RTWinExc.M3Code, ...)
   with the activation's address (RTException.Raise, in RTExSeh.m3).
   MSIRToC lowers TRY EXCEPT to __try/__except, with Except as the filter,
   TRY FINALLY and LOCK to __try/__finally, and a RAISES check to a
   __try/__except around the procedure's body, with Raises as the filter
   and Blocked as the handler.  The filters run in the search phase, on the
   raiser's stack, before anything is unwound. *)

UNSAFE INTERFACE RTExSeh;

(* The C compiler's filter values, EXCPT.H's *)
CONST
  ContinueSearch = 0;   (* EXCEPTION_CONTINUE_SEARCH *)
  ExecuteHandler = 1;   (* EXCEPTION_EXECUTE_HANDLER *)

(* The filters raise nothing; "RAISES ANY" only spares them a RAISES
   check, which would be a filter of its own around a filter. *)

PROCEDURE Except (info, handles, act: ADDRESS): INTEGER RAISES ANY;
(* The filter of a TRY EXCEPT, "info" GetExceptionInformation()'s
   EXCEPTION_POINTERS.  "handles" is the TRY's exceptions, a list of uids
   ended by 0, or NIL for one with ELSE (or a TRY FINALLY lowered as a
   handler).  ExecuteHandler, with the activation copied to "act" (an
   RT0.RaiseActivation), if the exception is
   - a Modula-3 exception "handles" names or, with NIL, any;
   - a hardware fault RTWinExc.SysErrs lists, if "handles" names
     RuntimeError.E or is NIL: the fault becomes RuntimeError.E, its
     argument the fault's RuntimeError.T, its pc the fault's (O22's lazy
     rule: a fault is a Modula-3 exception only where a handler takes it).
   Else ContinueSearch: C++'s exceptions and other foreign ones, stack
   overflow, and a breakpoint or other fault, are never taken. *)

PROCEDURE Raises (info, raises, act: ADDRESS): INTEGER RAISES ANY;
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
