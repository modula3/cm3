(* Copyright 1996-2000, Critical Mass, Inc.   All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

UNSAFE MODULE RTSignal;

IMPORT RTIO, RTMachInfo, RTError, RTProcess, RuntimeError, RTSignalC;
IMPORT WinBase, WinBaseTypes, WinCon, WinDef, WinNT, ThreadContext, Thread, RTThread;

TYPE
  RTE = RuntimeError.T;

VAR
  old_filter: WinBase.PTOP_LEVEL_EXCEPTION_FILTER := NIL;

CONST CxxException = 16_E06D7363;  (* Visual C++'s code for a throw *)

(* Stack the exception filter and the runtime error report it makes can use
   after a thread's stack overflows (ReserveOverflowStack). *)
CONST OverflowStack = 64 * 1024;

PROCEDURE ReserveOverflowStack () =
  VAR size: WinBaseTypes.UINT32 := OverflowStack;
  BEGIN
    EVAL WinBase.SetThreadStackGuarantee (ADR (size));
  END ReserveOverflowStack;

PROCEDURE InstallHandlers () =
  BEGIN
    ReserveOverflowStack ();  (* for the main thread *)
    old_filter := WinBase.SetUnhandledExceptionFilter (RuntimeFilter);
    RTProcess.RegisterInterruptSetup (InstallInterruptHandler,
                                      RestoreInterruptHandler);
  END InstallHandlers;

PROCEDURE RestoreHandlers () =
  BEGIN
    EVAL WinBase.SetUnhandledExceptionFilter (old_filter);
  END RestoreHandlers;

<*WINAPI*>
PROCEDURE RuntimeFilter (info: WinNT.PEXCEPTION_POINTERS): WinDef.LONG =
  VAR
    desc := info.ExceptionRecord;
    err  := desc.ExceptionCode;
    pc   := LOOPHOLE (desc.ExceptionAddress, INTEGER);
    ctxt := LOOPHOLE (info.ContextRecord, ThreadContext.PCONTEXT);
    reported := FALSE;
  BEGIN

    (* CONTROL_C_EXIT is not expected here. This is historical code. *)

    IF (err = WinBase.CONTROL_C_EXIT) THEN
      VAR h := RTProcess.OnInterrupt (NIL); BEGIN
        IF (h # NIL) THEN
          EVAL RTProcess.OnInterrupt (h); (* reinstall the handler *)
          h (); (* invoke the user's CTL-C handler *)
          RETURN -1; (* == EXCEPTION_CONTINUE_EXECUTION in EXCPT.H *)
        END;
      END;
    END;

    IF (err = CxxException) THEN
      (* A C++ exception: with C++ exception handling (ex_stack) a
         Modula-3 exception that nothing handled.  It is no system error
         to convert, and raising from here cannot unwind out of the filter.
         The filter RTExStack installed before this one reports it. *)
      IF (old_filter # NIL) THEN RETURN old_filter (info) END;
      RETURN 0; (* == EXCEPTION_CONTINUE_SEARCH in EXCPT.H *)
    END;

    IF (err = WinBase.EXCEPTION_STACK_OVERFLOW) THEN
      (* Report it here rather than as an M3 exception: the stack is maybe? gone,
         and with C++ exception handling (ex_stack) a raise cannot unwind
         out of this filter.  The stack ReserveOverflowStack keeps is what
         the report runs on.  Then let Windows end the process. *)
      RTError.ReportPC (pc, "A thread stack overflowed.");
      RETURN 0; (* == EXCEPTION_CONTINUE_SEARCH in EXCPT.H *)
    END;

    (* Formerly: try converting the system exception into an M3 exception *)
    (* Future: Handle this with lower-to-SEH or _set_se_translator per below, or asis. *)

    (* look for a known error and report it *)

    FOR i := FIRST (SysErrs) TO LAST (SysErrs) DO
      IF NOT reported AND SysErrs[i].err = err THEN
        RTError.ReportPC (pc, SysErrs[i].msg);
        reported := TRUE;
      END;
    END;

    (* otherwise report a mysterious error *)

    IF NOT reported THEN
      RTIO.PutText ("exception: 0x");
      RTIO.PutHex (err);
      RTIO.PutText ("\n");
      RTIO.Flush ();
      RTError.ReportPC (pc, RuntimeError.Tag (RTE.Unknown));
    END;

    (* dump stack *)

    RTThread.SuspendOthers ();

    IF RTSignalC.Arch() = RTSignalC.i386() THEN
      RTMachInfo.DumpStack (LOOPHOLE (pc, ADDRESS),
                            LOOPHOLE (ctxt.Ebp, ADDRESS));
    END;

    RTThread.ResumeOthers ();

    IF old_filter # NIL THEN RETURN old_filter (info) END;

    RETURN 0; (* == EXCEPTION_CONTINUE_SEARCH in EXCPT.H *)
  END RuntimeFilter;

(* RuntimeFilter used to convert Windows structured exceptions
* to typed catchable Modula-3 exceptions.
*
* Using this mapping.
*
* This is somewhat valid, somewhat invalid.
*
* - It is a nice seeming programming model. At least we used to think so.
* - Running code after access violation is risky.
* - It is not easily portable to Unix. Modula-3 does not try.
* - Signal handling there is largely error, cleanup, exit.
* - I suggest rely more on atexit.
* - It is not all portable, i.e. ARM64 hardware usually does not have floating point traps.
*   And divide by zero is special cased by the compiler.
*   And integer overflow is missing, probably should be special cased.
* - Doing this in the toplevel handler seems wrong.
*   It breaks the scoping and interoperation with C and C++.
*   That is, if you have a mix of C++ and Modula-3, each possibly
*   wanting to handle these, the one lowest in the stack should handle it,
*   not Modula-3 requiring it get to the top of the stack before getting a chance.
* - The way Modula-3 x86 injected the exception possibly corrupted stack,
*   by a random overrwrite, that, I do not know, would it ever return?
* - I do not think CONTROL_C_EXIT ever gets here.
* - I think the right way to attempt to do this involves _set_se_translator.
* - And compiling /EHa.
* - And possibly a signficantly different lowering of Modula-3 exceptions.
* - Allocating heap in exception throw is a bad idea. Throw by value.
* - What if the problem is heap corruption? (This strikes at: Running code after access violation is risky.)
* - Modula-3's current ex_stack lowering of catch, examine, and rethrow
*   if not handled seems extra bad, but I am not sure.
*   I mean, the way _set_se_translator works, if you have a throw within
*   the filter, or you fall out of the filter. The throw gives C++
*   a chance to do type-based matching. For Modula-3 to always catch, seems bad.
* - Heck, since this attempt to "productize SEH" is necessarily Windows specific,
*   maybe it really begs for an SEH-specific lowering in the first place?
* - Then we would have a very custom Windows SEH filter that handles this translation?
*   Of course, everything SEH is Windows specific.
* - This seems very plausible.
* - And all of this motivates to throw away the entire historical RuntimeFilter.
* - The repeated catch/rethrow of the ex_stack lowering means all this happened too late.
*   Those frames are gone and cannot catch these errors even if they wanted to.
*   _set_se_translator will probably fix that, as would a better lowering.
*   Well, actually, that is probably false. The catch blocks would not have
*   matched the type, and we are in the initial filter pass.
*
* The mapping is left for a future use with SEH-lowering or _set_se_translator.
* SEH lowering seems like the best option, by far.
* _set_se_translator manages one process global and bridges SEH and C++, assuming
* reasonably idiomatic C++.
* I question this model. I think one should have been able to at compile/link time
* associate a translator with functions en-masses, but not require every function
* to share one process global. And from that point of view, Modula-3 injecting
* the translation into the lowering makes sense. Leave the translator for C++.
* Attach ours statically. That way, sorta, we do not require -EHa, though the
* requirement makes sense, though use of __try/__except/__finally will imply
* it locally anyway.
*
* Keeping RuntimeFilter just to print "A thread stack overflowed."
* does not seem worthwhile. Consider using _set_se_translator instead, overkill it also is,
* or nothing, or a toplevel handler in main (ignoring the Modula-3 only in dll scenario),
* or RunMainBody, InitRuntime, etc.
*
*)

TYPE XX = RECORD err: INTEGER;  msg: TEXT;  rte: RTE;  END;
CONST SysErrs = ARRAY OF XX {
  XX{WinBase.EXCEPTION_ACCESS_VIOLATION,
     "Illegal memory access",                 RTE.BadMemoryReference},
  XX{WinBase.EXCEPTION_ARRAY_BOUNDS_EXCEEDED,
     "Array bounds violation",                RTE.SubscriptOutOfRange },
  XX{WinBase.EXCEPTION_FLT_DENORMAL_OPERAND,
     "Denormalized floating-point operand",   RTE.FloatInvalid},
  XX{WinBase.EXCEPTION_FLT_DIVIDE_BY_ZERO,
     "Floating-point divide by zero",         RTE.FloatDivideByZero},
  XX{WinBase.EXCEPTION_FLT_INEXACT_RESULT,
     "Inexact floating-point result",         RTE.FloatInexact},
  XX{WinBase.EXCEPTION_FLT_INVALID_OPERATION,
     "Invalid floating-point operation",      RTE.SystemError},
  XX{WinBase.EXCEPTION_FLT_OVERFLOW,
     "Floating-point overflow",               RTE.FloatOverflow},
  XX{WinBase.EXCEPTION_FLT_STACK_CHECK,
     "Floating-point stack check",            RTE.SystemError},
  XX{WinBase.EXCEPTION_FLT_UNDERFLOW,
     "Floating-point underflow",              RTE.FloatUnderflow},
  XX{WinBase.EXCEPTION_INT_DIVIDE_BY_ZERO,
     "Integer divide by zero",                RTE.IntegerDivideByZero},
  XX{WinBase.EXCEPTION_INT_OVERFLOW,
     "Integer overflow",                      RTE.IntegerOverflow},
  XX{WinBase.EXCEPTION_PRIV_INSTRUCTION,
     "Privileged instruction attempted",      RTE.PrivilegedInstruction},
  XX{WinBase.CONTROL_C_EXIT,
     "Control-C interrupt",                   RTE.SystemError }
  };

(*----------------------------------------------- Control C handling ---*)

TYPE
  CtlCClosure = Thread.Closure OBJECT OVERRIDES apply := ControlCMonitor; END;

VAR
  control_c_count   : INTEGER      := 0;
  control_c_signal  : WinNT.HANDLE := NIL;
  control_c_monitor : Thread.T     := NIL;

PROCEDURE InstallInterruptHandler () =
  BEGIN
    IF (control_c_monitor = NIL) THEN
      control_c_signal := WinBase.CreateSemaphore (NIL, 0, 1, NIL);
      control_c_monitor := Thread.Fork (NEW (CtlCClosure));
    END;
    EVAL WinCon.SetConsoleCtrlHandler (ConsoleHandler, 1 (* Add := TRUE *));
  END InstallInterruptHandler;

PROCEDURE RestoreInterruptHandler () =
  BEGIN
    EVAL WinCon.SetConsoleCtrlHandler (ConsoleHandler, 0 (* Add := FALSE *));
  END RestoreInterruptHandler;

<*WINAPI*>
PROCEDURE ConsoleHandler (signal: WinDef.DWORD): WinDef.BOOL =
  VAR prevCount: WinDef.LONG;
  BEGIN
    IF (signal = WinCon.CTRL_C_EVENT) THEN
      INC (control_c_count);
      EVAL WinBase.ReleaseSemaphore (control_c_signal, 1, ADR(prevCount));
      RETURN 1; (* TRUE => handled *)
    END;
    RETURN 0; (* FALSE => not handled *)
  END ConsoleHandler;

PROCEDURE ControlCMonitor (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR cnt, new_cnt: INTEGER;  h: RTProcess.InterruptHandler;
  BEGIN
    cnt := control_c_count;
    LOOP
      EVAL WinBase.WaitForSingleObject (control_c_signal, WinBase.INFINITE);
      new_cnt := control_c_count;
      IF (new_cnt # cnt) THEN
        h := RTProcess.OnInterrupt (NIL);
        IF (h # NIL) THEN
          EVAL RTProcess.OnInterrupt (h); (* reinstall the handler *)
          h (); (* invoke the user's CTL-C handler *)
        END;
        new_cnt := cnt;
      END;
    END;
  END ControlCMonitor;

BEGIN
END RTSignal.
