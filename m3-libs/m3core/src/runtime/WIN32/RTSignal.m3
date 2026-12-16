(* Copyright 1996-2000, Critical Mass, Inc.   All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

UNSAFE MODULE RTSignal;

IMPORT RTMachInfo, RTError, RTProcess, RuntimeError;
IMPORT WinBase, WinBaseTypes, WinCon, WinDef, WinNT, Thread, RTThread;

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
    reported := FALSE;
  BEGIN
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
      (* Report it here rather than as an M3 exception: the stack is gone,
         and with C++ exception handling (ex_stack) a raise cannot unwind
         out of this filter.  The stack ReserveOverflowStack keeps is what
         the report runs on.  Then let Windows end the process. *)
      RTError.ReportPC (pc, RuntimeError.Tag (RTE.StackOverflow));
      RETURN 0; (* == EXCEPTION_CONTINUE_SEARCH in EXCPT.H *)
    END;

    (* look for a known error *)
    FOR i := FIRST (SysErrs) TO LAST (SysErrs) DO
      IF NOT reported AND SysErrs[i].err = err THEN
        RTError.ReportPC (pc, RuntimeError.Tag (SysErrs[i].rte));
        reported := TRUE;
      END;
    END;

    (* try reporting a mysterious error *)
    IF NOT reported THEN
      RTError.ReportPC (pc, RuntimeError.Tag (RTE.Unknown));
    END;

    (* Dump stack. *)
    RTThread.SuspendOthers ();
    RTMachInfo.DumpStack ();
    RTThread.ResumeOthers ();
(***
    IF (old_filter # NIL)
      THEN RETURN old_filter (info);
      ELSE RTProcess.Crash (NIL);
    END;
***)
    RETURN 0; (* == EXCEPTION_CONTINUE_SEARCH in EXCPT.H *)
  END RuntimeFilter;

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
