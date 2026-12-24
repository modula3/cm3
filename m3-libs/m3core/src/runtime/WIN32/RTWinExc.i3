(* Copyright (C) 2026, the Critical Mass Modula-3 contributors.       *)
(* See the file COPYRIGHT for a full description.                     *)

(* Windows' exception codes, as the Modula-3 runtime sees them: the code a
   Modula-3 raise uses where Windows' structured exception handling carries
   it (ex_seh's RTExSeh, MSIR-design O24; and MSIRToLLVM's Modula-3
   personality, O22), and the hardware faults that are checked runtime
   errors, with the RuntimeError.T each becomes. *)

INTERFACE RTWinExc;

IMPORT RuntimeError, WinBase;

CONST
  M3Code = 16_E04D3300;
  (* A Modula-3 raise: RaiseException (M3Code, 0, 1, &activation), its one
     argument the address of the RT0.RaiseActivation.  Like Visual C++'s
     16_E06D7363 ("msc"), "customer" bit and severity error set, then "M3"
     and a version byte.  The one definition: MSIRToC's units name no code
     (they call RTExSeh's filters), and MSIRToLLVM's personality, when it
     comes, takes it from here. *)

  CxxCode = 16_E06D7363;  (* Visual C++'s code for a throw *)

TYPE
  RTE = RuntimeError.T;
  SysErr = RECORD err: INTEGER;  msg: TEXT;  rte: RTE;  END;

CONST SysErrs = ARRAY OF SysErr {
  SysErr{WinBase.EXCEPTION_ACCESS_VIOLATION,
     "Illegal memory access",                 RTE.BadMemoryReference},
  SysErr{WinBase.EXCEPTION_ARRAY_BOUNDS_EXCEEDED,
     "Array bounds violation",                RTE.SubscriptOutOfRange },
  SysErr{WinBase.EXCEPTION_FLT_DENORMAL_OPERAND,
     "Denormalized floating-point operand",   RTE.FloatInvalid},
  SysErr{WinBase.EXCEPTION_FLT_DIVIDE_BY_ZERO,
     "Floating-point divide by zero",         RTE.FloatDivideByZero},
  SysErr{WinBase.EXCEPTION_FLT_INEXACT_RESULT,
     "Inexact floating-point result",         RTE.FloatInexact},
  SysErr{WinBase.EXCEPTION_FLT_INVALID_OPERATION,
     "Invalid floating-point operation",      RTE.SystemError},
  SysErr{WinBase.EXCEPTION_FLT_OVERFLOW,
     "Floating-point overflow",               RTE.FloatOverflow},
  SysErr{WinBase.EXCEPTION_FLT_STACK_CHECK,
     "Floating-point stack check",            RTE.SystemError},
  SysErr{WinBase.EXCEPTION_FLT_UNDERFLOW,
     "Floating-point underflow",              RTE.FloatUnderflow},
  SysErr{WinBase.EXCEPTION_INT_DIVIDE_BY_ZERO,
     "Integer divide by zero",                RTE.IntegerDivideByZero},
  SysErr{WinBase.EXCEPTION_INT_OVERFLOW,
     "Integer overflow",                      RTE.IntegerOverflow},
  SysErr{WinBase.EXCEPTION_PRIV_INSTRUCTION,
     "Privileged instruction attempted",      RTE.PrivilegedInstruction},
  SysErr{WinBase.CONTROL_C_EXIT,
     "Control-C interrupt",                   RTE.SystemError }
  };
(* The faults a Modula-3 handler may take as RuntimeError.E (ex_seh), and
   the report of one nothing handles (RTSignal).  Not CONTROL_C_EXIT
   (LAST (SysErrs)): ex_seh does not raise it.  Never a stack overflow,
   which is reported, not raised. *)

END RTWinExc.
