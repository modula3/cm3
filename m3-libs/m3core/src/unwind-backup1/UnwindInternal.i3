UNSAFE INTERFACE UnwindInternal;
FROM Unwind IMPORT Context, ReasonCode, TraceFunction;

PROCEDURE FlatBacktraceCallback (context: Context; traceFunction: TraceFunction):ReasonCode;

<*EXTERNAL UnwindInternal_Backtrace*>
PROCEDURE Backtrace (possiblyNestedTraceFunction:TraceFunction):INTEGER(*ReasonCode*);

<*EXTERNAL UnwindInternal_NoTailcall*>
PROCEDURE NoTailcall (a: ADDRESS);

END UnwindInternal.
