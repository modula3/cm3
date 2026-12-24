UNSAFE MODULE UnwindInternal;
FROM Unwind IMPORT Context, ReasonCode, TraceFunction;

PROCEDURE FlatBacktraceCallback (context: Context; traceFunction: TraceFunction):ReasonCode=
BEGIN
  RETURN traceFunction (context);
END FlatBacktraceCallback;

BEGIN
END UnwindInternal.
