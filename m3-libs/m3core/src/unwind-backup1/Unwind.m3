UNSAFE MODULE Unwind;
IMPORT UnwindInternal;

PROCEDURE Backtrace (traceFunction: TraceFunction):ReasonCode=
VAR result := UnwindInternal.Backtrace (traceFunction);
BEGIN
  (* No tailcall, so that we can see this frame and know to return starting at the next. *)
  UnwindInternal.NoTailcall (ADR (result));
  RETURN VAL (result, ReasonCode);
END Backtrace;

BEGIN
END Unwind.
