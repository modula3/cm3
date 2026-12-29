UNSAFE MODULE UnwindInternal;
FROM Unwind IMPORT Context, ReasonCode, TraceFunction;

(* C defers to this Modula-3 for calling closures (nested functions)
* whose definition is generally unknown to C, and varies per-backend.
*
* Ideally the C code would be Modula-3, storing nested functions in
* RECORD passed by address to _Unwind_Backtrace. *)
*)
PROCEDURE FlatBacktraceCallback (context: Context; traceFunction: TraceFunction):ReasonCode=
BEGIN
  RETURN traceFunction (context);
END FlatBacktraceCallback;

BEGIN
END UnwindInternal.
