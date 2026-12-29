UNSAFE INTERFACE UnwindInternal;
FROM Unwind IMPORT Context, ReasonCode, TraceFunction;

(* Modula-3 code that knows how to call a closure, but we assume
* they fit in a pointer, unfortunately.
* Preferable would be to avoid C and store closure in RECORD
* passed by address.
*)
PROCEDURE FlatBacktraceCallback (context: Context; traceFunction: TraceFunction):ReasonCode;

END UnwindInternal.
