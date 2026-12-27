UNSAFE MODULE RTUnwind;
IMPORT Unwind;

(* RTStack.Frame-like interface over Unwind.
* "like" in that it provides Frame.
* unlike in that Unwind has the loop and calls back.
* RTStack let caller control the loop.
*)

PROCEDURE Backtrace(traceFunction: TraceFunction)=
VAR first := TRUE;

  PROCEDURE Callback(context: Unwind.Context):Unwind.ReasonCode=
  VAR f := Frame{};
  BEGIN

    (* Skip one frame. *)

    IF first THEN
      first := FALSE;
      RETURN Unwind.ReasonCode.None;
    END;

    f.startIP := Unwind.RegionStart(context);
    f.pc := Unwind.IP(context);
    f.sp := Unwind.CFA(context);
    f.endIP := NIL;

    (* Unwind does not give end of function. Assume if we have start then we are within and end is PC. *)

    IF f.startIP # NIL THEN
      f.endIP := f.pc;
    END;

    IF traceFunction(f) THEN RETURN Unwind.ReasonCode.None; END;
    RETURN Unwind.ReasonCode.NormalStop;

  END Callback;

BEGIN
  EVAL Unwind.Backtrace(Callback);<*NOWARN*> (*passing nested procedure to external procedure*)
END Backtrace;

BEGIN
END RTUnwind.
