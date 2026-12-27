UNSAFE MODULE RTUnwind;
IMPORT Unwind, UnwindInternal;

(* RTStack.Frame-like interface over Unwind.
* "like" in that it provides Frame.
* unlike in that Unwind has the loop and calls back.
* RTStack let caller control the loop.
*)

PROCEDURE Backtrace (traceFunction: TraceFunction)=
VAR ignore := TRUE;
    result := Unwind.Backtrace(Callback);

  PROCEDURE Callback (context: Unwind.Context):Unwind.ReasonCode=
  VAR f := Frame{startIP := Unwind.RegionStart (context)};
  BEGIN

    (* Skip frames until we get to caller. *)

    IF ignore THEN
      ignore := (f.startIP # LOOPHOLE (Backtrace, ADDRESS));
      RETURN Unwind.ReasonCode.None;
    END;

    f.pc := Unwind.IP (context);
    f.sp := Unwind.CFA (context);
    f.endIP := NIL;

    (* Unwind does not give end of function. Assume if we have start then we are within and end is PC. *)

    IF f.startIP # NIL THEN
      f.endIP := f.pc;
    END;

    IF traceFunction (f) THEN RETURN Unwind.ReasonCode.None; END;
    RETURN Unwind.ReasonCode.NormalStop;

  END Callback;

BEGIN
  (* No tailcall, so that we can see this frame and know to return starting at the next. *)
  UnwindInternal.NoTailcall (ADR (result));
END Backtrace;

BEGIN
END RTUnwind.
