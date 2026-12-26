UNSAFE INTERFACE RTUnwind;
IMPORT Unwind;

(* RTStack.Frame-like interface over Unwind.
* "like" in that it provides Frame.
* unlike in that Unwind has the loop and calls back.
* RTStack let caller control the loop (CurrentFrame, PreviousFrame)
*)

TYPE
  Frame = RECORD
    pc : ADDRESS := NIL;
    sp : ADDRESS := NIL;

    (* startIP: start of function containing pc, or NIL *)
    startIP : ADDRESS := NIL;

    (* endIP: unwind does not provide end, so end is pc or NIL to indicate within the function or not *)
    endIP : ADDRESS := NIL;
  END;

(* return TRUE to keep walking *)
TYPE TraceFunction = PROCEDURE (VAR frame: Frame): BOOLEAN;

PROCEDURE Backtrace (traceFunction: TraceFunction);

CONST Present = Unwind.Present;

END RTUnwind.
