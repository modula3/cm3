(* A local of no size, bound by WITH.  The integrated back end faults
   here (#1677); the others print T12=0. *)

MODULE Main;
IMPORT IO, Fmt;

PROCEDURE T12 () =
  VAR z: ARRAY [1..0] OF INTEGER;
  BEGIN
    WITH w = z DO IO.Put ("T12=" & Fmt.Int (NUMBER (w)) & "\n") END;
  END T12;

BEGIN
  T12 ();
END Main.
