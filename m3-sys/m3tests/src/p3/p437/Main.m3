(* A local of no size, bound by WITH.  The integrated back end gave it
   offset 0 from EBP and encoded its address as [disp32], with the
   displacement missing, so T12 faulted (#1677). *)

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
