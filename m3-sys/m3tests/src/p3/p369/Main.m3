(* FOR with a step of zero.  The loop test is the one for a step that is
   not negative, "index <= limit", so with FROM above TO the body is not
   executed at all.  With FROM, TO and BY all constant it was executed
   once. *)
MODULE Main;
IMPORT IO, Fmt;

VAR n := 0;  a := 5;  b := 1;  z := 0;

PROCEDURE Show (tag: TEXT) =
  BEGIN
    IO.Put (tag & ": " & Fmt.Int (n) & "\n");
    n := 0;
  END Show;

BEGIN
  FOR i := 5 TO 1 BY 0 DO INC (n) END;
  Show ("constants, from above to");
  FOR i := a TO b BY 0 DO INC (n) END;
  Show ("variables, from above to");
  FOR i := a TO b BY z DO INC (n) END;
  Show ("variable step, from above to");
  FOR i := 1 TO 5 BY 0 DO INC (n);  IF n = 3 THEN EXIT END END;
  Show ("constants, from below to");
  FOR i := b TO a BY z DO INC (n);  IF n = 3 THEN EXIT END END;
  Show ("variables, from below to");
  FOR i := 3 TO 3 BY 0 DO INC (n);  IF n = 2 THEN EXIT END END;
  Show ("constants, from equal to");
  FOR i := 5 TO 1 BY -1 DO INC (n) END;
  Show ("step -1");
  FOR i := 1 TO 5 BY -1 DO INC (n) END;
  Show ("step -1, from below to");
END Main.
