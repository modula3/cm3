MODULE Main;
IMPORT IO, Fmt;
VAR g := 1;
PROCEDURE Bump () = BEGIN INC (g, 10) END Bump;
PROCEDURE Outer (): INTEGER =
  VAR a := 0;
  PROCEDURE Inner (): INTEGER =
    BEGIN
      Bump ();          (* changes g behind Inner's back *)
      RETURN g + a;     (* must see 11 *)
    END Inner;
  PROCEDURE Writer () = BEGIN INC (g, 100) END Writer;
  BEGIN
    a := 0;
    Writer ();
    RETURN Inner ();
  END Outer;
BEGIN
  IO.Put (Fmt.Int (Outer ()) & " " & Fmt.Int (g) & "\n");
END Main.
