(* A nested procedure LOOPHOLEd to ADDRESS is, as assigning it is (2.3.1),
   a static warning and a fault when the LOOPHOLE runs. *)
UNSAFE MODULE Main;

VAR a: ADDRESS;

PROCEDURE Outer () =
  VAR n := 0;
  PROCEDURE Nested (i: INTEGER) = BEGIN INC (n, i) END Nested;
  BEGIN
    a := LOOPHOLE (Nested, ADDRESS);
  END Outer;

BEGIN
  Outer ();
END Main.
