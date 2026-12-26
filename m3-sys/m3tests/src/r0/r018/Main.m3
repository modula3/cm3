(* A nested procedure passed as an actual, a closure, LOOPHOLEd to ADDRESS
   is a checked runtime error, as assigning it is (2.3.1): the language
   gives it no meaning there, and the closure lives only as long as the
   call it was passed to. *)
UNSAFE MODULE Main;

TYPE P = PROCEDURE (i: INTEGER);

VAR a: ADDRESS;

PROCEDURE Keep (p: P) =
  BEGIN
    a := LOOPHOLE (p, ADDRESS);
  END Keep;

PROCEDURE Outer () =
  VAR n := 0;
  PROCEDURE Nested (i: INTEGER) = BEGIN INC (n, i) END Nested;
  BEGIN
    Keep (Nested);
  END Outer;

BEGIN
  Outer ();
END Main.
