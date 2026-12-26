(* A value formal holding a nested procedure (a closure) can be passed by
   VAR, so a VAR formal can hold a closure too, and assigning it is a
   checked runtime error (2.3.1), as assigning the value formal is.  In a
   safe module. *)
MODULE Main;

TYPE P = PROCEDURE (i: INTEGER);

VAR v: P;

PROCEDURE Keep (VAR q: P) =
  BEGIN
    v := q;
  END Keep;

PROCEDURE Pass (p: P) =
  BEGIN
    Keep (p);
  END Pass;

PROCEDURE Outer () =
  VAR n := 0;
  PROCEDURE Nested (i: INTEGER) = BEGIN INC (n, i) END Nested;
  BEGIN
    Pass (Nested);
  END Outer;

BEGIN
  Outer ();
END Main.
