(* A nested procedure passed as an actual, a closure, LOOPHOLEd to INTEGER,
   by way of another procedure type, is a checked runtime error, as
   assigning it is (2.3.1).  A LOOPHOLE to a procedure type carries the
   closure as it is. *)
UNSAFE MODULE Main;

TYPE
  P = PROCEDURE (i: INTEGER);
  Q = PROCEDURE (x: TEXT): BOOLEAN;

VAR n: INTEGER;

PROCEDURE Keep (p: P) =
  BEGIN
    n := LOOPHOLE (LOOPHOLE (p, Q), INTEGER);
  END Keep;

PROCEDURE Outer () =
  VAR k := 0;
  PROCEDURE Nested (i: INTEGER) = BEGIN INC (k, i) END Nested;
  BEGIN
    Keep (Nested);
  END Outer;

BEGIN
  Outer ();
END Main.
