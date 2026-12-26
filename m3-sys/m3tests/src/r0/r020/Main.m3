(* Assigning a nested procedure passed as an actual, a closure, is a
   checked runtime error (2.3.1), and a LOOPHOLE of it to a procedure type
   carries the closure: v := LOOPHOLE (p, P) faults as v := p does. *)
UNSAFE MODULE Main;

TYPE P = PROCEDURE (i: INTEGER);

VAR v: P;

PROCEDURE Keep (p: P) =
  BEGIN
    v := LOOPHOLE (p, P);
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
