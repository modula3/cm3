(* Calling a NIL procedure value through a formal of procedure type, which
   could hold a closure, is a checked runtime error on every closure
   encoding (MSIR-design O18), not a fault in the closure test. *)
MODULE Main;

TYPE P = PROCEDURE (x: INTEGER): INTEGER;

PROCEDURE Call (p: P): INTEGER =
  BEGIN
    RETURN p (1);
  END Call;

BEGIN
  EVAL Call (NIL);
END Main.
