(* 0.0 and -0.0 are equal and are not the same constant.  A default value
   is part of a procedure type (2.2.8), so a formal with the one default
   and a formal with the other make two types, as their fingerprints
   are.  They were taken for one type, which the run time, going by the
   fingerprints, did not agree with. *)
MODULE Main;

TYPE
  P1 = PROCEDURE (x := 0.0d0);
  P2 = PROCEDURE (x := -0.0d0);
  P3 = PROCEDURE (x := -0.0d0);

VAR
  r1: REF P1;
  r2 := NEW (REF P2);
  r3: REF P3;

BEGIN
  r3 := r2;   (* the same type *)
  r1 := r2;   (* not *)
END Main.
