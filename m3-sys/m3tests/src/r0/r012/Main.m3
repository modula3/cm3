(* An exception a RAISES clause does not list, and no handler catches,
   is reported as blocked by the clause, with the file and line of the
   RAISE: the same on every target (#1628). *)
MODULE Main;

EXCEPTION E;

PROCEDURE P () RAISES {} =
  <*FATAL E*>
  BEGIN
    RAISE E;
  END P;

BEGIN
  P ();
END Main.
