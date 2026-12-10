(* An EXTERNAL procedure, a C function, with a parameter or a result of a
   procedure type whose signature has a record as a VALUE parameter or as
   its result.  C calls a procedure passed to it with C's convention, and
   a procedure C returns is called through a procedure value; neither
   passes or returns the record as C does (#1655).  Each declaration is an
   error, in the interface that declares it.  A procedure type that passes
   the record by VAR, or a fixed array by value (which C takes by
   address too), is not. *)

MODULE Main;
IMPORT XC;
BEGIN
  EVAL XC.ok;
END Main.
