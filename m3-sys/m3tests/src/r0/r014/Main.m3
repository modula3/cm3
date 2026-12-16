(* An exception that no handler takes is a checked runtime error at the
   RAISE (2.3.7), so the FINALLY clause it would pass does not run, and a
   RETURN there cannot hide the error (#1637).  P's RAISES ANY keeps its
   RAISES clause out of it: r013 is that case. *)
MODULE Main;
IMPORT IO;
EXCEPTION E;

PROCEDURE P () RAISES ANY =
  BEGIN
    TRY RAISE E FINALLY IO.Put ("finally\n"); RETURN END
  END P;

BEGIN
  P ();
  IO.Put ("returned\n")
END Main.
