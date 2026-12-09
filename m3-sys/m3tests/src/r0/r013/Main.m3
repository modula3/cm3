(* An exception a RAISES clause does not list, and no handler catches,
   is reported where it would leave the procedure: the FINALLY clause
   inside the procedure runs first.  The report gives the file and line
   of the RAISE.  The same on every target. *)
MODULE Main;
IMPORT IO, Stdio, Wr, Thread;

EXCEPTION E;

PROCEDURE P () RAISES {} =
  <*FATAL E, Wr.Failure, Thread.Alerted*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("finally\n");
      Wr.Flush (Stdio.stdout);
    END;
  END P;

BEGIN
  P ();
END Main.
