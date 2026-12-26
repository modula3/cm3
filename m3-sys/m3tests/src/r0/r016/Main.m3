(* A nested procedure passed to WeakRef.FromRef as the cleanup is a
   checked runtime error, as assigning a nested procedure is (2.3.1): the
   runtime copies it into a variable of the procedure type on entry,
   before it changes anything, and stores that in the weak table.  The
   table used to keep the cleanup as an ADDRESS, stored through LOOPHOLE,
   which let the closure through unchecked; the collector later called it,
   after the frame of the procedure it is nested in was gone.

   The error is reported at that copy, inside the runtime
   (RTCollector.m3); the test ignores the line that gives its file and
   line number. *)
MODULE Main;
IMPORT WeakRef, IO, Stdio, Wr, Thread;

TYPE R = REF RECORD id: INTEGER END;

VAR w: WeakRef.T;

PROCEDURE Register () =
  <*FATAL Wr.Failure, Thread.Alerted*>
  VAR n := 0;
  PROCEDURE Cleanup (<*UNUSED*> READONLY w: WeakRef.T;
                     <*UNUSED*> r: REFANY) =
    BEGIN
      INC(n);
    END Cleanup;
  BEGIN
    IO.Put("registering a nested cleanup\n");
    Wr.Flush(Stdio.stdout);
    w := WeakRef.FromRef(NEW(R), Cleanup);
    IO.Put("registered\n");
    Wr.Flush(Stdio.stdout);
  END Register;

BEGIN
  Register();
END Main.
