(* An exception that no handler takes is a checked runtime error at the
   RAISE (2.3.7), which CM3 raises as RuntimeError.E (UnhandledException)
   in its place.  So a handler of RuntimeError.E at the top level takes it,
   and the FINALLY and LOCK clauses on the way to that handler run
   (#1637). *)
UNSAFE MODULE Main;
IMPORT IO, MutexRep, RuntimeError;
EXCEPTION E;

TYPE M = MUTEX OBJECT OVERRIDES release := Release END;

PROCEDURE Release (m: M) =
  BEGIN
    IO.Put ("LOCK released\n");
    MUTEX.release (m);
  END Release;

VAR mu := NEW (M);

PROCEDURE P () RAISES ANY =
  BEGIN
    LOCK mu DO
      TRY RAISE E FINALLY IO.Put ("finally\n") END
    END
  END P;

BEGIN
  TRY
    P ();
    IO.Put ("returned (wrong)\n")
  EXCEPT RuntimeError.E (e) =>
    IO.Put ("handled RuntimeError.E: " & RuntimeError.Tag (e) & "\n")
  END;
  IO.Put ("done\n")
END Main.
