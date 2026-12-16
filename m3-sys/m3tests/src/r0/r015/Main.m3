(* An exception that no handler takes is a checked runtime error at the
   RAISE (2.3.7): it is reported there, with the stack intact, and none of
   the FINALLY and LOCK clauses on its way runs (#1637). *)
UNSAFE MODULE Main;
IMPORT IO, MutexRep;
EXCEPTION E;

TYPE M = MUTEX OBJECT OVERRIDES release := Release END;

PROCEDURE Release (m: M) =
  BEGIN
    IO.Put ("LOCK released\n");
    MUTEX.release (m);
  END Release;

VAR mu := NEW (M);

PROCEDURE Q () RAISES ANY =
  BEGIN
    TRY RAISE E FINALLY IO.Put ("Q's FINALLY\n") END
  END Q;

PROCEDURE P () RAISES ANY =
  BEGIN
    LOCK mu DO
      TRY
        TRY Q () FINALLY IO.Put ("P's inner FINALLY\n") END
      FINALLY
        IO.Put ("P's outer FINALLY\n")
      END
    END
  END P;

BEGIN
  P ();
  IO.Put ("returned\n")
END Main.
