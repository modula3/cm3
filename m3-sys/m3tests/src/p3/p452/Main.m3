(* An exception that no handler takes reaches the backstop at the RAISE
   (2.3.7), as the runtime's search finds no handler, before the FINALLY
   clause on its way runs (#1637). *)
UNSAFE MODULE Main;
IMPORT IO, Fmt, RT0, RTException, Process, M3toC;
EXCEPTION E;

PROCEDURE Backstop (VAR a: RT0.RaiseActivation;  raises: BOOLEAN) =
  BEGIN
    IO.Put ("backstop: " & M3toC.StoT (LOOPHOLE (a.exception.name, ADDRESS))
            & " at line " & Fmt.Int (a.line) & ", raises = "
            & Fmt.Bool (raises) & "\n");
    Process.Exit (0);
  END Backstop;

PROCEDURE P () RAISES ANY =
  BEGIN
    TRY RAISE E FINALLY IO.Put ("finally (wrong)\n") END
  END P;

BEGIN
  EVAL RTException.SetBackstop (Backstop);
  P ();
  IO.Put ("returned (wrong)\n")
END Main.
