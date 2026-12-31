MODULE Child;

IMPORT FileRd, IO, OSError, Params, Pipe, Process, Rd, RTIO, Text, Thread;

CONST
  PassedMark = "-- past the dereference";
  EndMark    = "-- end of the case";

PROCEDURE Case (version, name: TEXT;  p: Proc) =
  VAR out, how: TEXT;
  BEGIN
    IF Params.Count = 1 THEN
      out := Run (version, name);
      IF Has (out, EndMark) THEN how := "MISSED";
      ELSIF NOT Has (out, "runtime error") THEN how := "no error: " & out;
      ELSIF Has (out, PassedMark) THEN how := "late";
      ELSE how := "reported";
      END;
      IO.Put (version & " " & name & ": " & how & "\n");
    ELSIF Text.Equal (version, Params.Get (1))
      AND Text.Equal (name, Params.Get (2)) THEN
      p ();
      Say (EndMark);
      Process.Exit (0);
    END;
  END Case;

PROCEDURE Passed () =
  BEGIN
    Say (PassedMark);
  END Passed;

PROCEDURE Say (t: TEXT) =
  BEGIN
    RTIO.PutText (t);  RTIO.PutText ("\n");  RTIO.Flush ();
  END Say;

(* What the child writes, on its standard and error output. *)
PROCEDURE Run (version, name: TEXT): TEXT =
  VAR hr, hw: Pipe.T;  child: Process.T;  rd: Rd.T;  out: TEXT;
  BEGIN
    TRY
      Pipe.Open (hr := hr, hw := hw);
      child := Process.Create (Params.Get (0),
                               ARRAY OF TEXT {version, name},
                               stdout := hw, stderr := hw);
      hw.close ();
      rd := NEW (FileRd.T).init (hr);
      out := Rd.GetText (rd, LAST (CARDINAL));
      Rd.Close (rd);
      EVAL Process.Wait (child);
      RETURN out;
    EXCEPT OSError.E, Rd.Failure, Thread.Alerted =>
      RETURN "cannot run the child";
    END;
  END Run;

PROCEDURE Has (t, sub: TEXT): BOOLEAN =
  VAR n := Text.Length (sub);
  BEGIN
    FOR i := 0 TO Text.Length (t) - n DO
      IF Text.Equal (Text.Sub (t, i, n), sub) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END Has;

BEGIN
END Child.
