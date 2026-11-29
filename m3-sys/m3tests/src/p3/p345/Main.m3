(* A program compiled for coverage (-Z): every statement and procedure
   entry counts in the unit's coverage table, which the unit registers with
   the runtime (RTHooks.RegisterCoverage); RTCoverage writes the counts to
   coverage.out at exit, for analyze_coverage (D38).  Here, that such a
   program compiles, links and runs as it would without -Z. *)

MODULE Main;
IMPORT IO;

PROCEDURE F (i: INTEGER): INTEGER =
  BEGIN
    IF i > 2 THEN
      RETURN i * 2;
    ELSE
      RETURN i;
    END;
  END F;

PROCEDURE Never () =
  BEGIN
    IO.Put ("never\n");
  END Never;

VAR s := 0;
BEGIN
  FOR i := 0 TO 4 DO
    s := s + F (i);
  END;
  IF s < 0 THEN Never () END;
  IO.PutInt (s);  IO.Put ("\n");
END Main.
