MODULE Main;
IMPORT A, B, IO, Fmt;
BEGIN
  FOR i := 1 TO 3 DO
    WITH t = B.Make () DO
      IO.Put (t.toText () & " hidden=" & Fmt.Int (A.Hidden (t)) & " atom=" & Fmt.Int (t.atom) & "\n");
    END;
  END;
END Main.
