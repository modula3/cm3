MODULE Help;
IMPORT IO, Fmt;

VAR bad := 0;

PROCEDURE Chk (type, what: TEXT;  ok: BOOLEAN;  got: LONGREAL) =
  BEGIN
    IF ok THEN RETURN END;
    INC (bad);
    IO.Put (type & " " & what & ": got " & Fmt.LongReal (got) & "\n");
  END Chk;

PROCEDURE Done (group: TEXT) =
  BEGIN
    IF bad = 0
      THEN IO.Put (group & ": ok\n");
      ELSE IO.Put (group & ": " & Fmt.Int (bad) & " wrong\n");
    END;
    bad := 0;
  END Done;

BEGIN
END Help.
