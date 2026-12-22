MODULE Check;
IMPORT IO, Fmt;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got 16_" & Fmt.Unsigned (got)
              & " want 16_" & Fmt.Unsigned (want) & "\n");
    END;
  END Chk;

PROCEDURE LChk (what: TEXT;  got, want: LONGINT) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got 16_" & Fmt.LongUnsigned (got)
              & " want 16_" & Fmt.LongUnsigned (want) & "\n");
    END;
  END LChk;

BEGIN
END Check.
