MODULE Help;
IMPORT IO, Fmt;

VAR sink := 0;

PROCEDURE Junk (): INTEGER =
  VAR a: ARRAY [0 .. 255] OF INTEGER;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO a[i] := 16_5A5A5A5A + i END;
    sink := sink + a[7];
    RETURN 16_5A5A5A5A;
  END Junk;

PROCEDURE Use (i: INTEGER) =
  BEGIN
    sink := sink + i;
  END Use;

PROCEDURE Chk (what: TEXT;  ok: BOOLEAN;  v: INTEGER) =
  BEGIN
    IF NOT ok THEN
      INC (fails);
      IO.Put ("FAIL " & what & " (" & Fmt.Int (v) & ")\n");
    END;
  END Chk;

BEGIN
END Help.
