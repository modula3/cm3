MODULE Check;
IMPORT IO, Fmt;

VAR sink := 0;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got 16_" & Fmt.Unsigned (got)
              & " want 16_" & Fmt.Unsigned (want) & "\n");
    END;
  END Chk;

PROCEDURE Chk8 (what: TEXT;  a, b, c, d, e, f, g, h: INTEGER;
                READONLY want: ARRAY OF INTEGER) =
  BEGIN
    Chk (what & " arg 1", a, want[0]);
    Chk (what & " arg 2", b, want[1]);
    Chk (what & " arg 3", c, want[2]);
    Chk (what & " arg 4", d, want[3]);
    Chk (what & " arg 5", e, want[4]);
    Chk (what & " arg 6", f, want[5]);
    Chk (what & " arg 7", g, want[6]);
    Chk (what & " arg 8", h, want[7]);
  END Chk8;

PROCEDURE Junk (a, b, c, d, e, f: INTEGER) =
  BEGIN
    sink := a + b + c + d + e + f;
  END Junk;

BEGIN
END Check.
