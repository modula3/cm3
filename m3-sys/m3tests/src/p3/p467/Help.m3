MODULE Help;
IMPORT Fmt, IO, Text;

VAR bad := 0;  yes := TRUE;

PROCEDURE Chk (type, how, got, want: TEXT) =
  BEGIN
    IF NOT Text.Equal (got, want) THEN
      INC (bad);
      IO.Put (type & ", " & how & ": TRUE for \"" & got
              & "\", should be \"" & want & "\"\n");
    END;
  END Chk;

PROCEDURE Done (what: TEXT) =
  BEGIN
    IO.Put (what & ": " & Fmt.Int (bad) & " wrong\n");
    bad := 0;
  END Done;

PROCEDURE Yes (): BOOLEAN =
  BEGIN RETURN yes; END Yes;

PROCEDURE No (): BOOLEAN =
  BEGIN RETURN NOT yes; END No;

BEGIN
END Help.
