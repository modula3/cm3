MODULE Check;
IMPORT IO, Fmt;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE Size (n, u, s, cu, cs, uval, sval: INTEGER) =
  VAR bits := "BITS " & Fmt.Int (n);
  BEGIN
    Chk (bits & " u := field", u, uval);
    Chk (bits & " s := field", s, sval);
    Chk (bits & " u := constant", cu, uval);
    Chk (bits & " s := constant", cs, sval);
  END Size;

BEGIN
END Check.
