(* Equality of open arrays whose elements are under a byte: of four bits,
   two and one, of one open dimension and of two, in the heap and as
   formals of fixed arrays.  Such elements are that many bits apart.  The
   comparison took them a byte apart: it compared the first element of each
   byte and read as many bytes as there are elements, so two arrays that
   differed at an odd index were equal. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  N4 = BITS 4 FOR [0 .. 15];
  N2 = BITS 2 FOR [0 .. 3];
  B1 = BITS 1 FOR BOOLEAN;
  S4 = BITS 4 FOR [-8 .. 7];

VAR
  a4 := NEW (REF ARRAY OF N4, 7);   b4 := NEW (REF ARRAY OF N4, 7);
  c4 := NEW (REF ARRAY OF N4, 8);
  a2 := NEW (REF ARRAY OF N2, 9);   b2 := NEW (REF ARRAY OF N2, 9);
  a1 := NEW (REF ARRAY OF B1, 19);  b1 := NEW (REF ARRAY OF B1, 19);
  s4 := NEW (REF ARRAY OF S4, 5);   t4 := NEW (REF ARRAY OF S4, 5);
  m4 := NEW (REF ARRAY OF ARRAY OF N4, 3, 4);
  n4 := NEW (REF ARRAY OF ARRAY OF N4, 3, 4);
  e4 := NEW (REF ARRAY OF N4, 0);   f4 := NEW (REF ARRAY OF N4, 0);
  x4, y4: ARRAY [0 .. 4] OF N4;
  bad := 0;

PROCEDURE Chk (what: TEXT;  got, want: BOOLEAN) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": " & Fmt.Bool (got) & ", should be " & Fmt.Bool (want) & "\n");
    END;
  END Chk;

PROCEDURE Eq4 (READONLY p, q: ARRAY OF N4): BOOLEAN =
  BEGIN
    RETURN p = q;
  END Eq4;

BEGIN
  FOR i := 0 TO 6 DO a4[i] := i + 1;  b4[i] := i + 1 END;
  FOR i := 0 TO 7 DO c4[i] := i + 1 END;
  Chk ("4 bits, same", a4^ = b4^, TRUE);
  Chk ("4 bits, unequal lengths", a4^ = c4^, FALSE);
  FOR i := 0 TO 6 DO
    b4[i] := 15 - b4[i];
    Chk ("4 bits, differ at " & Fmt.Int (i), a4^ = b4^, FALSE);
    Chk ("4 bits, # at " & Fmt.Int (i), a4^ # b4^, TRUE);
    b4[i] := a4[i];
  END;
  Chk ("4 bits, same again", a4^ = b4^, TRUE);

  FOR i := 0 TO 8 DO a2[i] := i MOD 4;  b2[i] := i MOD 4 END;
  Chk ("2 bits, same", a2^ = b2^, TRUE);
  FOR i := 0 TO 8 DO
    b2[i] := 3 - b2[i];
    Chk ("2 bits, differ at " & Fmt.Int (i), a2^ = b2^, FALSE);
    b2[i] := a2[i];
  END;

  FOR i := 0 TO 18 DO a1[i] := i MOD 3 = 0;  b1[i] := i MOD 3 = 0 END;
  Chk ("1 bit, same", a1^ = b1^, TRUE);
  FOR i := 0 TO 18 DO
    b1[i] := NOT b1[i];
    Chk ("1 bit, differ at " & Fmt.Int (i), a1^ = b1^, FALSE);
    b1[i] := a1[i];
  END;

  FOR i := 0 TO 4 DO s4[i] := i - 4;  t4[i] := i - 4 END;
  Chk ("signed, same", s4^ = t4^, TRUE);
  t4[3] := 7;  Chk ("signed, differ", s4^ = t4^, FALSE);

  FOR i := 0 TO 2 DO FOR j := 0 TO 3 DO m4[i, j] := i + j;  n4[i, j] := i + j END END;
  Chk ("two open dimensions, same", m4^ = n4^, TRUE);
  n4[1, 3] := 0;  Chk ("two open dimensions, differ at an odd place", m4^ = n4^, FALSE);
  n4[1, 3] := 4;  n4[2, 0] := 9;
  Chk ("two open dimensions, differ at an even place", m4^ = n4^, FALSE);

  Chk ("no elements", e4^ = f4^, TRUE);
  Chk ("none and some", e4^ = a4^, FALSE);

  FOR i := 0 TO 4 DO x4[i] := 2 * i;  y4[i] := 2 * i END;
  Chk ("fixed as open, same", Eq4 (x4, y4), TRUE);
  y4[1] := 3;  Chk ("fixed as open, differ at 1", Eq4 (x4, y4), FALSE);
  y4[1] := 2;  y4[4] := 0;  Chk ("fixed as open, differ at 4", Eq4 (x4, y4), FALSE);
  Chk ("fixed and heap", Eq4 (x4, a4^), FALSE);

  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " wrong\n") END;
END Main.
