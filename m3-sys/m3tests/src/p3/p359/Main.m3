(* Equality of a fixed array with an open one, either way round.  The MSIR
   lowering took the open-array path only when the left operand was the
   open one; with the fixed array on the left it compared a fixed number
   of bytes with no regard to the open array's shape (B81). *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  F = ARRAY [0..3] OF INTEGER;
  F2 = ARRAY [0..1], [0..2] OF INTEGER;
  O2 = ARRAY OF ARRAY OF INTEGER;

VAR
  f := F {1, 2, 3, 4};
  r2 := NEW (REF ARRAY OF INTEGER, 2);
  r4 := NEW (REF ARRAY OF INTEGER, 4);
  r6 := NEW (REF ARRAY OF INTEGER, 6);
  f2 := F2 {ARRAY [0..2] OF INTEGER {1, 2, 3}, ARRAY [0..2] OF INTEGER {4, 5, 6}};
  m23 := NEW (REF O2, 2, 3);
  m32 := NEW (REF O2, 3, 2);
  m33 := NEW (REF O2, 3, 3);

PROCEDURE B (x: BOOLEAN) = BEGIN IO.Put (Fmt.Bool (x) & " ") END B;
PROCEDURE NL (name: TEXT) = BEGIN IO.Put (": " & name & "\n") END NL;

PROCEDURE Formal (name: TEXT;  READONLY o: ARRAY OF INTEGER) =
  BEGIN
    B (f = o);  B (o = f);  B (f # o);  B (o # f);  NL (name);
  END Formal;

BEGIN
  FOR i := 0 TO 1 DO r2[i] := i + 1 END;
  FOR i := 0 TO 3 DO r4[i] := i + 1 END;
  FOR i := 0 TO 5 DO r6[i] := i + 1 END;
  FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO m23[i, j] := 1 + i * 3 + j END END;
  FOR i := 0 TO 2 DO FOR j := 0 TO 1 DO m32[i, j] := 1 + i * 2 + j END END;
  FOR i := 0 TO 2 DO FOR j := 0 TO 2 DO m33[i, j] := 1 + i * 3 + j END END;

  B (f = r2^);  B (f = r4^);  B (f = r6^);  NL ("fixed = open of 2, 4, 6");
  B (r2^ = f);  B (r4^ = f);  B (r6^ = f);  NL ("open of 2, 4, 6 = fixed");
  B (f # r2^);  B (f # r4^);  B (f # r6^);  NL ("fixed # open of 2, 4, 6");
  Formal ("formal of 2", r2^);
  Formal ("formal of 4", r4^);
  Formal ("formal of 6", r6^);
  Formal ("the fixed array itself", f);
  Formal ("SUBARRAY (r6^, 0, 4)", SUBARRAY (r6^, 0, 4));
  Formal ("SUBARRAY (r6^, 1, 4)", SUBARRAY (r6^, 1, 4));
  r4[3] := 9;
  B (f = r4^);  B (r4^ = f);  NL ("same shape, last element differs");
  B (f2 = m23^);  B (m23^ = f2);  B (f2 = m32^);  B (f2 = m33^);  B (m33^ # f2);
  NL ("two dimensions");
  B (f2[0] = m33[0]);  B (f2[1] = m33[0]);  B (m33[1] = f2[1]);  B (f2[0] = m32[0]);
  NL ("rows");
END Main.
