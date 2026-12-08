(* An open array of open arrays of elements under a byte.  Its elements lie
   side by side across both dimensions, so a row need not start on a byte:
   NEW allocates 16 * 3 * 4 bits here, and an element's place is its
   row-major index times 4 bits. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  N4 = BITS 4 FOR [0 .. 15];
  O2 = ARRAY OF ARRAY OF N4;

VAR
  a := NEW (REF O2, 16, 3);
  g := NEW (REF ARRAY OF INTEGER, 4);  (* a neighbour on the heap *)
  b := NEW (REF O2, 2, 4);

PROCEDURE P (s: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (s & " = " & Fmt.Int (i) & "\n");
  END P;

PROCEDURE Sum (READONLY x: O2;  cols: INTEGER): INTEGER =
  (* cols: a row cannot be named, to ask its length *)
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (x) DO
      FOR j := 0 TO cols - 1 DO INC (s, (i + 1) * x[i, j]) END;
    END;
    RETURN s;
  END Sum;

PROCEDURE ByValue (x: O2;  cols: INTEGER): INTEGER =
  BEGIN
    x[0, 0] := 15;  x[LAST (x), cols - 1] := 0;
    RETURN Sum (x, cols);
  END ByValue;

BEGIN
  FOR i := 0 TO 3 DO g[i] := 1000 + i END;
  FOR i := 0 TO 15 DO FOR j := 0 TO 2 DO a[i, j] := (5 * i + j) MOD 16 END END;
  FOR i := 0 TO 1 DO FOR j := 0 TO 3 DO b[i, j] := 4 * i + j END END;
  P ("neighbour", g[0] + g[1] + g[2] + g[3]);
  P ("last", a[15, 2]);
  P ("sum", Sum (a^, 3));
  P ("by value", ByValue (a^, 3));
  P ("sum again", Sum (a^, 3));
  P ("whole rows", Sum (b^, 4) + ByValue (b^, 4));
END Main.
