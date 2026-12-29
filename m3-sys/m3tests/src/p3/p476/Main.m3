(* NUMBER, LAST, BITSIZE and BYTESIZE of open array constructors that are not
   constant, of elements smaller than a byte: the number of elements, not of
   the bytes they are kept in.  A subscript is checked against the same
   number. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  N4 = BITS 4 FOR [0..15];  B1 = BITS 1 FOR BOOLEAN;
  O4 = ARRAY OF N4;  OO4 = ARRAY OF O4;  A3 = ARRAY [0..2] OF N4;

VAR n: N4 := 5;  b := TRUE;  i := 2;

PROCEDURE P (name: TEXT;  a, b, c, d: INTEGER) =
  BEGIN
    IO.Put (name & " " & Fmt.Int (a) & " " & Fmt.Int (b) & " " & Fmt.Int (c)
            & " " & Fmt.Int (d) & "\n");
  END P;

PROCEDURE Elt (): INTEGER = BEGIN RETURN ARRAY OF N4 {n, 6, n} [i] END Elt;

BEGIN
  P ("NUMBER", NUMBER (ARRAY OF N4 {n, n, n}), NUMBER (ARRAY OF N4 {n, n}),
     NUMBER (ARRAY OF B1 {b, b, b, b, b, b, b, b, b}),
     NUMBER (OO4 {O4 {n, 6, 7}, O4 {1, 2, 3}}));
  P ("LAST", LAST (ARRAY OF N4 {n, n, n}), LAST (ARRAY OF N4 {n, n}),
     LAST (ARRAY OF B1 {b, b, b, b, b, b, b, b, b}),
     LAST (ARRAY OF A3 {A3 {n, n, n}, A3 {n, 1, 2}}));
  WITH w = O4 {n, 2, 3}, v = OO4 {O4 {n, 6, 7, 8}, O4 {1, 2, 3, 4}} DO
    P ("one", BITSIZE (w), BYTESIZE (w), NUMBER (w), w[2]);
    P ("two", BITSIZE (v), BYTESIZE (v), NUMBER (v), v[1, 3]);
  END;
  P ("element", Elt (), 0, 0, 0);
  i := 3;
  TRY <*NOWARN*> P ("element", Elt (), 0, 0, 0);
  EXCEPT ELSE IO.Put ("[3] of 3 elements: range fault\n");
  END;
END Main.
