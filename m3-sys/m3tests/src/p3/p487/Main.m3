(* Array constructors of open arrays of run-time shape whose elements,
   smaller than a byte, do not fill whole bytes: seen through an open array
   type the rows lie side by side, three 4-bit elements after three. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  N4 = BITS 4 FOR [0..15];  O4 = ARRAY OF N4;  OO4 = ARRAY OF O4;
  A3 = ARRAY [0..2] OF N4;
  B4 = BITS 4 FOR ARRAY [0..3] OF BITS 1 FOR BOOLEAN;  OB = ARRAY OF B4;
  OOB = ARRAY OF OB;

VAR h := NEW (REF O4, 3);  n: N4 := 5;  oo := NEW (REF OO4, 2, 3);
    hb := NEW (REF OB, 3);

PROCEDURE Show (name: TEXT;  READONLY a: OO4;  cols: INTEGER) =
  BEGIN
    IO.Put (name & " " & Fmt.Int (NUMBER (a)) & ":");
    FOR i := 0 TO LAST (a) DO
      IO.Put (" ");
      FOR j := 0 TO cols - 1 DO IO.Put (Fmt.Int (a[i, j], 16)) END;
    END;
    IO.Put ("\n");
  END Show;

PROCEDURE ShowB (name: TEXT;  READONLY a: OOB) =
  BEGIN
    IO.Put (name & " " & Fmt.Int (NUMBER (a)) & ":");
    FOR i := 0 TO LAST (a) DO
      IO.Put (" ");
      FOR j := 0 TO 2 DO
        FOR k := 0 TO 3 DO IO.Put (Fmt.Int (ORD (a[i, j][k]))) END;
      END;
    END;
    IO.Put ("\n");
  END ShowB;

BEGIN
  FOR i := 0 TO 2 DO h[i] := i + 5 END;
  Show ("dynamic", OO4 {h^, h^}, 3);
  Show ("three", OO4 {h^, O4 {n, n, 1}, h^}, 3);
  Show ("static first", OO4 {O4 {n, n, 1}, h^}, 3);
  Show ("fixed", OO4 {h^, A3 {n, 8, 9}}, 3);
  oo^ := OO4 {h^, O4 {n, n, 1}};  Show ("assigned", oo^, 3);
  oo^ := OO4 {O4 {n, 7, 1}, O4 {2, 3, n}};  Show ("assigned", oo^, 3);
  hb[0] := B4 {TRUE, FALSE, FALSE, FALSE};  hb[1] := B4 {TRUE, TRUE, ..};
  hb[2] := B4 {FALSE, TRUE, FALSE, TRUE};
  ShowB ("arrays", OOB {hb^, hb^, hb^});
  h := NEW (REF O4, 4);  FOR i := 0 TO 3 DO h[i] := i + 1 END;
  Show ("whole bytes", OO4 {h^, h^}, 4);
  TRY <*NOWARN*> oo^ := OO4 {h^, h^};  IO.Put ("no fault\n");
  EXCEPT ELSE IO.Put ("shapes 2 by 4 and 2 by 3: fault\n");
  END;
END Main.
