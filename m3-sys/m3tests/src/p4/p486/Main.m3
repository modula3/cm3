(* Open arrays compared with array constructors of elements smaller than a
   byte: the lengths compared are numbers of elements, not of the bytes
   they are kept in. *)

MODULE Main;

IMPORT IO, Fmt;

TYPE
  N4 = BITS 4 FOR [0..15];  O4 = ARRAY OF N4;  OO4 = ARRAY OF O4;
  A3 = ARRAY [0..2] OF N4;  A4 = ARRAY [0..3] OF N4;

VAR h3 := NEW (REF O4, 3);  h4 := NEW (REF O4, 4);  n: N4 := 5;  a3 := A3 {5, 6, 7};

PROCEDURE P (name: TEXT;  a, b, c, d: BOOLEAN) =
  BEGIN
    IO.Put (name & " " & Fmt.Bool (a) & " " & Fmt.Bool (b) & " " & Fmt.Bool (c)
            & " " & Fmt.Bool (d) & "\n");
  END P;

BEGIN
  FOR i := 0 TO 2 DO h3[i] := i + 5 END;
  FOR i := 0 TO 3 DO h4[i] := i + 5 END;
  P ("constant", h3^ = O4 {5, 6, 7}, h4^ = O4 {5, 6, 7, 8}, O4 {5, 6, 7} = h3^, h4^ = O4 {5, 6, 7});
  P ("variable", h3^ = O4 {n, 6, 7}, h4^ = O4 {n, 6, 7, 8}, O4 {n, 6, 7} = h3^, h3^ = O4 {n, 6, 7, 8});
  P ("both", O4 {n, 6, 7} = O4 {5, 6, n + 2}, O4 {n, 6, 7} = O4 {n, 6, 7, 0},
     O4 {n, 6, 7} # O4 {n, 6, 8}, O4 {n} = O4 {n, n});
  P ("fixed", h3^ = a3, a3 = O4 {n, 6, 7}, h4^ = A4 {5, 6, 7, 8}, h4^ = A4 {5, 6, 7, 9});
  P ("two levels", OO4 {O4 {n, 6}, O4 {7, 8}} = OO4 {O4 {5, 6}, O4 {7, n + 3}},
     OO4 {O4 {n, 6}, O4 {7, 8}} = OO4 {O4 {5, 6}, O4 {7, n}},
     OO4 {O4 {n, 6}, O4 {7, 8}} = OO4 {O4 {5, 6, 7, 8}, O4 {5, 6, 7, 8}}, FALSE);
END Main.
