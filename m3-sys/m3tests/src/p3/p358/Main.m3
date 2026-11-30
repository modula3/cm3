(* An array constructor nested in another, filled out with "..", and not
   the first element: the elements that ".." stands for were stored from
   the start of the outer constructor, not of the nested one. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  Row = ARRAY [0..2] OF INTEGER;
  Row5 = ARRAY [0..4] OF INTEGER;
  Cube = ARRAY [0..1], [0..1] OF Row;

VAR one := 1;

PROCEDURE MkRow (k: INTEGER): Row =
  BEGIN RETURN Row {k, k + 1, k + 2} END MkRow;

PROCEDURE Show (name: TEXT;  READONLY a: ARRAY OF Row) =
  BEGIN
    IO.Put (name & ":");
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO 2 DO IO.Put (" " & Fmt.Int (a[i][j])) END;
      IO.Put (" |");
    END;
    IO.Put ("\n");
  END Show;

PROCEDURE P () =
  VAR
    r := MkRow (20);
    a := ARRAY [0..1] OF Row {MkRow (one), Row {one + 6, ..}};
    b := ARRAY [0..1] OF Row {r, Row {one, ..}};
    c := ARRAY [0..2] OF Row {Row {one, ..}, Row {one + 1, ..}, Row {one + 2, ..}};
    d := ARRAY [0..2] OF Row {Row {1, 2, 3}, Row {one + 4, one + 5, ..}, r};
    e := ARRAY [0..3] OF Row {Row {one, ..}, ..};
    f := ARRAY [0..1] OF Row5 {Row5 {one, one + 1, ..}, Row5 {one + 2, ..}};
    g := Cube {ARRAY [0..1] OF Row {r, Row {one + 2, ..}},
               ARRAY [0..1] OF Row {Row {one + 3, ..}, Row {one + 4, one + 5, ..}}};
  BEGIN
    Show ("a", a);  Show ("b", b);  Show ("c", c);  Show ("d", d);  Show ("e", e);
    IO.Put ("f:");
    FOR i := 0 TO 1 DO FOR j := 0 TO 4 DO IO.Put (" " & Fmt.Int (f[i][j])) END;  IO.Put (" |") END;
    IO.Put ("\n");
    Show ("g[0]", g[0]);  Show ("g[1]", g[1]);
  END P;

BEGIN
  P ();
END Main.
