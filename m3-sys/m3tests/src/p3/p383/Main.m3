(* An open array constructor whose elements are fixed arrays
   (ARRAY OF A3 {a, b}), passed READONLY to a formal with more open
   dimensions (ARRAY OF ARRAY OF INTEGER).  The MSIR walk lays the
   constructor out flat, with no dope, but this case of the argument
   passing read a dope from it: the first element as the address of the
   elements and the second as their number.  (The CG walk cannot compile
   these calls.) *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  A3  = ARRAY [0 .. 2] OF INTEGER;
  M23 = ARRAY [0 .. 1] OF A3;
  Row = ARRAY [0 .. 1] OF INTEGER;
  M   = ARRAY [0 .. 1] OF Row;

CONST
  K = ARRAY OF A3 {A3 {1, 2, 3}, A3 {4, 5, 6}, A3 {7, 8, 9}};

VAR
  m := M {Row {1, 2}, Row {3, 4}};
  r2 := NEW (REF ARRAY OF ARRAY OF INTEGER, 2, 2);
  n := 5;

PROCEDURE Show2 (READONLY x: ARRAY OF ARRAY OF INTEGER) =
  BEGIN
    IO.Put (Fmt.Int (NUMBER (x)) & "x" & Fmt.Int (NUMBER (x[0])) & ":");
    FOR i := 0 TO LAST (x) DO
      FOR j := 0 TO LAST (x[i]) DO IO.Put (" " & Fmt.Int (x[i, j])) END;
    END;
    IO.Put ("\n");
  END Show2;

PROCEDURE Show3 (READONLY x: ARRAY OF ARRAY OF ARRAY OF INTEGER) =
  BEGIN
    IO.Put (Fmt.Int (NUMBER (x)) & "x" & Fmt.Int (NUMBER (x[0])) & "x"
            & Fmt.Int (NUMBER (x[0][0])) & ":");
    FOR i := 0 TO LAST (x) DO
      FOR j := 0 TO LAST (x[i]) DO
        FOR k := 0 TO LAST (x[i][j]) DO IO.Put (" " & Fmt.Int (x[i][j][k])) END;
      END;
    END;
    IO.Put ("\n");
  END Show3;

PROCEDURE ShowRows (READONLY x: ARRAY OF ARRAY OF Row) =
  BEGIN
    IO.Put (Fmt.Int (NUMBER (x)) & "x" & Fmt.Int (NUMBER (x[0])) & ":");
    FOR i := 0 TO LAST (x) DO
      FOR j := 0 TO LAST (x[i]) DO
        IO.Put (" " & Fmt.Int (x[i][j][0]) & " " & Fmt.Int (x[i][j][1]));
      END;
    END;
    IO.Put ("\n");
  END ShowRows;

PROCEDURE Test (READONLY o: ARRAY OF ARRAY OF INTEGER) =
  VAR a := A3 {1, 2, 3};  m23 := M23 {A3 {4, 5, 6}, A3 {n, n + 1, n + 2}};
  BEGIN
    Show2 (ARRAY OF A3 {a, m23[1]});
    Show2 (ARRAY OF A3 {A3 {n, ..}, a, m23[0], a});
    Show2 (ARRAY OF A3 {a});
    Show2 (K);
    Show3 (ARRAY OF M {m, r2^, o});
    Show3 (ARRAY OF M {M {Row {n, n}, ..}});
    ShowRows (ARRAY OF M {m, o});
    Show3 (ARRAY OF ARRAY OF Row {M {Row {n, 1}, Row {2, n}}, m});
  END Test;

BEGIN
  r2[0] := Row {7, 8};  r2[1] := Row {9, 10};
  Test (M {Row {11, 12}, Row {13, 14}});
END Main.
