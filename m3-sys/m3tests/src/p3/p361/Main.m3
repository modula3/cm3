(* Constants and constructors of open array type whose shape is static.
   Such a value is laid out with no dope; every use that needs one (WITH,
   a subscript that yields a row, SUBARRAY, equality, an open array
   formal) must supply it. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  OA  = ARRAY OF INTEGER;
  O2  = ARRAY OF ARRAY OF INTEGER;
  Row = ARRAY [0 .. 2] OF INTEGER;

CONST
  KO = OA {1, 2, 3, 4, 5};
  K2 = O2 {OA {1, 2, 3}, OA {4, 5, 6}};
  KR = O2 {Row {1, 2, 3}, Row {9, 8, 7}};
  KE = O2 {};

VAR
  n := 2;
  r := NEW (REF O2, 2, 3);

PROCEDURE P (s: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (s & " = " & Fmt.Int (i) & "\n");
  END P;

PROCEDURE Sum (READONLY a: OA): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO INC (s, a[i]) END;
    RETURN 100 * NUMBER (a) + s;
  END Sum;

PROCEDURE Sum2 (READONLY a: O2): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO INC (s, Sum (a[i])) END;
    RETURN 10000 * NUMBER (a) + s;
  END Sum2;

PROCEDURE Val2 (a: O2): INTEGER =
  BEGIN
    RETURN Sum2 (a);
  END Val2;

PROCEDURE With () =
  BEGIN
    WITH w = KO DO P ("with constant", Sum (w) + NUMBER (w)) END;
    WITH w = OA {n, n + 1, n + 2} DO P ("with constructor", Sum (w)) END;
    WITH w = K2 DO P ("with constant 2d", Sum2 (w) + w[1, 2]) END;
    WITH w = KO, v = SUBARRAY (w, 1, 3) DO P ("with subarray", Sum (v)) END;
  END With;

PROCEDURE Subscript () =
  BEGIN
    P ("row", Sum (K2[n - 1]));
    P ("row number", NUMBER (K2[n - 2]));
    P ("element", K2[n - 1, n]);
    P ("fixed rows", Sum (KR[n - 1]) + KR[0][n]);
    P ("constructor row", NUMBER (O2 {OA {n, 1, 3}, OA {2, n, 4}}[1]));
    P ("constructor element", O2 {OA {n, 1, 3}, OA {2, n, 4}}[1, 2]);
    P ("table", KO[n + 1]);
  END Subscript;

PROCEDURE Sub () =
  BEGIN
    P ("subarray constant", Sum (SUBARRAY (KO, n, 2)));
    P ("subarray constant 2d", Sum2 (SUBARRAY (K2, n - 1, 1)));
    P ("subarray constructor", Sum (SUBARRAY (OA {n, n + 1, n + 2}, 1, 2)));
  END Sub;

PROCEDURE Equal () =
  BEGIN
    FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO r[i, j] := 1 + 3 * i + j END END;
    P ("equal rows", ORD (r[1] = K2[1]) + 2 * ORD (r[0] = K2[1]));
    P ("equal arrays", ORD (r^ = K2) + 2 * ORD (r^ = KR));
  END Equal;

PROCEDURE Empty () =
  BEGIN
    P ("empty", Sum2 (KE) + Val2 (KE) + NUMBER (KE));
  END Empty;

BEGIN
  With ();
  Subscript ();
  Sub ();
  Equal ();
  Empty ();
END Main.
