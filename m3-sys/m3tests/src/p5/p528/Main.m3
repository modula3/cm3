MODULE Main;

(* Fixed arrays whose rows are padded, as three elements of four bits are in
   two bytes, given the value of an open array, whose rows lie side by side:
   by a constant or a constructor, in an initial value, a field's default and
   an assignment. *)

IMPORT Test;

TYPE
  B4 = BITS 4 FOR [0..15];
  R3 = ARRAY [0..2] OF B4;
  OB = ARRAY OF B4;
  T  = ARRAY [0..1] OF R3;

CONST Rows = ARRAY OF OB {OB {1, 2, 3}, OB {4, 5, 6}};

TYPE
  Defaults = RECORD
    q: T := Rows;
    r: T := ARRAY OF OB {OB {9, 8, 7}, OB {6, 5, 4}};
  END;

VAR
  gq: T := Rows;
  gr: T := ARRAY OF OB {OB {1, 2, 3}, OB {4, 5, 6}};

(* The elements as decimal digits. *)
PROCEDURE Digits (READONLY a: T): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO n := 10 * n + a[i][j] END END;
    RETURN n;
  END Digits;

PROCEDURE Check (i: INTEGER) =
  VAR
    q: T := Rows;
    r: T := ARRAY OF OB {OB {1, i, 3}, OB {4, 5, 6}};
    d: Defaults;
  BEGIN
    Test.checkI (Digits (gq), 123456);
    Test.checkI (Digits (gr), 123456);
    Test.checkI (Digits (q), 123456);
    Test.checkI (Digits (r), 103456 + 10000 * i);
    Test.checkI (Digits (d.q), 123456);
    Test.checkI (Digits (d.r), 987654);
    r := ARRAY OF OB {OB {7, 7, i}, OB {i, 7, 7}};
    Test.checkI (Digits (r), 770077 + 1100 * i);
    q := ARRAY OF OB {OB {1, 1, 1}, OB {2, 2, 2}};
    Test.checkI (Digits (q), 111222);
    q := Rows;
    Test.checkI (Digits (q), 123456);
  END Check;

BEGIN
  Check (2);
  Check (9);
  Test.done ();
END Main.
