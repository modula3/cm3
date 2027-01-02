MODULE Main;

(* Constants and constructors of open array types, in every place that takes
   an array: what each use sees are the elements and lengths of its type,
   whatever the layout of the constant.  The elements are integers, texts,
   sets of more than a word, whose size is not a power of two, and packed
   elements of less than a byte. *)

IMPORT Test, Text;

TYPE
  S  = SET OF [0..190];
  A3 = ARRAY [0..2] OF INTEGER;
  B4 = BITS 4 FOR [0..15];
  OB = ARRAY OF B4;

CONST
  Tab   = ARRAY OF INTEGER {3, 1, 4, 1};
  Names = ARRAY OF TEXT {"a", "bb", "ccc"};
  Sets  = ARRAY OF S {S {1, 190}, S {64, 100}, S {5}};
  Two: ARRAY OF ARRAY OF INTEGER = ARRAY OF A3 {A3 {1, 2, 3}, A3 {4, 5, 6}};
  Rows  = ARRAY OF OB {OB {1, 2, 3}, OB {4, 5, 6}};
  None  = ARRAY OF ARRAY OF INTEGER {};
  Hole  = ARRAY OF ARRAY OF INTEGER {ARRAY OF INTEGER {}};

TYPE
  Defaults = RECORD
    a: A3                       := ARRAY OF INTEGER {4, 5, 6};
    t: ARRAY [0..2] OF TEXT     := Names;
  END;

VAR calls := 0;

PROCEDURE Id (i: INTEGER): INTEGER = BEGIN INC (calls); RETURN i END Id;

(* The elements as decimal digits. *)
PROCEDURE Ints (READONLY a: ARRAY OF INTEGER): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO n := 10 * n + a[i] END;
    RETURN n;
  END Ints;

PROCEDURE IntsByValue (a: ARRAY OF INTEGER): INTEGER =
  BEGIN
    IF NUMBER (a) > 0 THEN INC (a[0]) END;
    RETURN Ints (a);
  END IntsByValue;

PROCEDURE Ints2 (READONLY a: ARRAY OF ARRAY OF INTEGER): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO n := 10000 * n + Ints (a[i]) END;
    RETURN n;
  END Ints2;

PROCEDURE Ints2ByValue (a: ARRAY OF ARRAY OF INTEGER): INTEGER =
  BEGIN
    FOR i := 0 TO LAST (a) DO INC (a[i][0]) END;
    RETURN Ints2 (a);
  END Ints2ByValue;

PROCEDURE Bits (READONLY a: ARRAY OF OB): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO 2 DO n := 10 * n + a[i][j] END;
    END;
    RETURN n;
  END Bits;

PROCEDURE BitsByValue (a: ARRAY OF OB): INTEGER =
  BEGIN
    a[1][0] := 9;
    RETURN Bits (a);
  END BitsByValue;

PROCEDURE Sum (READONLY s: S): INTEGER =
  VAR n := 0;
  BEGIN
    FOR e := 0 TO 190 DO IF e IN s THEN INC (n, e) END END;
    RETURN n;
  END Sum;

PROCEDURE CheckSets (READONLY a: ARRAY OF S;  s0, s1, s2: INTEGER) =
  BEGIN
    Test.checkI (NUMBER (a), 3);
    Test.checkI (Sum (a[0]), s0);
    Test.checkI (Sum (a[1]), s1);
    Test.checkI (Sum (a[2]), s2);
  END CheckSets;

PROCEDURE SetsByValue (a: ARRAY OF S) =
  BEGIN
    CheckSets (a, 191, 164, 5);
    a[1] := S {7};
    CheckSets (a, 191, 7, 5);
  END SetsByValue;

PROCEDURE Join (READONLY a: ARRAY OF TEXT): TEXT =
  VAR t := "";
  BEGIN
    FOR i := 0 TO LAST (a) DO t := t & a[i] END;
    RETURN t;
  END Join;

PROCEDURE Result (i: INTEGER): A3 =
  BEGIN
    IF i = 0 THEN RETURN SUBARRAY (Tab, 1, 3) END;
    RETURN ARRAY OF INTEGER {i, 2, 3};
  END Result;

VAR
  gs: ARRAY [0..2] OF S    := Sets;
  gt: ARRAY [0..2] OF TEXT := Names;

PROCEDURE CheckUses () =
  BEGIN
    Test.checkI (Tab[Id (2)], 4);
    Test.checkI (Two[Id (1)][Id (2)], 6);
    Test.checkI (SUBARRAY (Two[1], 1, 2)[Id (0)], 5);
    Test.checkI (Rows[Id (1)][Id (1)], 5);
    Test.checkI (ARRAY OF INTEGER {Id (4), 5, 6}[Id (1)], 5);
    Test.check (Text.Equal (Names[Id (1)], "bb"));
    Test.check (Text.Equal (Join (Names), "abbccc"));
    Test.checkI (NUMBER (Two), 2);  Test.checkI (NUMBER (Two[0]), 3);
    Test.checkI (NUMBER (ARRAY OF INTEGER {1, 2}), 2);
    Test.checkI (NUMBER (None), 0);
    Test.checkI (NUMBER (Hole), 1);  Test.checkI (NUMBER (Hole[0]), 0);

    Test.checkI (Ints (Tab), 3141);
    Test.checkI (IntsByValue (Tab), 4141);
    Test.checkI (IntsByValue (Tab), 4141);
    Test.checkI (IntsByValue (ARRAY OF INTEGER {}), 0);
    Test.checkI (Ints2 (Two), 1230456);
    Test.checkI (Ints2ByValue (Two), 2230556);
    Test.checkI (Ints2 (Two), 1230456);
    Test.checkI (Ints2 (None), 0);  Test.checkI (Ints2 (Hole), 0);
    Test.checkI (Bits (Rows), 123456);
    Test.checkI (BitsByValue (Rows), 123956);
    Test.checkI (Bits (ARRAY OF OB {OB {Id (1), 2, 3}, OB {7, 8, 9}}), 123789);

    CheckSets (Sets, 191, 164, 5);
    CheckSets (gs, 191, 164, 5);
    CheckSets (ARRAY OF S {S {Id (9)}, S {190}, S {3}}, 9, 190, 3);
    SetsByValue (Sets);
    SetsByValue (gs);
    Test.check (Text.Equal (Join (gt), "abbccc"));
    Test.checkI (Ints (Result (0)), 141);
    Test.checkI (Ints (Result (7)), 723);
  END CheckUses;

PROCEDURE CheckLocals (i: INTEGER) =
  VAR
    a : ARRAY [0..3] OF INTEGER := Tab;
    b : A3                      := ARRAY OF INTEGER {i, 2, 3};
    d : Defaults;
    h := NEW (REF ARRAY OF INTEGER, 3);
    hh := NEW (REF ARRAY OF ARRAY OF INTEGER, 2, 3);
    hs := NEW (REF ARRAY OF S, 3);
  BEGIN
    Test.checkI (Ints (a), 3141);  Test.checkI (Ints (b), 100 * i + 23);
    Test.checkI (Ints (d.a), 456);  Test.check (Text.Equal (Join (d.t), "abbccc"));

    h^ := ARRAY OF INTEGER {i, 2, 4};  Test.checkI (Ints (h^), 100 * i + 24);
    h^ := SUBARRAY (Tab, 0, 3);        Test.checkI (Ints (h^), 314);
    hh^ := Two;                        Test.checkI (Ints2 (hh^), 1230456);
    Test.check (Two = hh^);            Test.check (Tab = a);
    Test.check (h^ = ARRAY OF INTEGER {3, 1, 4});
    Test.check (ARRAY OF INTEGER {1, i} # ARRAY OF INTEGER {1, i, 3});
    Test.check (Rows = ARRAY OF OB {OB {1, 2, 3}, OB {4, 5, 6}});
    Test.check (Rows # ARRAY OF OB {OB {1, 2, 3}, OB {4, i, 6}});

    hs^ := Sets;  CheckSets (hs^, 191, 164, 5);
    hs^ := gs;    CheckSets (hs^, 191, 164, 5);
    gs := hs^;    CheckSets (gs, 191, 164, 5);
    Test.checkI (Sum (SUBARRAY (hs^, 1, 2)[1]), 5);

    WITH w = ARRAY OF INTEGER {i, 9, 9}, x = Tab, y = Two[1], z = Rows DO
      Test.checkI (Ints (w), 100 * i + 99);  Test.checkI (NUMBER (w), 3);
      Test.checkI (x[2], 4);  Test.checkI (y[1], 5);  Test.checkI (Bits (z), 123456);
    END;

    (* rows that are constants, constructors and arrays on the heap *)
    Test.checkI (Ints2 (ARRAY OF ARRAY OF INTEGER {h^, ARRAY OF INTEGER {i, 1, 1}}),
                 3140011 + 100 * i);
    Test.checkI (Ints2 (ARRAY OF ARRAY OF INTEGER {SUBARRAY (Tab, 1, 3), h^}),
                 1410314);
    Test.checkI (Ints2ByValue (ARRAY OF ARRAY OF INTEGER {Tab, Tab}), 41414141);
  END CheckLocals;

BEGIN
  CheckUses ();
  CheckLocals (2);
  Test.checkI (calls, 11);
  CheckUses ();
  Test.done ();
END Main.
