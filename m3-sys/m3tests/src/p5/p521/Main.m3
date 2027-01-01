MODULE Main;

(* SUBARRAY of an array that is not a designator: a function's result or a
   constructor, with bounds known only at run time.  The compiler failed on
   the function's result.  WITH makes an alias of such a subarray, whose
   elements are in a temporary: statements in its body must not reuse it. *)

IMPORT Test;

TYPE
  A4 = ARRAY [0..3] OF INTEGER;
  OA = ARRAY OF INTEGER;

VAR n := 2;  one := 1;

PROCEDURE Num (READONLY a: OA): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO s := s * 100 + a[i] END;
    RETURN s;
  END Num;

PROCEDURE ByValue (<*NOWARN*> a: OA): INTEGER =
  BEGIN
    INC (a[0]);
    RETURN Num (a);
  END ByValue;

PROCEDURE F (k: INTEGER): A4 =
  BEGIN
    RETURN A4 {k, k + 1, k + 2, k + 3};
  END F;

PROCEDURE Arguments () =
  VAR b: ARRAY [0..1] OF INTEGER;
  BEGIN
    Test.checkI (Num (SUBARRAY (F (20), one, n)), 2122);
    Test.checkI (Num (SUBARRAY (F (20), 0, n + 1)), 202122);
    Test.checkI (Num (SUBARRAY (F (20), 4, 0)), 0);
    Test.checkI (ByValue (SUBARRAY (F (30), one, n)), 3232);
    Test.checkI (Num (SUBARRAY (SUBARRAY (F (40), one, 3), one, n)), 4243);
    Test.checkI (Num (SUBARRAY (A4 {n, n + 1, n + 2, n + 3}, one, n)), 304);
    b := SUBARRAY (F (50), n, 2);
    Test.checkI (Num (b), 5253);
    Test.checkI (NUMBER (SUBARRAY (F (1), one, n)), 2);
    Test.check (SUBARRAY (F (60), one, n) = SUBARRAY (F (61), 0, n));
  END Arguments;

PROCEDURE Aliases () =
  BEGIN
    WITH w = SUBARRAY (F (5), one, n) DO
      Test.checkI (Num (w), 607);
      Test.checkI (Num (F (70)), 70717273);
      Test.checkI (Num (SUBARRAY (F (80), 0, n + 1)), 808182);
      Test.checkI (Num (w), 607);
      WITH v = SUBARRAY (F (7), 0, n) DO
        Test.checkI (Num (F (30)), 30313233);
        Test.checkI (Num (w), 607);
        Test.checkI (Num (v), 708);
      END;
      Test.checkI (Num (F (90)), 90919293);
      Test.checkI (Num (w), 607);
    END;
    WITH w = SUBARRAY (A4 {n, n + 1, n + 2, n + 3}, one, n) DO
      Test.checkI (Num (SUBARRAY (A4 {n + 7, n + 8, n, n}, one, n)), 1002);
      Test.checkI (Num (A4 {n + 50, n, n + 50, n}), 52025202);
      Test.checkI (Num (w), 304);
    END;
    WITH w = OA {n, n + 1, n, n + 1} DO
      Test.checkI (Num (OA {n + 60, n, n + 60, n}), 62026202);
      Test.checkI (Num (w), 2030203);
    END;
  END Aliases;

PROCEDURE Early (stop: BOOLEAN): INTEGER =
  (* leaves the WITH before its end *)
  BEGIN
    FOR i := 1 TO 3 DO
      WITH w = SUBARRAY (F (i), one, n) DO
        IF stop AND i = 2 THEN RETURN Num (w) END;
        IF i = 3 THEN EXIT END;
        EVAL Num (F (i + 10));
        Test.checkI (Num (w), (i + 1) * 100 + i + 2);
      END;
    END;
    RETURN Num (SUBARRAY (F (70), one, n));
  END Early;

BEGIN
  Arguments ();
  Aliases ();
  Test.checkI (Early (TRUE), 304);
  Test.checkI (Early (FALSE), 7172);
  Test.done ();
END Main.
