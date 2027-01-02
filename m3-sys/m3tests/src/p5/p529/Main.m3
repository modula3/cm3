MODULE Main;

(* FIRST, LAST and NUMBER of an array: the array is evaluated if it is an open
   array and not if it is a fixed one (2.6.13), whether or not its length is
   known when compiling. *)

IMPORT Test;

TYPE
  Open  = ARRAY OF INTEGER;
  Rows  = ARRAY OF Open;
  Fixed = ARRAY [3..5] OF INTEGER;

CONST Const = Open {1, 2, 3};

VAR
  calls := 0;
  ref   := NEW (REF Open, 4);
  fixed := NEW (REF Fixed);
  rows  := NEW (REF Rows, 2, 5);

PROCEDURE Int (): INTEGER = BEGIN INC (calls); RETURN 1 END Int;
PROCEDURE Ref (): REF Open = BEGIN INC (calls); RETURN ref END Ref;
PROCEDURE FixedRef (): REF Fixed = BEGIN INC (calls); RETURN fixed END FixedRef;
PROCEDURE FixedResult (): Fixed = BEGIN INC (calls); RETURN fixed^ END FixedResult;

(* "value" is the result, and there were "n" calls in finding it. *)
PROCEDURE Check (value, expected, n: INTEGER) =
  BEGIN
    Test.checkI (value, expected);
    Test.checkI (calls, n);
    calls := 0;
  END Check;

(* The elements from FIRST to LAST, each evaluated once. *)
PROCEDURE Sum (READONLY a: Open): INTEGER =
  CONST Low = 0;
  VAR n := 0;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO INC (n, a[i]) END;
    Test.checkI (FIRST (a), Low);
    FOR i := FIRST (Ref ()^) TO LAST (Ref ()^) DO INC (n, ref[i]) END;
    RETURN n;
  END Sum;

BEGIN
  FOR i := FIRST (ref^) TO LAST (ref^) DO ref[i] := i END;

  Check (FIRST  (Open {Int (), 2, 3}), 0, 1);
  Check (LAST   (Open {Int (), 2, 3}), 2, 1);
  Check (NUMBER (Open {Int (), 2, 3}), 3, 1);
  Check (FIRST  (Open {Int (), Int ()}), 0, 2);
  Check (LAST   (Open {Int (), Int ()}), 1, 2);
  Check (NUMBER (Open {Int (), Int ()}), 2, 2);

  Check (FIRST  (Rows {Open {Int (), 2}, Open {3, Int ()}}), 0, 2);
  Check (LAST   (Rows {Open {Int (), 2}, Open {3, Int ()}}), 1, 2);
  Check (NUMBER (Rows {Open {Int (), 2}, Open {3, Int ()}}), 2, 2);
  (* rows whose length is known only when running *)
  EVAL Rows {Ref ()^, ref^};  Check (0, 0, 1);
  Check (FIRST  (Rows {Ref ()^, ref^, ref^}), 0, 1);
  Check (LAST   (Rows {Ref ()^, ref^, ref^}), 2, 1);
  Check (NUMBER (Rows {Ref ()^, ref^, ref^}), 3, 1);

  Check (FIRST  (Ref ()^), 0, 1);
  Check (LAST   (Ref ()^), 3, 1);
  Check (NUMBER (Ref ()^), 4, 1);
  Check (FIRST  (rows[Int ()]), 0, 1);
  Check (LAST   (rows[Int ()]), 4, 1);
  Check (NUMBER (rows[Int ()]), 5, 1);
  Check (FIRST  (SUBARRAY (Ref ()^, Int (), 2)), 0, 2);
  Check (LAST   (SUBARRAY (Ref ()^, Int (), 2)), 1, 2);
  Check (NUMBER (SUBARRAY (Ref ()^, Int (), 2)), 2, 2);
  Check (FIRST  (SUBARRAY (FixedRef ()^, Int (), 2)), 0, 2);

  Check (FIRST  (Const), 0, 0);
  Check (LAST   (Const), 2, 0);
  Check (NUMBER (Const), 3, 0);

  Check (FIRST  (FixedRef ()^), 3, 0);
  Check (LAST   (FixedRef ()^), 5, 0);
  Check (NUMBER (FixedRef ()^), 3, 0);
  Check (FIRST  (FixedResult ()), 3, 0);
  Check (LAST   (FixedResult ()), 5, 0);
  Check (NUMBER (FixedResult ()), 3, 0);
  Check (FIRST  (Fixed {Int (), ..}), 3, 0);
  Check (LAST   (Fixed {Int (), ..}), 5, 0);
  Check (NUMBER (Fixed {Int (), ..}), 3, 0);

  Check (Sum (Open {10, Int ()}), 17, 3);
  Test.done ();
END Main.
