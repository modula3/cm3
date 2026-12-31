MODULE X;

(* Three procedures raise E.  The box's typecell must be fetched in each
   of them, not reused from the first. *)

PROCEDURE A (k: INTEGER) RAISES {E} =
  BEGIN
    IF k > 0 THEN RAISE E (R {k, 1.5D0}) END;
  END A;

PROCEDURE B (x: LONGREAL;  k: INTEGER) RAISES {E} =
  VAR y := x * 2.0D0;  n := k * 3;
  BEGIN
    IF y > 1.0D0 AND n > 0 THEN y := y + 1.0D0 END;
    IF n > 0 THEN RAISE E (R {n, y}) END;
  END B;

PROCEDURE C (READONLY a: ARRAY OF INTEGER) RAISES {E} =
  VAR s := 0;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO INC (s, a[i]) END;
    RAISE E (R {s, FLOAT (NUMBER (a), LONGREAL)});
  END C;

BEGIN
END X.
