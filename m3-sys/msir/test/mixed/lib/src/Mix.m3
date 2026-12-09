MODULE Mix;

REVEAL T = Public BRANDED "Mix.T" OBJECT
  OVERRIDES
    get := Get;
    sum := Sum;
  END;

PROCEDURE MkR (a: INTEGER;  b: LONGREAL): R =
  BEGIN
    RETURN R {a, b, ARRAY [0 .. 2] OF CHAR {'x', 'y', 'z'}};
  END MkR;

PROCEDURE AddR (x, y: R): R =
  BEGIN
    x.a := x.a + y.a;        (* x is the callee's own copy *)
    x.b := x.b + y.b;
    x.c[0] := y.c[2];
    RETURN x;
  END AddR;

PROCEDURE Rev (a: A): A =
  VAR r: A;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO r[LAST (a) - i] := a[i] END;
    a[0] := -1;
    RETURN r;
  END Rev;

PROCEDURE Union (s, t: S): S =
  BEGIN
    RETURN s + t;
  END Union;

PROCEDURE Ext (x: EXTENDED;  r: R): EXTENDED =
  BEGIN
    RETURN x * FLOAT (r.a, EXTENDED) + FLOAT (r.b, EXTENDED);
  END Ext;

PROCEDURE Get (self: T;  r: R): R =
  BEGIN
    r.a := r.a + self.n;
    RETURN r;
  END Get;

PROCEDURE Sum (<*UNUSED*> self: T;  a: A): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO s := s + a[i] END;
    RETURN s;
  END Sum;

PROCEDURE NewT (n: INTEGER): T =
  BEGIN
    RETURN NEW (T, n := n);
  END NewT;

PROCEDURE CallGet (t: Public;  r: R): R =
  BEGIN
    RETURN t.get (t.get (r));
  END CallGet;

PROCEDURE Check (r: R): R RAISES {Boom} =
  BEGIN
    IF r.a < 0 THEN RAISE Boom (r.a) END;
    r.a := r.a * 2;
    RETURN r;
  END Check;

PROCEDURE Through (f: F;  r: R): R RAISES {Boom} =
  VAR s: R;
  BEGIN
    TRY
      s := f (r);
    FINALLY
      INC (finallies);
    END;
    RETURN s;
  END Through;

PROCEDURE Nested (k: INTEGER;  r: R): R RAISES {Boom} =
  PROCEDURE Add (q: R): R =
    BEGIN
      q.a := q.a + k;
      RETURN q;
    END Add;
  BEGIN
    RETURN Twice (Add, r);
  END Nested;

PROCEDURE Twice (f: F;  r: R): R RAISES {Boom} =
  BEGIN
    RETURN f (f (r));
  END Twice;

VAR finallies := 0;

BEGIN
END Mix.
