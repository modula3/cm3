(* The program unit of the mixed-back-end link test (run-mixed.sh).  It and
   the library unit Mix may be built by different back ends; every call
   between them passes or returns a record, an array or a wide set by
   value, through a direct call, a procedure value, a nested procedure or a
   method, some of them raising an exception through the other unit. *)

MODULE Main;
IMPORT Mix, IO, Fmt;

TYPE U = Mix.T OBJECT OVERRIDES get := MyGet END;

PROCEDURE MyGet (self: U;  r: Mix.R): Mix.R =
  BEGIN
    r.a := r.a * 10 + self.n;
    r.c[1] := 'U';
    RETURN r;
  END MyGet;

PROCEDURE PR (READONLY r: Mix.R): TEXT =
  BEGIN
    RETURN Fmt.Int (r.a) & " " & Fmt.LongReal (r.b) & " "
           & Fmt.Char (r.c[0]) & Fmt.Char (r.c[1]) & Fmt.Char (r.c[2]);
  END PR;

PROCEDURE PA (READONLY a: Mix.A): TEXT =
  VAR t := "";
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO t := t & Fmt.Int (a[i]) & " " END;
    RETURN t;
  END PA;

PROCEDURE PS (READONLY s: Mix.S): TEXT =
  VAR t := "";
  BEGIN
    FOR i := FIRST (Mix.Elt) TO LAST (Mix.Elt) DO
      IF i IN s THEN t := t & Fmt.Int (i) & " " END;
    END;
    RETURN t;
  END PS;

PROCEDURE Neg (r: Mix.R): Mix.R RAISES {Mix.Boom} =
  BEGIN
    r.a := -r.a;
    RETURN Mix.Check (r);
  END Neg;

PROCEDURE Local (k: INTEGER): Mix.R =
  VAR base := Mix.MkR (k, 0.5D0);
  PROCEDURE Bump (r: Mix.R): Mix.R =
    BEGIN
      r.a := r.a + base.a;
      r.b := r.b + base.b;
      RETURN r;
    END Bump;
  BEGIN
    TRY
      RETURN Mix.Twice (Bump, Mix.MkR (1, 1.0D0));
    EXCEPT Mix.Boom => RETURN base;
    END;
  END Local;

VAR
  r := Mix.MkR (3, 1.25D0);
  q: Mix.R;
  a := Mix.A {1, 2, 3, 4, 5};
  s := Mix.S {1, 64, 130, 199};
  t := Mix.S {2, 65, 131};
  o := Mix.NewT (7);
  u := NEW (U, n := 4);
BEGIN
  IO.Put (PR (r) & "\n");
  q := Mix.AddR (r, Mix.MkR (10, 2.0D0));
  IO.Put (PR (q) & " / " & PR (r) & "\n");
  IO.Put (PA (Mix.Rev (a)) & "/ " & PA (a) & "\n");
  IO.Put (PS (Mix.Union (s, t)) & "\n");
  IO.Put (Fmt.Extended (Mix.Ext (2.0x0, r)) & "\n");
  IO.Put (PR (Mix.CallGet (o, r)) & " " & PR (Mix.CallGet (u, r)) & "\n");
  IO.Put (PR (o.get (r)) & " " & PR (u.get (r)) & " "
          & Fmt.Int (u.sum (a)) & "\n");
  IO.Put (PR (Local (100)) & "\n");
  TRY
    IO.Put (PR (Mix.Nested (5, r)) & "\n");
    IO.Put (PR (Mix.Through (Mix.Check, r)) & "\n");
    IO.Put (PR (Mix.Through (Neg, r)) & "\n");
  EXCEPT
  | Mix.Boom (n) => IO.Put ("Boom " & Fmt.Int (n) & "\n");
  END;
END Main.
