(* Range checks of LONGINTs against bounds past the range of a 32-bit INTEGER:
   low, high and both, at each bound and one past it.  And the initial value of
   a variable whose type has no zero, packed or not.  And the argument of an
   exception, which goes by reference if it is wider than an address. *)

MODULE Main;
IMPORT Fmt, IO, RuntimeError;

CONST
  Hi = 16_100000000L;
  L31 = 16_80000000L;

TYPE
  A = [0L .. Hi];                       (* the high bound past INTEGER *)
  B = [Hi - 1L .. Hi + 1L];             (* both *)
  C = [-Hi .. 5L];                      (* the low bound *)
  D = [-Hi .. Hi];
  E = [L31 .. LAST (LONGINT)];          (* checked below only *)
  F = [FIRST (LONGINT) .. -L31 - 1L];   (* checked above only *)
  G = [-5L .. 5L];
  Sub = {A, B, C, D, E, F, G};

VAR failures := 0;

PROCEDURE Initial () =
  VAR
    b: B;  f: F;  x: BITS 64 FOR B;
    r: RECORD y: BITS 24 FOR [70000 .. 70009];  z: BITS 8 FOR [3 .. 9] END;
  BEGIN
    IF b < FIRST (B) OR b > LAST (B) OR f > LAST (F)
      OR x < FIRST (B) OR x > LAST (B)
      OR r.y < 70000 OR r.y > 70009 OR r.z < 3 OR r.z > 9 THEN
      INC (failures);
      IO.Put ("initial " & Fmt.LongInt (b) & " " & Fmt.LongInt (f) & " "
              & Fmt.LongInt (x) & " " & Fmt.Int (r.y) & " " & Fmt.Int (r.z)
              & "\n");
    END;
  END Initial;

PROCEDURE Assign (s: Sub;  x: LONGINT): LONGINT RAISES {RuntimeError.E} =
  VAR a: A;  b: B;  c: C;  d: D;  e: E;  f: F;  g: G;
  BEGIN
    CASE s OF
    | Sub.A => a := x;  RETURN a;
    | Sub.B => b := x;  RETURN b;
    | Sub.C => c := x;  RETURN c;
    | Sub.D => d := x;  RETURN d;
    | Sub.E => e := x;  RETURN e;
    | Sub.F => f := x;  RETURN f;
    | Sub.G => g := x;  RETURN g;
    END;
  END Assign;

EXCEPTION Arg (A);

PROCEDURE Raise (x: LONGINT) RAISES {Arg, RuntimeError.E} =
  BEGIN RAISE Arg (x) END Raise;

PROCEDURE TryRaise (x: LONGINT;  ok: BOOLEAN) =
  VAR y := -1L;  raised := FALSE;
  BEGIN
    TRY Raise (x) EXCEPT Arg (a) => y := a | RuntimeError.E => raised := TRUE END;
    IF raised = ok OR ok AND y # x THEN
      INC (failures);
      IO.Put ("RAISE of " & Fmt.LongInt (x));
      IF ok THEN IO.Put (" not accepted\n") ELSE IO.Put (" accepted\n") END;
    END;
  END TryRaise;

PROCEDURE Try (s: Sub;  x: LONGINT;  ok: BOOLEAN) =
  VAR y: LONGINT;  raised := FALSE;
  BEGIN
    TRY y := Assign (s, x) EXCEPT RuntimeError.E => raised := TRUE END;
    IF raised = ok OR ok AND y # x THEN
      INC (failures);
      IO.Put ("subrange " & Fmt.Int (ORD (s)) & ", " & Fmt.LongInt (x));
      IF ok THEN IO.Put (" not accepted\n") ELSE IO.Put (" accepted\n") END;
    END;
  END Try;

PROCEDURE Bounds (s: Sub;  lo, hi: LONGINT) =
  BEGIN
    Try (s, lo, TRUE);  Try (s, hi, TRUE);
    IF lo # FIRST (LONGINT) THEN
      Try (s, lo - 1L, FALSE);  Try (s, FIRST (LONGINT), FALSE);
    END;
    IF hi # LAST (LONGINT) THEN
      Try (s, hi + 1L, FALSE);  Try (s, LAST (LONGINT), FALSE);
    END;
  END Bounds;

BEGIN
  Bounds (Sub.A, FIRST (A), LAST (A));
  Bounds (Sub.B, FIRST (B), LAST (B));
  Bounds (Sub.C, FIRST (C), LAST (C));
  Bounds (Sub.D, FIRST (D), LAST (D));
  Bounds (Sub.E, FIRST (E), LAST (E));
  Bounds (Sub.F, FIRST (F), LAST (F));
  Bounds (Sub.G, FIRST (G), LAST (G));
  Try (Sub.A, 16_1FFFFFFFFL, FALSE);
  Try (Sub.A, 1L, TRUE);  Try (Sub.C, 0L, TRUE);  Try (Sub.D, 0L, TRUE);
  Try (Sub.G, Hi, FALSE);  Try (Sub.G, -Hi, FALSE);
  TryRaise (LAST (A), TRUE);  TryRaise (LAST (A) + 1L, FALSE);  TryRaise (-1L, FALSE);
  Initial ();
  IF failures = 0 THEN IO.Put ("OK\n") END;
END Main.
