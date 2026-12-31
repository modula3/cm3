(* Floating-point constants are folded in the target's format, whatever
   the host's EXTENDED (#1617).

   The compiler folded constants in its own EXTENDED.  One whose EXTENDED
   is binary64 read AMD64_LINUX's binary128 EXTENDED in binary64:
   Extended.MaxFinite and LAST (EXTENDED) became infinities, Extended.MinPos
   zero, and folded EXTENDED arithmetic lost 60 bits.  And no compiler
   rounded a folded REAL or LONGREAL to its type until it was emitted, so a
   constant computed from another was computed from a value with more
   bits than the type has: a binary128 host did that to LONGREAL too.

   Each check compares a folded constant with the same value computed at
   run time, so the expected output is the same file for every target,
   whatever its EXTENDED. *)

MODULE Main;

IMPORT IO, Extended, RealFloat, LongFloat, ExtendedFloat;

VAR failures := 0;

PROCEDURE Check (what: TEXT;  ok: BOOLEAN) =
  BEGIN
    IF ok
      THEN IO.Put ("ok   " & what & "\n");
      ELSE IO.Put ("FAIL " & what & "\n");  INC (failures);
    END;
  END Check;

(* the same value: equal, with the same sign *)

PROCEDURE SameR (a, b: REAL): BOOLEAN =
  BEGIN
    RETURN a = b AND RealFloat.Sign (a) = RealFloat.Sign (b);
  END SameR;

PROCEDURE SameL (a, b: LONGREAL): BOOLEAN =
  BEGIN
    RETURN a = b AND LongFloat.Sign (a) = LongFloat.Sign (b);
  END SameL;

PROCEDURE SameX (a, b: EXTENDED): BOOLEAN =
  BEGIN
    RETURN a = b AND ExtendedFloat.Sign (a) = ExtendedFloat.Sign (b);
  END SameX;

(*------------------------------------------------------------- EXTENDED ---*)

CONST
  XThird     = 1.0X0 / 3.0X0;
  XSum       = 0.1X0 + 0.2X0;
  XProd      = 0.1X0 * XThird;
  XDiff      = 0.1X0 - XThird;
  XChain     = XThird * 3.0X0 - 1.0X0;
  XBigThird  = Extended.MaxFinite / 3.0X0;
  XBigLess   = Extended.MaxFinite - Extended.MaxFinite / 2.0X0;
  XTinyHalf  = Extended.MinPos / 2.0X0;            (* a tie, to 0 *)
  XTiny3Half = Extended.MinPos * 3.0X0 / 2.0X0;    (* a tie, to 2 ulps *)
  XNormHalf  = Extended.MinPosNormal / 2.0X0;      (* subnormal, exact *)
  XNormBack  = XNormHalf * 2.0X0;
  XNegZero   = -0.0X0;
  XFromInt   = FLOAT (LAST (LONGINT), EXTENDED);
  XToLong    = FLOAT (XThird, LONGREAL);
  XToReal    = FLOAT (XThird, REAL);
  XFromLong  = FLOAT (0.1D0, EXTENDED);
  XMod       = 7.5X0 MOD 2.0X0;

VAR
  x1 := 1.0X0;  x2 := 2.0X0;  x3 := 3.0X0;  x01 := 0.1X0;  x02 := 0.2X0;
  xmax := Extended.MaxFinite;  xmin := Extended.MinPos;
  xnorm := Extended.MinPosNormal;  xzero := 0.0X0;
  lmax := LAST (LONGINT);

PROCEDURE CheckExtended () =
  VAR third, t: EXTENDED;
  BEGIN
    third := x1 / x3;
    Check ("EXTENDED: LAST is Extended.MaxFinite",
           LAST (EXTENDED) = Extended.MaxFinite);
    Check ("EXTENDED: FIRST is -Extended.MaxFinite",
           FIRST (EXTENDED) = -Extended.MaxFinite);
    Check ("EXTENDED: MaxFinite is finite", xmax - xmax = xzero);
    Check ("EXTENDED: MaxFinite at run time", SameX (Extended.MaxFinite, xmax));
    Check ("EXTENDED: MinPos is not zero", xmin > xzero);
    Check ("EXTENDED: MinPos at run time", SameX (Extended.MinPos, xmin));
    Check ("EXTENDED: MinPosNormal at run time",
           SameX (Extended.MinPosNormal, xnorm));
    Check ("EXTENDED: 1/3", SameX (XThird, third));
    Check ("EXTENDED: 0.1 + 0.2", SameX (XSum, x01 + x02));
    Check ("EXTENDED: 0.1 * 1/3", SameX (XProd, x01 * third));
    Check ("EXTENDED: 0.1 - 1/3", SameX (XDiff, x01 - third));
    t := third * x3;
    Check ("EXTENDED: 1/3 * 3 - 1", SameX (XChain, t - x1));
    Check ("EXTENDED: MaxFinite / 3", SameX (XBigThird, xmax / x3));
    t := xmax / x2;
    Check ("EXTENDED: MaxFinite - MaxFinite / 2", SameX (XBigLess, xmax - t));
    Check ("EXTENDED: MinPos / 2", SameX (XTinyHalf, xmin / x2));
    Check ("EXTENDED: MinPos / 2 is zero", XTinyHalf = xzero);
    t := xmin * x3;
    Check ("EXTENDED: MinPos * 3 / 2", SameX (XTiny3Half, t / x2));
    Check ("EXTENDED: MinPos * 3 / 2 is MinPos * 2", XTiny3Half = xmin * x2);
    Check ("EXTENDED: MinPosNormal / 2", SameX (XNormHalf, xnorm / x2));
    Check ("EXTENDED: MinPosNormal / 2 * 2",
           SameX (XNormBack, Extended.MinPosNormal));
    Check ("EXTENDED: -0.0", SameX (XNegZero, -xzero));
    Check ("EXTENDED: FLOAT (LAST (LONGINT))",
           SameX (XFromInt, FLOAT (lmax, EXTENDED)));
    Check ("EXTENDED: FLOAT (1/3, LONGREAL)",
           SameL (XToLong, FLOAT (third, LONGREAL)));
    Check ("EXTENDED: FLOAT (1/3, REAL)", SameR (XToReal, FLOAT (third, REAL)));
    Check ("EXTENDED: FLOAT (0.1D0)", SameX (XFromLong, FLOAT (l01, EXTENDED)));
    Check ("EXTENDED: 7.5 MOD 2.0", SameX (XMod, 1.5X0));
    Check ("EXTENDED: FLOOR (-2.5)", FLOOR (-2.5X0) = -3);
    Check ("EXTENDED: CEILING (2.1)", CEILING (2.1X0) = 3);
    Check ("EXTENDED: TRUNC (-2.7)", TRUNC (-2.7X0) = -2);
    Check ("EXTENDED: ROUND (2.5), ROUND (3.5)",
           ROUND (2.5X0) = 2 AND ROUND (3.5X0) = 4);
    Check ("EXTENDED: ROUND (MaxFinite / MaxFinite * 7.5)",
           ROUND (Extended.MaxFinite / Extended.MaxFinite * 7.5X0) = 8);
  END CheckExtended;

(*------------------------------------------------------------- LONGREAL ---*)

CONST
  LThird   = 1.0D0 / 3.0D0;
  LSum     = 0.1D0 + 0.2D0;
  LChain   = 1.0D0 / 3.0D0 - 0.33333333333333333D0;
  LBig     = LAST (LONGREAL) / 3.0D0;
  LTiny    = 4.9406564584124654D-324 * 3.0D0 / 2.0D0;
  LFromInt = FLOAT (LAST (LONGINT), LONGREAL);
  LToReal  = FLOAT (LThird, REAL);
  LMod     = 7.5D0 MOD 2.0D0;

VAR
  l1 := 1.0D0;  l2 := 2.0D0;  l3 := 3.0D0;  l01 := 0.1D0;  l02 := 0.2D0;
  lthird := 0.33333333333333333D0;  llast := LAST (LONGREAL);
  ltiny := 4.9406564584124654D-324;

PROCEDURE CheckLongreal () =
  VAR third, t: LONGREAL;
  BEGIN
    third := l1 / l3;
    Check ("LONGREAL: 1/3", SameL (LThird, third));
    Check ("LONGREAL: 0.1 + 0.2", SameL (LSum, l01 + l02));
    Check ("LONGREAL: 1/3 - 0.33333333333333333", SameL (LChain, third - lthird));
    Check ("LONGREAL: LAST / 3", SameL (LBig, llast / l3));
    t := ltiny * l3;
    Check ("LONGREAL: MinPos * 3 / 2", SameL (LTiny, t / l2));
    Check ("LONGREAL: FLOAT (LAST (LONGINT))",
           SameL (LFromInt, FLOAT (lmax, LONGREAL)));
    Check ("LONGREAL: FLOAT (1/3, REAL)", SameR (LToReal, FLOAT (third, REAL)));
    Check ("LONGREAL: 7.5 MOD 2.0", SameL (LMod, 1.5D0));
  END CheckLongreal;

(*----------------------------------------------------------------- REAL ---*)

CONST
  RThird   = 1.0 / 3.0;
  RSum     = 0.1 + 0.2;
  RChain   = 1.0 / 3.0 - 0.33333333;
  RBig     = LAST (REAL) / 3.0;
  RTiny    = 1.40129846E-45 * 3.0 / 2.0;
  RFromInt = FLOAT (16_1000001000000001L, REAL);   (* 2^60 + 2^36 + 1 *)
  RMod     = 7.5 MOD 2.0;

VAR
  r1 := 1.0;  r2 := 2.0;  r3 := 3.0;  r01 := 0.1;  r02 := 0.2;
  rthird := 0.33333333;  rlast := LAST (REAL);  rtiny := 1.40129846E-45;
  rint := 16_1000001000000001L;

PROCEDURE CheckReal () =
  VAR third, t: REAL;
  BEGIN
    third := r1 / r3;
    Check ("REAL: 1/3", SameR (RThird, third));
    Check ("REAL: 0.1 + 0.2", SameR (RSum, r01 + r02));
    Check ("REAL: 1/3 - 0.33333333", SameR (RChain, third - rthird));
    Check ("REAL: LAST / 3", SameR (RBig, rlast / r3));
    t := rtiny * r3;
    Check ("REAL: MinPos * 3 / 2", SameR (RTiny, t / r2));
    Check ("REAL: FLOAT (2^60 + 2^36 + 1), rounded once",
           SameR (RFromInt, FLOAT (rint, REAL)));
    Check ("REAL: 7.5 MOD 2.0", SameR (RMod, 1.5));
  END CheckReal;

BEGIN
  CheckExtended ();
  CheckLongreal ();
  CheckReal ();
  IF failures = 0
    THEN IO.Put ("all ok\n");
    ELSE IO.Put ("failures\n");
  END;
END Main.
