GENERIC MODULE FloatMod (Real);
IMPORT Fmt;
FROM Help IMPORT Chk, Done;

TYPE T = Real.T;

CONST
  Zero = FLOAT (0.0, T);
  One  = FLOAT (1.0, T);
  Two  = FLOAT (2.0, T);
  Half = FLOAT (0.5, T);
  Qtr  = FLOAT (0.25, T);
  P31  = FLOAT (2147483648.0d0, T);
  P32  = P31 * Two;
  P53  = FLOAT (9007199254740992.0d0, T);
  P62  = P31 * P31;
  P63  = P62 * Two;
  P64  = P63 * Two;
  P80  = P64 * FLOAT (65536.0, T);
  Big  = FLOAT (1.0d30, T);
  Seven = FLOAT (7.0, T);

VAR
  type : TEXT;
  calls := 0;
  zero := Zero;
  low, high, sum: T;   (* in memory, so rounded to T *)

PROCEDURE Mod (x, y: T): T =
  BEGIN
    RETURN x MOD y;
  END Mod;

PROCEDURE Check (what: TEXT;  x, y, const, want: T) =
  (* 'const' is x MOD y, of constants *)
  VAR r := Mod (x, y);
  BEGIN
    Chk (type, what & ", constants", const = want, FLOAT (const, LONGREAL));
    Chk (type, what & ", variables", r = want, FLOAT (r, LONGREAL));
  END Check;

PROCEDURE Small () =
  BEGIN
    Check (" 5.5 MOD  2",  FLOAT (5.5, T),  Two,  FLOAT (5.5, T) MOD Two,   FLOAT (1.5, T));
    Check ("-5.5 MOD  2", -FLOAT (5.5, T),  Two, (-FLOAT (5.5, T)) MOD Two, Half);
    Check (" 5.5 MOD -2",  FLOAT (5.5, T), -Two,  FLOAT (5.5, T) MOD (-Two), -Half);
    Check ("-5.5 MOD -2", -FLOAT (5.5, T), -Two, (-FLOAT (5.5, T)) MOD (-Two), -FLOAT (1.5, T));
    Check (" 6 MOD 2",     FLOAT (6.0, T),  Two,  FLOAT (6.0, T) MOD Two,   Zero);
    Check ("-6 MOD 2",    -FLOAT (6.0, T),  Two, (-FLOAT (6.0, T)) MOD Two, Zero);
    Check (" 1/4 MOD 2",   Qtr,  Two,  Qtr MOD Two,    Qtr);
    Check ("-1/4 MOD 2",  -Qtr,  Two, (-Qtr) MOD Two,  FLOAT (1.75, T));
    Check (" 1/4 MOD -2",  Qtr, -Two,  Qtr MOD (-Two), -FLOAT (1.75, T));
    Check (" 0 MOD 7",     Zero, Seven, Zero MOD Seven, Zero);
    Check (" 1.75 MOD 1/2", FLOAT (1.75, T), Half, FLOAT (1.75, T) MOD Half, Qtr);
  END Small;

PROCEDURE Large () =
  (* The quotient is an integer, at and beyond the ends of a 32-bit and a
     64-bit INTEGER.  All exact. *)
  BEGIN
    Check (" 2^31 MOD 1",  P31, One,  P31 MOD One,    Zero);
    Check ("-2^31 MOD 1", -P31, One, (-P31) MOD One,  Zero);
    Check (" 2^32 MOD 1",  P32, One,  P32 MOD One,    Zero);
    Check ("-2^32 MOD 1", -P32, One, (-P32) MOD One,  Zero);
    Check (" 2^53 MOD 1",  P53, One,  P53 MOD One,    Zero);
    Check (" 2^62 MOD 1",  P62, One,  P62 MOD One,    Zero);
    Check (" 2^63 MOD 1",  P63, One,  P63 MOD One,    Zero);
    Check ("-2^63 MOD 1", -P63, One, (-P63) MOD One,  Zero);
    Check (" 2^64 MOD 1",  P64, One,  P64 MOD One,    Zero);
    Check ("-2^64 MOD 1", -P64, One, (-P64) MOD One,  Zero);
    Check (" 2^64 MOD -1", P64, -One, P64 MOD (-One), Zero);
    Check (" 2^63 MOD 1/2", P63, Half, P63 MOD Half,  Zero);
    Check (" 7 * 2^31 MOD 7",  Seven * P31, Seven,  (Seven * P31) MOD Seven,  Zero);
    Check (" 7 * 2^63 MOD 7",  Seven * P63, Seven,  (Seven * P63) MOD Seven,  Zero);
    Check (" 7 * 2^80 MOD 7",  Seven * P80, Seven,  (Seven * P80) MOD Seven,  Zero);
    Check ("-7 * 2^80 MOD 7", -Seven * P80, Seven, (-Seven * P80) MOD Seven,  Zero);
    Check (" 2^80 MOD 2^70 ", P80, P80 / FLOAT (1024.0, T),
           P80 MOD (P80 / FLOAT (1024.0, T)), Zero);
  END Large;

PROCEDURE CheckRounded (what: TEXT;  r: T) =
  (* 1.0d30 MOD 7: how the quotient and the product round decides the result,
     but its magnitude is at most that of the roundings, below 2^-20 of
     1.0d30 in any type. *)
  BEGIN
    Chk (type, what, ABS (r) < FLOAT (1.0d24, T), FLOAT (r, LONGREAL));
  END CheckRounded;

PROCEDURE Rounded () =
  BEGIN
    CheckRounded (" 1.0d30 MOD 7, constants",  Big MOD Seven);
    CheckRounded (" 1.0d30 MOD 7, variables",  Mod (Big, Seven));
    CheckRounded ("-1.0d30 MOD 7, constants", (-Big) MOD Seven);
    CheckRounded ("-1.0d30 MOD 7, variables",  Mod (-Big, Seven));
  END Rounded;

PROCEDURE Fractions (bits: INTEGER) =
  (* 2^k + 1/4 for every k: the quotient has a fraction until T's precision
     runs out, which for a binary128 EXTENDED is far beyond a LONGINT. *)
  VAR frac, want: T;
  BEGIN
    high := One;
    FOR k := 0 TO bits + 10 DO
      low  := Qtr;
      sum  := high + low;
      low  := sum - high;      (* 1/4, or what is left of it *)
      frac := low;
      Chk (type, "2^" & Fmt.Int (k) & " + 1/4 MOD 1", Mod (sum, One) = frac MOD One,
           FLOAT (Mod (sum, One), LONGREAL));

      want := Zero;
      IF frac # Zero AND frac # One THEN want := One - frac END;
      Chk (type, "-(2^" & Fmt.Int (k) & " + 1/4) MOD 1", Mod (-sum, One) = want,
           FLOAT (Mod (-sum, One), LONGREAL));
      Chk (type, "2^" & Fmt.Int (k) & " + 1/4 MOD -1", Mod (sum, -One) = -want,
           FLOAT (Mod (sum, -One), LONGREAL));
      high := high * Two;
    END;
  END Fractions;

PROCEDURE IsNaN (x: T): BOOLEAN =
  BEGIN
    RETURN NOT (x = x);
  END IsNaN;

PROCEDURE CheckNaN (what: TEXT;  x, y: T) =
  VAR r := Mod (x, y);
  BEGIN
    Chk (type, what, IsNaN (r), FLOAT (r, LONGREAL));
  END CheckNaN;

PROCEDURE Special () =
  (* x - y * FLOOR (x / y) is a NaN if x or y is a NaN or an infinity, or
     if y is zero: infinity less infinity, or zero times infinity. *)
  VAR inf := One / zero;  nan := zero / zero;
  BEGIN
    CheckNaN ("infinity MOD 2", inf, Two);
    CheckNaN ("-infinity MOD 2", -inf, Two);
    CheckNaN ("2 MOD infinity", Two, inf);
    CheckNaN ("infinity MOD infinity", inf, inf);
    CheckNaN ("NaN MOD 2", nan, Two);
    CheckNaN ("2 MOD NaN", Two, nan);
    CheckNaN ("2 MOD 0", Two, zero);
    CheckNaN ("0 MOD 0", zero, zero);
  END Special;

PROCEDURE Next (x: T): T =
  BEGIN
    INC (calls);
    RETURN x + FLOAT (calls, T);
  END Next;

PROCEDURE Nested () =
  VAR r: T;  a := ARRAY [0..1] OF T { FLOAT (5.5, T), Two };  n := 0;
  BEGIN
    (* the operands are evaluated once each, the left one first or not *)
    calls := 0;
    r := Next (P53) MOD Next (Zero);
    Chk (type, "operands evaluated", calls = 2, FLOAT (calls, LONGREAL));

    (* within larger expressions *)
    r := a[0] + a[0] MOD a[1] * a[1] + (a[0] MOD a[1]) MOD (a[1] MOD FLOAT (1.5, T));
    Chk (type, "nested", r = FLOAT (8.5, T), FLOAT (r, LONGREAL));
    r := Mod (a[0] MOD a[1], Mod (P64, Seven * P64) / P64);
    Chk (type, "arguments", r = Half, FLOAT (r, LONGREAL));
    IF a[0] MOD a[1] > One AND NOT a[1] MOD a[0] # Two THEN INC (n) END;
    Chk (type, "condition", n = 1, FLOAT (n, LONGREAL));
  END Nested;

PROCEDURE Test (name: TEXT;  bits: INTEGER) =
  BEGIN
    type := name;
    Small ();          Done (name & ", small quotients");
    Large ();          Done (name & ", large quotients");
    Rounded ();        Done (name & ", 1.0d30 MOD 7");
    Fractions (bits);  Done (name & ", fractions");
    Special ();        Done (name & ", infinities and NaNs");
    Nested ();         Done (name & ", in expressions");
  END Test;

BEGIN
END FloatMod.
