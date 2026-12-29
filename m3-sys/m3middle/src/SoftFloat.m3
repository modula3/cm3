(* See the file COPYRIGHT for a full description. *)

MODULE SoftFloat;

IMPORT Word, TInt;

(* A finite value is unpacked into a sign, an exponent and an integer
   significand: sig * 2^exp.  The significand is a big natural number of
   16-bit limbs, wide enough for what the operations need exactly: a sum
   aligned below 2p+3 bits, a product of two p-bit significands, and a
   dividend of 2p+4 bits, p being at most 113.  Every operation computes
   its result exactly, or exactly but for a sticky bit far below the
   rounding position, and then rounds it once, in Round. *)

CONST
  NL       = 18;                 (* limbs: 288 bits *)
  LimbBits = 16;
  Radix    = 16_10000;
  LimbMask = 16_FFFF;
  NBits    = NL * LimbBits;

TYPE
  Limbs = ARRAY [0..NL-1] OF INTEGER;  (* each in [0..16_FFFF],
                                          least significant first *)
  Class = { Zero, Finite, Inf, NaN };

  Unpacked = RECORD
    cls : Class;
    neg : BOOLEAN;
    exp : INTEGER;   (* Finite: the value is sig * 2^exp, sig # 0 *)
    sig : Limbs;
  END;

  Layout = RECORD
    p     : INTEGER;   (* precision, the leading bit included *)
    ebits : INTEGER;   (* width of the exponent field *)
    bias  : INTEGER;   (* the exponent field of 1.0; emin = 1 - bias,
                          emax = bias *)
  END;

CONST
  Layouts = ARRAY Format OF Layout {
    Layout {  24,  8,   127 },
    Layout {  53, 11,  1023 },
    Layout { 113, 15, 16383 } };

(*-------------------------------------------------------- operations ---*)

PROCEDURE Add (f: Format;  READONLY a, b: Bits;  VAR r: Bits) =
  VAR x, y: Unpacked;
  BEGIN
    Unpack (f, a, x);
    Unpack (f, b, y);
    AddU (f, x, y, r);
  END Add;

PROCEDURE Sub (f: Format;  READONLY a, b: Bits;  VAR r: Bits) =
  VAR x, y: Unpacked;
  BEGIN
    Unpack (f, a, x);
    Unpack (f, b, y);
    y.neg := NOT y.neg;
    AddU (f, x, y, r);
  END Sub;

PROCEDURE AddU (f: Format;  VAR x, y: Unpacked;  VAR r: Bits) =
  CONST T = 2 * 113 + 3;   (* where the larger addend's leading bit goes *)
  VAR ex, ey, d, c: INTEGER;  t: Unpacked;  sticky: BOOLEAN;
  BEGIN
    IF x.cls = Class.NaN OR y.cls = Class.NaN THEN
      PackNaN (f, FALSE, r);
    ELSIF x.cls = Class.Inf THEN
      IF y.cls = Class.Inf AND y.neg # x.neg
        THEN PackNaN (f, FALSE, r);
        ELSE PackInf (f, x.neg, r);
      END;
    ELSIF y.cls = Class.Inf THEN
      PackInf (f, y.neg, r);
    ELSIF x.cls = Class.Zero AND y.cls = Class.Zero THEN
      (* -0 only if both are; rounding to nearest *)
      PackZero (f, x.neg AND y.neg, r);
    ELSIF x.cls = Class.Zero THEN
      Round (f, y.neg, y.exp, y.sig, r);
    ELSIF y.cls = Class.Zero THEN
      Round (f, x.neg, x.exp, x.sig, r);
    ELSE
      ex := x.exp + Length (x.sig) - 1;     (* exponents of leading bits *)
      ey := y.exp + Length (y.sig) - 1;
      IF ey > ex THEN t := x;  x := y;  y := t;  c := ex;  ex := ey;  ey := c; END;

      (* x's leading bit to bit T, and y aligned with it.  If y's bits
         reach below bit 0, then ex - ey > T - p + 1 >= p + 4: the result
         rounds at bit p + 2 or above, and the bits lost below bit 0 count
         only as a sticky bit there. *)
      ShiftLeft (x.sig, T - (Length (x.sig) - 1));
      x.exp := ex - T;
      d := y.exp - x.exp;
      IF d >= 0 THEN
        ShiftLeft (y.sig, d);
      ELSE
        sticky := AnyBelow (y.sig, -d);
        ShiftRight (y.sig, -d);
        IF sticky THEN SetBit (y.sig, 0) END;
      END;

      IF x.neg = y.neg THEN
        AddL (x.sig, y.sig);
      ELSE
        c := CmpL (x.sig, y.sig);
        IF c = 0 THEN PackZero (f, FALSE, r);  RETURN;  END;
        IF c > 0 THEN
          SubL (x.sig, y.sig);
        ELSE
          SubL (y.sig, x.sig);
          x.sig := y.sig;
          x.neg := y.neg;
        END;
      END;
      Round (f, x.neg, x.exp, x.sig, r);
    END;
  END AddU;

PROCEDURE Mul (f: Format;  READONLY a, b: Bits;  VAR r: Bits) =
  VAR x, y: Unpacked;  neg: BOOLEAN;  prod: Limbs;
  BEGIN
    Unpack (f, a, x);
    Unpack (f, b, y);
    neg := x.neg # y.neg;
    IF x.cls = Class.NaN OR y.cls = Class.NaN THEN
      PackNaN (f, FALSE, r);
    ELSIF x.cls = Class.Inf OR y.cls = Class.Inf THEN
      IF x.cls = Class.Zero OR y.cls = Class.Zero
        THEN PackNaN (f, FALSE, r);
        ELSE PackInf (f, neg, r);
      END;
    ELSIF x.cls = Class.Zero OR y.cls = Class.Zero THEN
      PackZero (f, neg, r);
    ELSE
      MulL (x.sig, y.sig, prod);
      Round (f, neg, x.exp + y.exp, prod, r);
    END;
  END Mul;

PROCEDURE Div (f: Format;  READONLY a, b: Bits;  VAR r: Bits) =
  VAR x, y: Unpacked;  neg: BOOLEAN;  s, exp: INTEGER;  q, rem: Limbs;
  BEGIN
    Unpack (f, a, x);
    Unpack (f, b, y);
    neg := x.neg # y.neg;
    IF x.cls = Class.NaN OR y.cls = Class.NaN THEN
      PackNaN (f, FALSE, r);
    ELSIF x.cls = Class.Inf THEN
      IF y.cls = Class.Inf
        THEN PackNaN (f, FALSE, r);
        ELSE PackInf (f, neg, r);
      END;
    ELSIF y.cls = Class.Inf THEN
      PackZero (f, neg, r);
    ELSIF y.cls = Class.Zero THEN
      IF x.cls = Class.Zero
        THEN PackNaN (f, FALSE, r);
        ELSE PackInf (f, neg, r);
      END;
    ELSIF x.cls = Class.Zero THEN
      PackZero (f, neg, r);
    ELSE
      (* The dividend widened to p + 3 bits more than the divisor, so the
         quotient has at least p + 3 bits; the remainder, if any, is a
         sticky bit below them. *)
      s := Length (y.sig) + Layouts[f].p + 3 - Length (x.sig);
      ShiftLeft (x.sig, s);
      LongDiv (x.sig, y.sig, q, rem);
      exp := x.exp - s - y.exp;
      ShiftLeft (q, 1);  DEC (exp);
      IF NOT IsZeroL (rem) THEN SetBit (q, 0) END;
      Round (f, neg, exp, q, r);
    END;
  END Div;

PROCEDURE Compare (f: Format;  READONLY a, b: Bits): Order =
  VAR x, y: Unpacked;  nx, ny: BOOLEAN;  c: INTEGER;
  BEGIN
    Unpack (f, a, x);
    Unpack (f, b, y);
    IF x.cls = Class.NaN OR y.cls = Class.NaN THEN RETURN Order.Unordered END;
    nx := x.neg AND x.cls # Class.Zero;
    ny := y.neg AND y.cls # Class.Zero;
    IF nx # ny THEN
      IF nx THEN RETURN Order.Less ELSE RETURN Order.Greater END;
    END;
    (* the same sign: the magnitudes order as their encodings do *)
    c := 0;
    FOR i := Bytes (f) - 1 TO 0 BY -1 DO
      VAR u := a[i];  v := b[i];
      BEGIN
        IF i = Bytes (f) - 1 THEN
          u := Word.And (u, 16_7F);  v := Word.And (v, 16_7F);
        END;
        IF u # v THEN
          IF u < v THEN c := -1 ELSE c := 1 END;
          EXIT;
        END;
      END;
    END;
    IF nx THEN c := -c END;
    IF    c < 0 THEN RETURN Order.Less;
    ELSIF c > 0 THEN RETURN Order.Greater;
    ELSE             RETURN Order.Equal;
    END;
  END Compare;

PROCEDURE IsZero (f: Format;  READONLY a: Bits): BOOLEAN =
  VAR x: Unpacked;
  BEGIN
    Unpack (f, a, x);
    RETURN x.cls = Class.Zero;
  END IsZero;

PROCEDURE IsNaN (f: Format;  READONLY a: Bits): BOOLEAN =
  VAR x: Unpacked;
  BEGIN
    Unpack (f, a, x);
    RETURN x.cls = Class.NaN;
  END IsNaN;

PROCEDURE SignBit (f: Format;  READONLY a: Bits): BOOLEAN =
  BEGIN
    RETURN Word.And (a[Bytes (f) - 1], 16_80) # 0;
  END SignBit;

PROCEDURE Negate (f: Format;  READONLY a: Bits;  VAR r: Bits) =
  VAR k := Bytes (f) - 1;
  BEGIN
    r := a;
    r[k] := Word.Xor (r[k], 16_80);
  END Negate;

PROCEDURE Convert (from: Format;  READONLY a: Bits;  to: Format;
                   VAR r: Bits) =
  VAR x: Unpacked;
  BEGIN
    Unpack (from, a, x);
    CASE x.cls OF
    | Class.NaN    => PackNaN (to, x.neg, r);
    | Class.Inf    => PackInf (to, x.neg, r);
    | Class.Zero   => PackZero (to, x.neg, r);
    | Class.Finite => Round (to, x.neg, x.exp, x.sig, r);
    END;
  END Convert;

PROCEDURE FromInt (READONLY i: TInt.Int;  f: Format;  VAR r: Bits) =
  VAR n := i;  neg := n[LAST (n)] >= 16_80;  sig: Limbs;
  BEGIN
    IF neg THEN NegateInt (n) END;
    Clear (sig);
    FOR k := 0 TO LAST (n) DO
      sig[k DIV 2] := sig[k DIV 2] + Word.LeftShift (n[k], 8 * (k MOD 2));
    END;
    IF IsZeroL (sig)
      THEN PackZero (f, FALSE, r);
      ELSE Round (f, neg, 0, sig, r);
    END;
  END FromInt;

PROCEDURE Floor (f: Format;  READONLY a: Bits;  VAR r: Bits) =
  VAR x: Unpacked;  up: BOOLEAN;
  BEGIN
    Unpack (f, a, x);
    CASE x.cls OF
    | Class.NaN, Class.Inf => r := a;
    | Class.Zero => PackZero (f, FALSE, r);
    | Class.Finite =>
        IF x.exp >= 0 THEN r := a;  RETURN;  END;
        up := x.neg AND AnyBelow (x.sig, -x.exp);
        ShiftRight (x.sig, -x.exp);
        IF up THEN Increment (x.sig) END;
        IF IsZeroL (x.sig)
          THEN PackZero (f, FALSE, r);
          ELSE Round (f, x.neg, 0, x.sig, r);
        END;
    END;
  END Floor;

PROCEDURE ToInt (f: Format;  READONLY a: Bits;  m: IntMode;
                 VAR i: TInt.Int): BOOLEAN =
  VAR x: Unpacked;  half, sticky, up: BOOLEAN;  s, n: INTEGER;
  BEGIN
    Unpack (f, a, x);
    CASE x.cls OF
    | Class.NaN, Class.Inf => RETURN FALSE;
    | Class.Zero => i := TInt.Zero;  RETURN TRUE;
    | Class.Finite =>
    END;

    (* x.sig := the magnitude's integer part; half, sticky: its fraction *)
    IF x.exp >= 0 THEN
      IF x.exp + Length (x.sig) > 64 THEN RETURN FALSE END;
      ShiftLeft (x.sig, x.exp);
      half := FALSE;  sticky := FALSE;
    ELSE
      s := -x.exp;
      half   := Bit (x.sig, s - 1);
      sticky := AnyBelow (x.sig, s - 1);
      ShiftRight (x.sig, s);
    END;

    CASE m OF
    | IntMode.Trunc   => up := FALSE;
    | IntMode.Floor   => up := x.neg AND (half OR sticky);
    | IntMode.Ceiling => up := NOT x.neg AND (half OR sticky);
    | IntMode.Round   => up := half AND (sticky OR Bit (x.sig, 0));
    END;
    IF up THEN Increment (x.sig) END;

    (* LONGINT: a magnitude below 2^63, or 2^63 itself if negative *)
    n := Length (x.sig);
    IF n > 64 THEN RETURN FALSE END;
    IF n = 64 THEN
      IF NOT x.neg THEN RETURN FALSE END;
      FOR k := 0 TO 62 DO
        IF Bit (x.sig, k) THEN RETURN FALSE END;
      END;
    END;

    i := TInt.Zero;
    FOR k := 0 TO 7 DO
      i[k] := Word.And (Word.RightShift (x.sig[k DIV 2], 8 * (k MOD 2)), 16_FF);
    END;
    IF x.neg THEN NegateInt (i) END;
    RETURN TRUE;
  END ToInt;

(*---------------------------------------------- encoding and rounding ---*)

PROCEDURE Bytes (f: Format): INTEGER =
  BEGIN
    RETURN (Layouts[f].p + Layouts[f].ebits) DIV 8;
  END Bytes;

PROCEDURE Unpack (f: Format;  READONLY a: Bits;  VAR x: Unpacked) =
  VAR L := Layouts[f];  n := L.p + L.ebits;  e := 0;
  BEGIN
    Clear (x.sig);
    FOR k := 0 TO n DIV LimbBits - 1 DO
      x.sig[k] := a[2*k] + Word.LeftShift (a[2*k+1], 8);
    END;
    x.neg := Bit (x.sig, n - 1);
    FOR k := n - 2 TO L.p - 1 BY -1 DO
      e := 2 * e + ORD (Bit (x.sig, k));
    END;
    FOR k := L.p - 1 TO n - 1 DO ClearBit (x.sig, k) END;   (* the fraction *)
    x.exp := 0;
    IF e = 2 * L.bias + 1 THEN
      IF IsZeroL (x.sig) THEN x.cls := Class.Inf ELSE x.cls := Class.NaN END;
    ELSIF e = 0 THEN
      IF IsZeroL (x.sig) THEN
        x.cls := Class.Zero;
      ELSE
        x.cls := Class.Finite;                               (* subnormal *)
        x.exp := (1 - L.bias) - (L.p - 1);
      END;
    ELSE
      x.cls := Class.Finite;
      SetBit (x.sig, L.p - 1);
      x.exp := e - L.bias - (L.p - 1);
    END;
  END Unpack;

PROCEDURE Pack (f: Format;  neg: BOOLEAN;  e: INTEGER;  READONLY frac: Limbs;
                VAR r: Bits) =
  (* r := the encoding with sign 'neg', exponent field 'e' and fraction
     field 'frac' (below bit p - 1) *)
  VAR L := Layouts[f];  n := L.p + L.ebits;  x := frac;
  BEGIN
    FOR k := L.p - 1 TO n - 1 DO ClearBit (x, k) END;
    FOR k := 0 TO L.ebits - 1 DO
      IF Word.And (Word.RightShift (e, k), 1) # 0 THEN SetBit (x, L.p - 1 + k) END;
    END;
    IF neg THEN SetBit (x, n - 1) END;
    r := Bits {0, ..};
    FOR k := 0 TO n DIV LimbBits - 1 DO
      r[2*k]   := Word.And (x[k], 16_FF);
      r[2*k+1] := Word.RightShift (x[k], 8);
    END;
  END Pack;

PROCEDURE PackZero (f: Format;  neg: BOOLEAN;  VAR r: Bits) =
  VAR z: Limbs;
  BEGIN
    Clear (z);
    Pack (f, neg, 0, z, r);
  END PackZero;

PROCEDURE PackInf (f: Format;  neg: BOOLEAN;  VAR r: Bits) =
  VAR z: Limbs;
  BEGIN
    Clear (z);
    Pack (f, neg, 2 * Layouts[f].bias + 1, z, r);
  END PackInf;

PROCEDURE PackNaN (f: Format;  neg: BOOLEAN;  VAR r: Bits) =
  (* the quiet NaN: the fraction's leading bit only *)
  VAR z: Limbs;
  BEGIN
    Clear (z);
    SetBit (z, Layouts[f].p - 2);
    Pack (f, neg, 2 * Layouts[f].bias + 1, z, r);
  END PackNaN;

PROCEDURE Round (f: Format;  neg: BOOLEAN;  exp: INTEGER;  VAR sig: Limbs;
                 VAR r: Bits) =
  (* r := (-1)^neg * sig * 2^exp, sig # 0, rounded to nearest, ties to
     even, to f: to p bits, or to fewer below the smallest normal *)
  VAR
    L := Layouts[f];
    emin := 1 - L.bias;
    n := Length (sig);
    q := MAX (exp + n - 1, emin) - (L.p - 1);   (* exponent of the last
                                                   bit kept *)
    s: INTEGER;
    half, sticky: BOOLEAN;
  BEGIN
    <*ASSERT n > 0*>
    IF q > exp THEN
      s := q - exp;
      half   := Bit (sig, s - 1);
      sticky := AnyBelow (sig, s - 1);
      ShiftRight (sig, s);
      IF half AND (sticky OR Bit (sig, 0)) THEN Increment (sig) END;
      IF Length (sig) > L.p THEN ShiftRight (sig, 1);  INC (q) END;
    ELSIF q < exp THEN
      ShiftLeft (sig, exp - q);
    END;

    (* the value is sig * 2^q, sig < 2^p *)
    n := Length (sig);
    IF n = 0 THEN
      PackZero (f, neg, r);                             (* underflow *)
    ELSIF n < L.p THEN
      Pack (f, neg, 0, sig, r);                         (* subnormal *)
    ELSIF q + L.p - 1 > L.bias THEN
      PackInf (f, neg, r);                              (* overflow *)
    ELSE
      Pack (f, neg, q + (L.p - 1) + L.bias, sig, r);
    END;
  END Round;

PROCEDURE NegateInt (VAR i: TInt.Int) =
  (* two's complement, in i's width *)
  VAR carry := 1;  t: INTEGER;
  BEGIN
    FOR k := 0 TO LAST (i) DO
      t := Word.And (Word.Not (i[k]), 16_FF) + carry;
      i[k] := Word.And (t, 16_FF);
      carry := Word.RightShift (t, 8);
    END;
  END NegateInt;

(*------------------------------------------------------- natural numbers ---*)

PROCEDURE Clear (VAR x: Limbs) =
  BEGIN
    FOR k := 0 TO NL - 1 DO x[k] := 0 END;
  END Clear;

PROCEDURE IsZeroL (READONLY x: Limbs): BOOLEAN =
  BEGIN
    FOR k := 0 TO NL - 1 DO
      IF x[k] # 0 THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END IsZeroL;

PROCEDURE Length (READONLY x: Limbs): INTEGER =
  (* the number of bits in x; 0 for 0 *)
  VAR n, v: INTEGER;
  BEGIN
    FOR k := NL - 1 TO 0 BY -1 DO
      IF x[k] # 0 THEN
        n := k * LimbBits;  v := x[k];
        WHILE v # 0 DO INC (n);  v := Word.RightShift (v, 1) END;
        RETURN n;
      END;
    END;
    RETURN 0;
  END Length;

PROCEDURE Bit (READONLY x: Limbs;  i: INTEGER): BOOLEAN =
  BEGIN
    IF i < 0 OR i >= NBits THEN RETURN FALSE END;
    RETURN Word.And (Word.RightShift (x[i DIV LimbBits], i MOD LimbBits), 1) # 0;
  END Bit;

PROCEDURE SetBit (VAR x: Limbs;  i: INTEGER) =
  BEGIN
    x[i DIV LimbBits] := Word.Or (x[i DIV LimbBits],
                                  Word.LeftShift (1, i MOD LimbBits));
  END SetBit;

PROCEDURE ClearBit (VAR x: Limbs;  i: INTEGER) =
  BEGIN
    x[i DIV LimbBits] := Word.And (x[i DIV LimbBits],
                          Word.Xor (LimbMask, Word.LeftShift (1, i MOD LimbBits)));
  END ClearBit;

PROCEDURE AnyBelow (READONLY x: Limbs;  n: INTEGER): BOOLEAN =
  (* is any of the bits 0 .. n-1 of x set? *)
  BEGIN
    FOR i := 0 TO MIN (n, NBits) - 1 DO
      IF Bit (x, i) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END AnyBelow;

PROCEDURE ShiftLeft (VAR x: Limbs;  n: INTEGER) =
  (* x := x * 2^n, which must fit *)
  VAR q := n DIV LimbBits;  r := n MOD LimbBits;  y: Limbs;  v: INTEGER;
  BEGIN
    IF n = 0 THEN RETURN END;
    Clear (y);
    FOR k := 0 TO NL - 1 DO
      IF x[k] # 0 THEN
        v := Word.LeftShift (x[k], r);                     (* < 2^32 *)
        y[k+q] := Word.Or (y[k+q], Word.And (v, LimbMask));
        v := Word.RightShift (v, LimbBits);
        IF v # 0 THEN y[k+q+1] := Word.Or (y[k+q+1], v) END;
      END;
    END;
    x := y;
  END ShiftLeft;

PROCEDURE ShiftRight (VAR x: Limbs;  n: INTEGER) =
  (* x := x DIV 2^n *)
  VAR q := n DIV LimbBits;  r := n MOD LimbBits;  y: Limbs;  v: INTEGER;
  BEGIN
    IF n = 0 THEN RETURN END;
    Clear (y);
    FOR k := 0 TO NL - 1 - q DO
      v := Word.RightShift (x[k+q], r);
      IF r # 0 AND k + q + 1 < NL THEN
        v := Word.Or (v, Word.And (Word.LeftShift (x[k+q+1], LimbBits - r),
                                   LimbMask));
      END;
      y[k] := v;
    END;
    x := y;
  END ShiftRight;

PROCEDURE Increment (VAR x: Limbs) =
  VAR k := 0;
  BEGIN
    LOOP
      INC (x[k]);
      IF x[k] < Radix THEN EXIT END;
      x[k] := 0;  INC (k);
    END;
  END Increment;

PROCEDURE AddL (VAR x: Limbs;  READONLY y: Limbs) =
  VAR carry := 0;  t: INTEGER;
  BEGIN
    FOR k := 0 TO NL - 1 DO
      t := x[k] + y[k] + carry;
      x[k] := Word.And (t, LimbMask);
      carry := Word.RightShift (t, LimbBits);
    END;
    <*ASSERT carry = 0*>
  END AddL;

PROCEDURE SubL (VAR x: Limbs;  READONLY y: Limbs) =
  (* x := x - y, y <= x *)
  VAR borrow := 0;  t: INTEGER;
  BEGIN
    FOR k := 0 TO NL - 1 DO
      t := x[k] - y[k] - borrow;
      IF t < 0 THEN INC (t, Radix);  borrow := 1 ELSE borrow := 0 END;
      x[k] := t;
    END;
    <*ASSERT borrow = 0*>
  END SubL;

PROCEDURE CmpL (READONLY x, y: Limbs): INTEGER =
  BEGIN
    FOR k := NL - 1 TO 0 BY -1 DO
      IF x[k] # y[k] THEN
        IF x[k] < y[k] THEN RETURN -1 ELSE RETURN 1 END;
      END;
    END;
    RETURN 0;
  END CmpL;

PROCEDURE MulL (READONLY a, b: Limbs;  VAR r: Limbs) =
  (* r := a * b, which must fit.  A limb product and two limbs sum to at
     most 2^32 - 1: unsigned word arithmetic holds it on any host. *)
  VAR carry, t: INTEGER;
  BEGIN
    Clear (r);
    FOR i := 0 TO NL - 1 DO
      IF a[i] # 0 THEN
        carry := 0;
        FOR j := 0 TO NL - 1 - i DO
          t := Word.Plus (Word.Plus (Word.Times (a[i], b[j]), r[i+j]), carry);
          r[i+j] := Word.And (t, LimbMask);
          carry := Word.RightShift (t, LimbBits);
        END;
        <*ASSERT carry = 0*>
      END;
    END;
  END MulL;

PROCEDURE LongDiv (READONLY n, d: Limbs;  VAR q, rem: Limbs) =
  (* q := n DIV d, rem := n MOD d, d # 0 *)
  BEGIN
    Clear (q);  Clear (rem);
    FOR i := Length (n) - 1 TO 0 BY -1 DO
      ShiftLeft (rem, 1);
      IF Bit (n, i) THEN SetBit (rem, 0) END;
      IF CmpL (rem, d) >= 0 THEN SubL (rem, d);  SetBit (q, i) END;
    END;
  END LongDiv;

BEGIN
END SoftFloat.
