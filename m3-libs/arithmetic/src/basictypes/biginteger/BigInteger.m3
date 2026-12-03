MODULE BigInteger;
(* Arithmetic for Modula-3, see doc for details *)

IMPORT Arithmetic AS Arith;
IMPORT BigIntegerRep AS Rep;

<* UNUSED *>
CONST
  Module = "BigInteger.";


<* UNUSED *>
PROCEDURE FastCopy (READONLY x: T; ): T =
  VAR y := T{NEW(Value, NUMBER(x.data^)), x.size, x.sign};

  BEGIN
    y.data^ := x.data^;
    RETURN y;
  END FastCopy;

PROCEDURE Copy (READONLY x: T; ): T =
  VAR y := T{NEW(Value, x.size), x.size, x.sign};

  BEGIN
    y.data^ := SUBARRAY(x.data^, 0, NUMBER(y.data^));
    RETURN y;
  END Copy;


PROCEDURE FromInteger (x: INTEGER; ): T =
  VAR data: Value;
  BEGIN
    IF x = 0 THEN
      (*we cannot return Zero because we use FromInteger to initialize
         Zero*)
      RETURN T{NIL, 0, FALSE};
    ELSE
      data := NEW(Value, 1);
      data[0] := ABS(x);
      RETURN T{data, 1, x < 0};
    END;
  END FromInteger;

PROCEDURE ToInteger (READONLY x: T; ): INTEGER =
  BEGIN
    CASE x.size OF
    | 0 => RETURN 0;
    | 1 =>
        (* The run-time system should generate an overflow exception if you
           try to convert from a word where the most significant bit is
           set. *)
        IF x.sign THEN RETURN -x.data[0]; ELSE RETURN x.data[0]; END;
    ELSE
      <* ASSERT FALSE, "BigInteger.ToInteger: Overflow" *>
    END;
  END ToInteger;



(* signed arithmetic *)

PROCEDURE Add (READONLY x, y: T; ): T =
  VAR z: T;

  BEGIN
    IF x.sign = y.sign THEN
      z := Rep.AddU(x, y);
      z.sign := x.sign;
    ELSE
      CASE Rep.CompareU(x, y) OF
      | 1 => z := Rep.SubU(x, y); z.sign := x.sign;
      | -1 => z := Rep.SubU(y, x); z.sign := y.sign;
      | 0 => z := Zero;
      END;
    END;
    RETURN z;
  END Add;

PROCEDURE Sub (READONLY x, y: T; ): T =
  VAR z: T;

  BEGIN
    IF x.sign # y.sign THEN
      z := Rep.AddU(x, y);
      z.sign := x.sign;
    ELSE
      CASE Rep.CompareU(x, y) OF
      | 1 => z := Rep.SubU(x, y); z.sign := x.sign;
      | -1 => z := Rep.SubU(y, x); z.sign := NOT x.sign;
      | 0 => z := Zero;
      END;
    END;
    RETURN z;
  END Sub;

PROCEDURE Neg (READONLY x: T; ): T =
  VAR y := x;
  BEGIN
    y.sign := NOT x.sign AND x.size # 0; (* no negative zero *)
    RETURN y;
  END Neg;

PROCEDURE Conj (READONLY x: T; ): T =
  BEGIN
    RETURN x;
  END Conj;


PROCEDURE IsZero (READONLY x: T; ): BOOLEAN =
  BEGIN
    RETURN x.size = 0;
    (* RETURN x.size=0 OR x.size=1 AND x.data[0]=0; *)
  END IsZero;

PROCEDURE Compare (READONLY x, y: T; ): [-1 .. 1] =
  BEGIN
    IF x.sign # y.sign THEN
      IF x.sign THEN RETURN -1 ELSE RETURN 1 END
    ELSE
      IF x.sign THEN
        RETURN Rep.CompareU(y, x)
      ELSE
        RETURN Rep.CompareU(x, y)
      END
    END;
  END Compare;

PROCEDURE Equal (READONLY x, y: T; ): BOOLEAN =
  BEGIN
    IF x.sign # y.sign OR x.size # y.size THEN
      RETURN FALSE
    ELSE
      FOR j := x.size - 1 TO 0 BY -1 DO
        IF x.data[j] # y.data[j] THEN RETURN FALSE END;
      END;
      RETURN TRUE;
    END;
  END Equal;




PROCEDURE Mul (READONLY x, y: T; ): T =
  VAR z := Rep.MulU(x, y);

  BEGIN
    z.sign := x.sign # y.sign AND z.size # 0;
    RETURN z;
  END Mul;



PROCEDURE Div (READONLY x, y: T; ): T RAISES {Arith.Error} =
  VAR qr := Rep.DivModU(x, y);

  BEGIN
    qr.quot.sign := x.sign # y.sign AND qr.quot.size # 0;
    IF qr.rem.size # 0 THEN
      RAISE Arith.Error(NEW(Arith.ErrorIndivisible).init());
    END;
    RETURN qr.quot;
  END Div;

PROCEDURE Rec (READONLY x: T; ): T RAISES {Arith.Error} =
  BEGIN
    IF IsZero(x) THEN
      RAISE Arith.Error(NEW(Arith.ErrorDivisionByZero).init());
    ELSIF Equal(x, One) THEN
      RETURN One;
    ELSE
      RAISE Arith.Error(NEW(Arith.ErrorIndivisible).init());
    END;
  END Rec;

PROCEDURE DivMod (READONLY x, y: T; ): QuotRem RAISES {Arith.Error} =
  (* As Modula-3's DIV and MOD: the quotient is rounded towards minus
     infinity and the remainder has the sign of y, so that x = quot * y +
     rem with 0 <= ABS(rem) < ABS(y).  From the unsigned |x| = Q * |y| + R:
     when the signs agree, quot = Q and rem = R; when they differ and R > 0,
     quot = -(Q + 1) and rem = |y| - R.  Zero is never negative. *)
  VAR qr := Rep.DivModU(x, y);

  BEGIN
    IF x.sign # y.sign AND qr.rem.size # 0 THEN
      qr.quot := Rep.AddU(qr.quot, One);
      qr.rem := Rep.SubU(y, qr.rem);
    END;
    qr.quot.sign := x.sign # y.sign AND qr.quot.size # 0;
    qr.rem.sign := y.sign AND qr.rem.size # 0;
    RETURN qr;
  END DivMod;

PROCEDURE Mod (READONLY x, y: T; ): T RAISES {Arith.Error} =
  BEGIN
    RETURN DivMod(x, y).rem;
  END Mod;


BEGIN
  Zero := FromInteger(0);
  One := FromInteger(1);
  Two := FromInteger(2);
  MinusOne := FromInteger(-1);

  (* billion := FromInteger (1000000000); *)
END BigInteger.
