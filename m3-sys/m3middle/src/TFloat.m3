(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: TFloat.m3                                             *)
(* Last Modified On Thu Jul 28 10:18:03 PDT 1994 By kalsow     *)
(*      Modified On Thu May 20 08:46:32 PDT 1993 By muller     *)

UNSAFE MODULE TFloat;

IMPORT Compiler, Convert, CConvert, Ctypes, Target, TargetMap, TInt, Word;
IMPORT SoftFloat;
FROM Target IMPORT Float, Precision;
FROM SoftFloat IMPORT Format, IntMode;

(* A value is its IEEE encoding in the target's format (Target.Float).
   REAL, LONGREAL and a binary64 EXTENDED are folded in the host's
   LONGREAL, as they were when the host's EXTENDED was binary64, each
   result rounded to its type; a sum, difference, product or quotient of
   two REALs rounded first to 53 bits and then to 24 is rounded correctly,
   53 being at least 2 * 24 + 2.  A binary128 EXTENDED is folded in
   software.  What must round once whatever the host does -- conversions
   between formats and from and to integers -- is done in software for
   every precision.  Decimal conversion of binary128 uses gdtoa's
   m3_strtoq and m3_qtoa from m3core, which take its encoding in memory on
   any host. *)

TYPE
  HostBytes8  = ARRAY [0..7] OF BITS 8 FOR [0..255];
  HostBytes4  = ARRAY [0..3] OF BITS 8 FOR [0..255];
  HostBytes16 = ARRAY [0..15] OF BITS 8 FOR [0..255];
  Quad        = ARRAY [0..3] OF Ctypes.unsigned_int;  (* gdtoa's ULong[4] *)

CONST
  LittleEndian = Compiler.ThisEndian = Compiler.ENDIAN.LITTLE;
  FPI_Round_near = 1;           (* gdtoa's rounding modes *)

PROCEDURE Fmt (p: Precision): Format =
  BEGIN
    CASE p OF
    | Precision.Short    => RETURN Format.Binary32;
    | Precision.Long     => RETURN Format.Binary64;
    | Precision.Extended =>
        IF Target.Extended.size = 128
          THEN RETURN Format.Binary128;
          ELSE RETURN Format.Binary64;
        END;
    END;
  END Fmt;

(*------------------------------------------------------------ literals ---*)

PROCEDURE New (READONLY chars: ARRAY OF CHAR;  pre: Precision;
               VAR f: Float): BOOLEAN =
  VAR used: INTEGER;
  BEGIN
    TRY
      CASE Fmt (pre) OF
      | Format.Binary32 =>
          SetReal (Convert.ToFloat (chars, used), pre, f);
      | Format.Binary64 =>
          IF pre = Precision.Long THEN
            SetLongreal (Convert.ToLongFloat (chars, used), pre, f);
          ELSE
            (* what Convert.ToExtended reads on a binary64 host *)
            VAR tmp := NEW (REF ARRAY OF CHAR, NUMBER (chars));
            BEGIN
              FOR i := 0 TO LAST (chars) DO
                IF chars[i] = 'X' OR chars[i] = 'x'
                  THEN tmp[i] := 'e';
                  ELSE tmp[i] := chars[i];
                END;
              END;
              SetLongreal (Convert.ToLongFloat (tmp^, used), pre, f);
            END;
          END;
      | Format.Binary128 =>
          IF NOT NewQuad (chars, used, f) THEN RETURN FALSE END;
          f.pre := pre;
      END;
    EXCEPT Convert.Failed => RETURN FALSE;
    END;
    RETURN (used = NUMBER (chars));
  END New;

PROCEDURE NewQuad (READONLY chars: ARRAY OF CHAR;  VAR used: INTEGER;
                   VAR f: Float): BOOLEAN =
  (* what Convert.ToExtended reads on a binary128 host *)
  VAR
    tmp  := NEW (REF ARRAY OF CHAR, NUMBER (chars) + 1);
    eptr : Ctypes.char_star := NIL;
    q    : Quad;
  BEGIN
    FOR i := 0 TO LAST (chars) DO
      IF chars[i] = 'X' OR chars[i] = 'x'
        THEN tmp[i] := 'e';
        ELSE tmp[i] := chars[i];
      END;
    END;
    tmp[NUMBER (chars)] := '\000';
    (* m3_strtoq writes a binary128 whatever the host's EXTENDED is *)
    EVAL CConvert.strtoq (ADR (tmp[0]), ADR (eptr), FPI_Round_near,
                          LOOPHOLE (ADR (q), UNTRACED REF Ctypes.long_double)^);
    IF eptr = NIL THEN RETURN FALSE END;
    used := (eptr - ADR (tmp[0])) DIV ADRSIZE (CHAR);
    FromQuad (q, f.bits);
    RETURN TRUE;
  END NewQuad;

PROCEDURE IsInfinite (READONLY f: Float): BOOLEAN =
  (* the exponent is all ones and the fraction zero, in each of the formats *)
  VAR last, exp: INTEGER;  hi, mask: INTEGER;
  BEGIN
    (* f.bits is little-endian: the sign and exponent are in the last bytes *)
    CASE Fmt (f.pre) OF
    | Format.Binary32  => last :=  3;  exp := 16_7F80;
    | Format.Binary64  => last :=  7;  exp := 16_7FF0;
    | Format.Binary128 => last := 15;  exp := 16_7FFF;
    END;
    mask := 16_7FFF;  (* all but the sign *)
    hi := Word.And (f.bits[last] * 256 + f.bits[last-1], mask);
    IF hi # exp THEN RETURN FALSE END;
    FOR i := 0 TO last - 2 DO
      IF f.bits[i] # 0 THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END IsInfinite;

PROCEDURE Prec (READONLY f: Float): Precision =
  BEGIN
    RETURN f.pre;
  END Prec;

(*---------------------------------------------------------- arithmetic ---*)

TYPE Op = { Add, Sub, Mul, Div };

PROCEDURE Arith (op: Op;  READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  VAR x, y, z: LONGREAL;  fmt := Fmt (a.pre);
  BEGIN
    IF (a.pre # b.pre) THEN RETURN FALSE END;
    IF (op = Op.Div) AND SoftFloat.IsZero (fmt, b.bits) THEN RETURN FALSE END;
    IF fmt = Format.Binary128 THEN
      f.pre := a.pre;
      CASE op OF
      | Op.Add => SoftFloat.Add (fmt, a.bits, b.bits, f.bits);
      | Op.Sub => SoftFloat.Sub (fmt, a.bits, b.bits, f.bits);
      | Op.Mul => SoftFloat.Mul (fmt, a.bits, b.bits, f.bits);
      | Op.Div => SoftFloat.Div (fmt, a.bits, b.bits, f.bits);
      END;
    ELSE
      x := ToLongreal (a);
      y := ToLongreal (b);
      CASE op OF
      | Op.Add => z := x + y;
      | Op.Sub => z := x - y;
      | Op.Mul => z := x * y;
      | Op.Div => z := x / y;
      END;
      SetHost (z, a.pre, f);
    END;
    RETURN TRUE;
  END Arith;

PROCEDURE Add (READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  BEGIN
    RETURN Arith (Op.Add, a, b, f);
  END Add;

PROCEDURE Subtract (READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  BEGIN
    RETURN Arith (Op.Sub, a, b, f);
  END Subtract;

PROCEDURE Multiply (READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  BEGIN
    RETURN Arith (Op.Mul, a, b, f);
  END Multiply;

PROCEDURE Divide (READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  BEGIN
    RETURN Arith (Op.Div, a, b, f);
  END Divide;

PROCEDURE Mod (READONLY a, b: Float;  VAR f: Float): BOOLEAN =
  (* a - b * FLOOR (a / b), each operation rounded to the type as at run
     time, and the floor a floating-point number, whatever its magnitude. *)
  VAR q, t: Float;
  BEGIN
    IF NOT Divide (a, b, q) THEN RETURN FALSE END;
    SoftFloat.Floor (Fmt (q.pre), q.bits, q.bits);
    RETURN Multiply (b, q, t) AND Subtract (a, t, f);
  END Mod;

PROCEDURE Negate (READONLY a: Float;  VAR f: Float) =
  BEGIN
    f.pre := a.pre;
    SoftFloat.Negate (Fmt (a.pre), a.bits, f.bits);
  END Negate;

(*--------------------------------------------------------- comparisons ---*)

PROCEDURE Cmp (READONLY a, b: Float): SoftFloat.Order =
  BEGIN
    IF (a.pre # b.pre) THEN RETURN SoftFloat.Order.Unordered END;
    RETURN SoftFloat.Compare (Fmt (a.pre), a.bits, b.bits);
  END Cmp;

PROCEDURE EQ (READONLY a, b: Float): BOOLEAN =
  BEGIN
    RETURN Cmp (a, b) = SoftFloat.Order.Equal;
  END EQ;

PROCEDURE Identical (READONLY a, b: Float): BOOLEAN =
  BEGIN
    RETURN EQ (a, b)
       AND SoftFloat.SignBit (Fmt (a.pre), a.bits)
         = SoftFloat.SignBit (Fmt (b.pre), b.bits);
  END Identical;

PROCEDURE LT (READONLY a, b: Float): BOOLEAN =
  BEGIN
    RETURN Cmp (a, b) = SoftFloat.Order.Less;
  END LT;

PROCEDURE LE (READONLY a, b: Float): BOOLEAN =
  VAR c := Cmp (a, b);
  BEGIN
    RETURN c = SoftFloat.Order.Less OR c = SoftFloat.Order.Equal;
  END LE;

(*--------------------------------------------------------- conversions ---*)

PROCEDURE FloatF (READONLY a: Float;  p: Precision;  VAR f: Float): BOOLEAN =
  VAR from := Fmt (a.pre);  to := Fmt (p);
  BEGIN
    IF from = to THEN
      f.bits := a.bits;
      f.pre  := p;
    ELSIF from # Format.Binary128 AND to # Format.Binary128 THEN
      SetHost (ToLongreal (a), p, f);
    ELSE
      SoftFloat.Convert (from, a.bits, to, f.bits);
      f.pre := p;
    END;
    RETURN TRUE;
  END FloatF;

PROCEDURE FloatI (READONLY i: TInt.Int;  p: Precision;  VAR f: Float): BOOLEAN =
  VAR n := i;
  BEGIN
    IF TInt.LT (i, TInt.Zero) THEN EVAL TInt.Subtract (TInt.Zero, i, n) END;
    FOR k := 8 TO LAST (n) DO
      IF n[k] # 0 THEN RETURN FALSE END;                     (* beyond 2^64 *)
    END;
    f.pre := p;
    SoftFloat.FromInt (i, Fmt (p), f.bits);                 (* one rounding *)
    RETURN TRUE;
  END FloatI;

PROCEDURE Floor (READONLY a: Float;  VAR r: TInt.Int): BOOLEAN =
  BEGIN
    RETURN SoftFloat.ToInt (Fmt (a.pre), a.bits, IntMode.Floor, r);
  END Floor;

PROCEDURE Ceiling (READONLY a: Float;  VAR r: TInt.Int): BOOLEAN =
  BEGIN
    RETURN SoftFloat.ToInt (Fmt (a.pre), a.bits, IntMode.Ceiling, r);
  END Ceiling;

PROCEDURE Trunc (READONLY a: Float;  VAR r: TInt.Int): BOOLEAN =
  BEGIN
    RETURN SoftFloat.ToInt (Fmt (a.pre), a.bits, IntMode.Trunc, r);
  END Trunc;

PROCEDURE Round (READONLY a: Float;  VAR r: TInt.Int): BOOLEAN =
  (* Ties go to the even neighbour, as FloatMode.RoundDefault
     (NearestElseEven) says, whatever ROUND does in the compiler that
     compiled this module: before #1281 the C back end took them away from
     zero, so a compiler it built folded ROUND (2.5) to 3. *)
  BEGIN
    RETURN SoftFloat.ToInt (Fmt (a.pre), a.bits, IntMode.Round, r);
  END Round;

PROCEDURE ToLongreal (READONLY a: Float): LONGREAL =
  VAR b: Target.FloatBits;
  BEGIN
    CASE Fmt (a.pre) OF
    | Format.Binary32  => RETURN FLOAT (HostReal (a.bits), LONGREAL);
    | Format.Binary64  => RETURN HostLongreal (a.bits);
    | Format.Binary128 =>
        SoftFloat.Convert (Format.Binary128, a.bits, Format.Binary64, b);
        RETURN HostLongreal (b);
    END;
  END ToLongreal;

(*------------------------------------------------------------- strings ---*)

PROCEDURE ToChars (READONLY f: Float;  VAR buf: ARRAY OF CHAR): INTEGER =
  <*FATAL Convert.Failed *>
  VAR zz: ARRAY [0..45] OF CHAR;  len: INTEGER;
  BEGIN
    IF f.pre = Precision.Short THEN
      len := Convert.FromFloat (zz, HostReal (f.bits), 13, Convert.Style.Sci);
    ELSIF f.pre = Precision.Long THEN
      len := Convert.FromLongFloat (zz, HostLongreal (f.bits), 17,
                                    Convert.Style.Sci);
    ELSE
      len := ToCharsX (f, 36, zz);
    END;
    IF (len < 0) OR (len > NUMBER (buf)) THEN RETURN -1 END;
    SUBARRAY (buf, 0, len) := SUBARRAY (zz, 0, len);
    RETURN len;
  END ToChars;

PROCEDURE ToCharsX (READONLY f: Float;  digits: CARDINAL;
                    VAR buf: ARRAY OF CHAR): INTEGER =
  <*FATAL Convert.Failed *>
  VAR len: INTEGER;  zz := NEW (REF ARRAY OF CHAR, digits + 16);
  BEGIN
    IF Fmt (f.pre) = Format.Binary128 THEN
      len := QuadSci (f.bits, digits, zz^);
    ELSE
      (* Convert.FromExtended on a binary64 host: FromLongFloat's digits,
         with exponent 'X' *)
      len := Convert.FromLongFloat (zz^, ToLongreal (f), digits,
                                    Convert.Style.Sci);
      FOR i := 0 TO len - 1 DO
        IF zz[i] = 'D' THEN zz[i] := 'X' END;
      END;
    END;
    IF (len > NUMBER (buf)) THEN RETURN -1 END;
    SUBARRAY (buf, 0, len) := SUBARRAY (zz^, 0, len);
    RETURN len;
  END ToCharsX;

PROCEDURE QuadSci (READONLY bits: Target.FloatBits;  p: CARDINAL;
                   VAR buf: ARRAY OF CHAR): INTEGER =
  (* Convert.FromExtended (buf, v, p, Convert.Style.Sci) on a binary128
     host: m3_qtoa's p + 1 significant digits, laid out as Convert.Format
     lays out Style.Sci *)
  <*FATAL Convert.Failed *>
  VAR
    q          : Quad;
    start, end : Ctypes.char_star;
    decpt, sign: Ctypes.int;
    len, n, k  : INTEGER := 0;
    d          : REF ARRAY OF CHAR;
  BEGIN
    ToQuad (bits, q);
    start := CConvert.qtoa (ADR (q), 2, p + 1, ADR (decpt), ADR (sign),
                            ADR (end));
    n := (end - start) DIV ADRSIZE (CHAR);
    d := NEW (REF ARRAY OF CHAR, n);
    FOR i := 0 TO n - 1 DO
      d[i] := LOOPHOLE (start + i * ADRSIZE (CHAR), UNTRACED REF CHAR)^;
    END;
    CConvert.freedtoa (start);

    IF sign # 0 THEN buf[len] := '-';  INC (len) END;
    IF decpt = -32768 THEN                    (* Infinity or NaN *)
      SUBARRAY (buf, len, n) := d^;
      RETURN len + n;
    END;

    IF n > 0 THEN buf[len] := d[0];  INC (len);  k := 1 END;
    buf[len] := '.';  INC (len);
    FOR i := 1 TO MIN (n - 1, p) DO buf[len] := d[k];  INC (len);  INC (k) END;
    FOR i := 1 TO MAX (0, p - n + 1) DO buf[len] := '0';  INC (len) END;
    buf[len] := 'X';  INC (len);
    INC (len, Convert.FromInt (SUBARRAY (buf, len, NUMBER (buf) - len),
                               decpt - 1));
    RETURN len;
  END QuadSci;

(*--------------------------------------------------------------- bytes ---*)

PROCEDURE ToBytes (READONLY f: Float;  VAR buf: ARRAY OF Byte): INTEGER =
  VAR len := TargetMap.Float_types[f.pre].size DIV 8;
  BEGIN
    IF (NUMBER (buf) < len) THEN RETURN -1 END;
    FOR i := 0 TO len - 1 DO buf[i] := f.bits[i] END;
    RETURN len;
  END ToBytes;

PROCEDURE FromBytes (READONLY buf: ARRAY OF Byte;  p: Precision;
                     VAR f: Float) =
  VAR len := TargetMap.Float_types[p].size DIV 8;
  BEGIN
    <*ASSERT len <= NUMBER (buf) *>
    f.pre  := p;
    f.bits := Target.FloatBits {0, ..};
    FOR i := 0 TO len - 1 DO f.bits[i] := buf[i] END;
  END FromBytes;

(*-------------------------------------------------- the host's formats ---*)

PROCEDURE HostReal (READONLY b: Target.FloatBits): REAL =
  VAR x: REAL;  p := LOOPHOLE (ADR (x), UNTRACED REF HostBytes4);
  BEGIN
    FOR i := 0 TO 3 DO
      IF LittleEndian THEN p[i] := b[i] ELSE p[i] := b[3-i] END;
    END;
    RETURN x;
  END HostReal;

PROCEDURE HostLongreal (READONLY b: Target.FloatBits): LONGREAL =
  VAR x: LONGREAL;  p := LOOPHOLE (ADR (x), UNTRACED REF HostBytes8);
  BEGIN
    FOR i := 0 TO 7 DO
      IF LittleEndian THEN p[i] := b[i] ELSE p[i] := b[7-i] END;
    END;
    RETURN x;
  END HostLongreal;

PROCEDURE SetReal (x: REAL;  pre: Precision;  VAR f: Float) =
  VAR p := LOOPHOLE (ADR (x), UNTRACED REF HostBytes4);
  BEGIN
    f.pre  := pre;
    f.bits := Target.FloatBits {0, ..};
    FOR i := 0 TO 3 DO
      IF LittleEndian THEN f.bits[i] := p[i] ELSE f.bits[i] := p[3-i] END;
    END;
  END SetReal;

PROCEDURE SetLongreal (x: LONGREAL;  pre: Precision;  VAR f: Float) =
  VAR p := LOOPHOLE (ADR (x), UNTRACED REF HostBytes8);
  BEGIN
    f.pre  := pre;
    f.bits := Target.FloatBits {0, ..};
    FOR i := 0 TO 7 DO
      IF LittleEndian THEN f.bits[i] := p[i] ELSE f.bits[i] := p[7-i] END;
    END;
  END SetLongreal;

PROCEDURE SetHost (x: LONGREAL;  pre: Precision;  VAR f: Float) =
  (* f := x rounded to pre, whose format is not binary128 *)
  BEGIN
    IF Fmt (pre) = Format.Binary32
      THEN SetReal (FLOAT (x, REAL), pre, f);
      ELSE SetLongreal (x, pre, f);
    END;
  END SetHost;

PROCEDURE ToQuad (READONLY b: Target.FloatBits;  VAR q: Quad) =
  (* gdtoa takes a binary128 as four 32-bit words in the host's order:
     the host's own layout of a 128-bit integer *)
  VAR p := LOOPHOLE (ADR (q), UNTRACED REF HostBytes16);
  BEGIN
    FOR i := 0 TO 15 DO
      IF LittleEndian THEN p[i] := b[i] ELSE p[i] := b[15-i] END;
    END;
  END ToQuad;

PROCEDURE FromQuad (READONLY q: Quad;  VAR b: Target.FloatBits) =
  VAR p := LOOPHOLE (ADR (q), UNTRACED REF HostBytes16);
  BEGIN
    FOR i := 0 TO 15 DO
      IF LittleEndian THEN b[i] := p[i] ELSE b[i] := p[15-i] END;
    END;
  END FromQuad;

BEGIN
END TFloat.
