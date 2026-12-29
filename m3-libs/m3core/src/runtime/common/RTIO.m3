(* Copyright (C) 1994, Digital Equipment Corporation.       *)
(* All rights reserved.                                     *)
(* See the file COPYRIGHT for a full description.           *)
(*                                                          *)
(* Last modified on Mon Nov 21 08:21:27 PST 1994 by kalsow  *)
(*      modified on Fri Apr  9 09:54:23 PDT 1993 by muller  *)

UNSAFE MODULE RTIO;

IMPORT Long, RT0, Text, Word;

VAR
  len : INTEGER := 0;
  buf : ARRAY [0..4095] OF CHAR;

PROCEDURE PutChar (c: CHAR) =
  BEGIN
    buf [len] := c;
    INC (len);
    IF (len > LAST (buf)) THEN Flush (); END;
  END PutChar;

PROCEDURE PutChars (a: ADDRESS;  n: INTEGER) =
  VAR p : RT0.String := a;
  BEGIN
    WHILE (n > 0) DO
      PutChar (p^);
      INC (p, BYTESIZE (p^));
      DEC (n);
    END;
  END PutChars;

PROCEDURE PutString (s: ADDRESS) =
  VAR p : RT0.String := s;
  BEGIN
    IF (p = NIL) THEN RETURN; END;
    WHILE (p^ # '\000') DO
      PutChar (p^);
      INC (p, BYTESIZE (p^));
    END;
  END PutString;

PROCEDURE PutInt (i: INTEGER;  width: INTEGER) =
  VAR
    num : ARRAY [0..30] OF CHAR;
    len := FromInt (ADR (num[0]), i, 10);
  BEGIN
    FOR i := 1 TO width - len DO PutChar (' ') END;
    PutChars (ADR (num[0]), len);
  END PutInt;

PROCEDURE FmtHex (i: INTEGER): TEXT =
(* copied from PutHex; PutHex may not call this,
 * as it violates the no-allocation contract
 * of most of this interface *)
  VAR
    width := 0;
    num : ARRAY [0..30] OF CHAR;
    len := FromUnsigned (ADR (num[2]), i, 16) + 2;
  BEGIN
    FOR i := 1 TO width - len DO PutChar (' ') END;
    num[0] := '0';
    num[1] := 'x';
    RETURN Text.FromChars (SUBARRAY (num, 0, len));
  END FmtHex;

PROCEDURE PutHex (i: INTEGER;  width: INTEGER) = 
  VAR
    num : ARRAY [0..30] OF CHAR;
    len := FromUnsigned (ADR (num[2]), i, 16) + 2;
  BEGIN
    FOR i := 1 TO width - len DO PutChar (' ') END;
    num[0] := '0';
    num[1] := 'x';
    PutChars (ADR (num[0]), len);
  END PutHex;

PROCEDURE FmtAddr (a: ADDRESS): TEXT =
  BEGIN
    RETURN FmtHex (LOOPHOLE (a, INTEGER));
  END FmtAddr;

PROCEDURE PutAddr (a: ADDRESS;  width: INTEGER) =
  BEGIN
    PutHex (LOOPHOLE (a, INTEGER), width);
  END PutAddr;

PROCEDURE FmtRef (r: REFANY): TEXT =
  BEGIN
    RETURN FmtAddr (LOOPHOLE (r, ADDRESS));
  END FmtRef;

PROCEDURE PutRef (r: REFANY) =
  BEGIN
    PutAddr (LOOPHOLE (r, ADDRESS), 0);
  END PutRef;

PROCEDURE PutBytes (a: ADDRESS;  count: INTEGER) =
  CONST Hex = ARRAY [0..15] OF CHAR {
                   '0', '1', '2', '3', '4', '5', '6', '7',
                   '8', '9', 'A', 'B', 'C', 'D', 'E', 'F' };
  VAR p : RT0.String := a;
  BEGIN
    WHILE (count > 0) DO
      PutChar (Hex [ORD (p^) DIV 16]);
      PutChar (Hex [ORD (p^) MOD 16]);
      INC (p, BYTESIZE (p^));
      DEC (count);
    END;
  END PutBytes;

PROCEDURE PutLong (i: LONGINT) =
  BEGIN
    IF (i < 0L)
      THEN PutChar ('-');  PutUnsignedLong (Long.Minus (0L, i), 10L);
      ELSE PutUnsignedLong (i, 10L);
    END;
  END PutLong;

PROCEDURE PutLongHex (i: LONGINT) =
  BEGIN
    PutChar ('0');
    PutChar ('x');
    PutUnsignedLong (i, 16L);
  END PutLongHex;

PROCEDURE PutText (t: TEXT) =
  BEGIN
    FOR i := 0 TO Text.Length (t)-1 DO
      PutChar (Text.GetChar (t, i));
    END;
  END PutText;

PROCEDURE Flush () =
  BEGIN
    IF (len > 0) THEN
      Write (ADR (buf[0]), len);
      len := 0;
    END;
  END Flush;

(*----------------------------------------------------- internal routines ---*)


TYPE  Base = [2..16];
CONST Digits = ARRAY [0..15] OF CHAR {
                   '0', '1', '2', '3', '4', '5', '6', '7',
                   '8', '9', 'a', 'b', 'c', 'd', 'e', 'f' };

PROCEDURE FromInt (buf    : UNTRACED REF CHAR;
                   value  : INTEGER;
                   base   : Base := 10): INTEGER =
  VAR
    nDigits : INTEGER := 0;
    minus   : BOOLEAN := FALSE;
    bump    : BOOLEAN := FALSE;
    i, j    : INTEGER;
    c       : CHAR;
    result  : ARRAY [0..BITSIZE (INTEGER)] OF CHAR;

  BEGIN
    IF (value = 0) THEN
      result[0] := '0';
      nDigits := 1;
    ELSE (* handle a non-zero number *)
      (* get rid of negative numbers *)
      IF (value < 0) THEN
        IF (value = FIRST (INTEGER)) THEN
          (* 2's complement makes FIRST(INTEGER) a special case *)
          bump := TRUE;
	  INC (value);
        END;
        minus := TRUE;
        value := -value;
        <* ASSERT value > 0 *>
      END;

      (* convert the bulk of the digits *)
      WHILE (value > 0) DO
        result [nDigits] := Digits [value MOD base];
        value := value DIV base;
        INC (nDigits);
      END;

      (* fixup FIRST (INTEGER) *)
      IF (bump) THEN
        result [nDigits] := '0';
        j := 0;
        LOOP
          c := result [j];
          IF (c <= '9')
            THEN i := ORD (c) - ORD ('0');
            ELSE i := ORD (c) - ORD ('a') + 10;
          END;
          INC (i);
	  IF (i < base) THEN  result [j] := Digits [i];  EXIT END;
	  result [j] := '0';
	  INC (j);
        END;
        nDigits := MAX (nDigits, j+1);
      END;
    END;

    (* build the result buffer *)
    j := 0;
    IF (minus)  THEN buf^ := '-';  j := 1; INC (buf, BYTESIZE (buf^)); END;
    FOR k := nDigits-1 TO 0 BY -1 DO
      buf^ := result [k];  INC (j); INC (buf, BYTESIZE (buf^));
    END;

    RETURN j;
  END FromInt;

PROCEDURE FromUnsigned (buf    : UNTRACED REF CHAR;
                        value  : INTEGER;
                        base   : Base := 10): INTEGER =
  VAR
    nDigits : INTEGER := 0;
    j       : INTEGER;
    result  : ARRAY [0..BITSIZE (INTEGER)] OF CHAR;
  BEGIN
    IF (value = 0) THEN
      result[0] := '0';
      nDigits := 1;
    ELSE
      (* convert the bulk of the digits *)
      WHILE (value # 0) DO
        result [nDigits] := Digits [Word.Mod (value, base)];
        value := Word.Divide (value, base);
        INC (nDigits);
      END;
    END;

    (* build the result buffer *)
    j := 0;
    FOR k := nDigits-1 TO 0 BY -1 DO
      buf^ := result [k];  INC (j); INC (buf, BYTESIZE (buf^));
    END;

    RETURN j;
  END FromUnsigned;

PROCEDURE PutUnsignedLong (value: LONGINT;  base: LONGINT) =
  VAR
    num   : ARRAY [0..BITSIZE (LONGINT)] OF CHAR;
    first : INTEGER := NUMBER (num);
  BEGIN
    REPEAT
      DEC (first);
      num [first] := Digits [VAL (Long.Mod (value, base), INTEGER)];
      value := Long.Divide (value, base);
    UNTIL (value = 0L);
    PutChars (ADR (num[first]), NUMBER (num) - first);
  END PutUnsignedLong;

BEGIN
END RTIO.
