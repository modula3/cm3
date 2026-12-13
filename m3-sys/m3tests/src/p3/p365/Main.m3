(* LOOPHOLE.  Of a designator with no byte address (a field or element
   under a byte) it is still that designator: a WITH alias of it, an
   assignment to it and INC of it reach the bits.  Of a record to a scalar
   of its size it is the record's bits, not its address.  Of a value to a
   structure it can be selected from: which byte is at index 0 depends on
   the target's byte order (stdout.pgm-big_endian). *)
UNSAFE MODULE Main;
IMPORT IO, Fmt, Word;

TYPE
  Byte  = BITS 8 FOR [0 .. 255];
  N4    = BITS 4 FOR [0 .. 15];
  M4    = BITS 4 FOR [1 .. 15];
  PA    = ARRAY [0 .. 7] OF N4;
  PR    = RECORD
            a: BITS 3 FOR [0 .. 7];
            b: BITS 5 FOR [0 .. 31];
            c: Byte;
          END;
  E3    = BITS 3 FOR {A, B, C, D, E, F, G, H};
  R1    = RECORD x: INTEGER END;
  Bytes = ARRAY [0 .. BYTESIZE (INTEGER) - 1] OF Byte;
  RB    = RECORD lo: Byte;  rest: ARRAY [2 .. BYTESIZE (INTEGER)] OF Byte END;

VAR k := 3;  pr: PR;

PROCEDURE P (s: TEXT;  i: INTEGER) =
  BEGIN
    IO.Put (s & " = " & Fmt.Int (i) & "\n");
  END P;

PROCEDURE F (): INTEGER =
  (* 4 in the least significant byte, 9 in the most *)
  BEGIN
    RETURN Word.Or (16_020304, Word.LeftShift (9, BITSIZE (INTEGER) - 8));
  END F;

PROCEDURE Alias () =
  VAR a: PA;
  BEGIN
    FOR i := 0 TO 7 DO a[i] := 0 END;
    WITH w = LOOPHOLE (a[k], M4) DO w := 7;  P ("alias write", a[k]) END;
    a[k] := 9;
    WITH w = LOOPHOLE (a[k], M4) DO a[k] := 4;  P ("alias read", w) END;
    P ("neighbours", a[k - 1] + a[k + 1]);
  END Alias;

PROCEDURE Update () =
  BEGIN
    pr.a := 1;  pr.b := 4;  pr.c := 0;
    INC (LOOPHOLE (pr.a, E3), 3);
    P ("inc", pr.a);
    DEC (LOOPHOLE (pr.b, BITS 5 FOR [0 .. 31]), 3);
    P ("dec", pr.b);
    LOOPHOLE (pr.b, BITS 5 FOR [-16 .. 15]) := -1;
    P ("assign", pr.b);
    P ("others", pr.a + pr.c);
  END Update;

PROCEDURE Bits () =
  VAR r: R1;  a: ADDRESS;
  BEGIN
    r.x := 16_5678;
    a := LOOPHOLE (r, ADDRESS);
    P ("record bits", ORD (LOOPHOLE (a, INTEGER) = 16_5678));
  END Bits;

PROCEDURE Temp () =
  BEGIN
    P ("value as array", LOOPHOLE (F (), Bytes)[0]);
    P ("value as record", LOOPHOLE (F () + 1, RB).lo);
  END Temp;

BEGIN
  Alias ();
  Update ();
  Bits ();
  Temp ();
END Main.
