UNSAFE MODULE Main;

(* A REAL packed into its 32 bits at a bit offset that is not a byte, and at
   a byte that is not a multiple of four: its bits are stored and read, not
   its value converted to an integer.  Records that hold one are compared
   field by field, the REAL as a number.  The field crosses a 32-bit word, so
   this is for 64-bit targets. *)

IMPORT Test;

TYPE
  P = RECORD b: BITS 3 FOR [0..7];  r: BITS 32 FOR REAL;  c: BITS 5 FOR [0..31] END;
  Q = RECORD b: BITS 8 FOR [0..255];  r: BITS 32 FOR REAL END;

VAR z := 0.0;  i := 1;

PROCEDURE Twice (READONLY r: REAL): REAL = BEGIN RETURN r * 2.0 END Twice;
PROCEDURE Thrice (r: REAL): REAL = BEGIN RETURN r * 3.0 END Thrice;

PROCEDURE OddBit () =
  VAR r, s: P;  a, b: ARRAY [0..2] OF P;
  BEGIN
    r.b := 5;  r.r := 1.5 + z;  r.c := 9;
    s := r;
    Test.checkR (r.r, 1.5);
    Test.checkR (Thrice (r.r), 4.5);
    Test.checkR (Twice (r.r), 3.0);
    Test.check (r = s);
    r.r := -0.375;
    Test.checkR (r.r, -0.375);
    Test.checkI (r.b, 5);  Test.checkI (r.c, 9);
    Test.check (r # s);
    r.r := z;  s.r := -z;
    Test.check (r = s);
    r.r := z / z;  s.r := r.r;
    Test.check (r # s);
    FOR k := 0 TO 2 DO a[k].b := k;  a[k].r := FLOAT (k) + 0.25;  a[k].c := 3 * k END;
    b := a;
    Test.checkR (a[i].r, 1.25);  Test.checkR (a[2].r, 2.25);
    Test.check (a = b);
    a[i].r := z;  b[i].r := -z;
    Test.check (a = b);
    a[i].r := 7.0;
    Test.check (a # b);
    Test.checkI (a[i].b, 1);  Test.checkI (a[i].c, 3);
  END OddBit;

PROCEDURE OddByte () =
  VAR r, s: Q;
  BEGIN
    r.b := 5;  r.r := 2.5 + z;
    s := r;
    Test.checkR (r.r, 2.5);
    Test.checkR (Thrice (r.r), 7.5);
    Test.checkR (Twice (r.r), 5.0);
    Test.checkI (r.b, 5);
    Test.check (r = s);
    r.r := z;  s.r := -z;
    Test.check (r = s);
    r.r := z / z;  s.r := r.r;
    Test.check (r # s);
  END OddByte;

(* its bits seen as another type, and another's as a REAL *)
PROCEDURE Loophole () =
  TYPE Int32 = BITS 32 FOR [-16_7FFFFFFF - 1 .. 16_7FFFFFFF];
  VAR p: P;  i: RECORD b: BITS 3 FOR [0..7];  i: Int32;  c: BITS 29 FOR [0..1] END;
  BEGIN
    p.r := 1.5;
    Test.checkI (LOOPHOLE (p.r, Int32), 16_3FC00000);
    p.r := -2.0;
    Test.checkI (LOOPHOLE (p.r, Int32), -16_40000000);
    i.i := 16_3FC00000;
    Test.checkR (LOOPHOLE (i.i, REAL), 1.5);
  END Loophole;

BEGIN
  OddBit ();
  Loophole ();
  OddByte ();
  Test.done ();
END Main.
