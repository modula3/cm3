MODULE Main;

(* A LONGINT in a packed field, or an element, of a word or less.  A store to
   part of a word loads the word first, and so does a load of an element at a
   run-time index.  On a 32-bit target the front end then took that word for a
   LONGINT, and the back end refused the code. *)

IMPORT Test;

TYPE
  L28 = [0L .. 16_1000000L];
  S12 = [-2048L .. 2047L];
  S16 = [-32768L .. 32767L];
  R = RECORD
    a: BITS 28 FOR L28 := 0L;
    b: BITS 4 FOR [0 .. 15] := 9;
    c: BITS 4 FOR [0 .. 15] := 9;
    d: BITS 12 FOR S12 := -1L;                (* not at the word's start *)
    e: BITS 16 FOR S16 := -2L;
    f: BITS 32 FOR [-16_7FFFFFFFL - 1L .. 16_7FFFFFFFL] := 5L;
  END;
  A = ARRAY [0 .. 7] OF BITS 4 FOR [0L .. 15L];
  B = ARRAY [0 .. 3] OF BITS 16 FOR S16;

PROCEDURE Same (READONLY r: R;  a, d, e, f: LONGINT) =
  BEGIN
    Test.checkN (r.a, a);  Test.checkN (r.d, d);  Test.checkN (r.e, e);
    Test.checkN (r.f, f);
    Test.checkI (r.b, 9);  Test.checkI (r.c, 9);
  END Same;

PROCEDURE Fields (VAR r: R) =
  BEGIN
    Same (r, 0L, -1L, -2L, 5L);
    r.a := 16_1000000L;  Same (r, 16_1000000L, -1L, -2L, 5L);
    r.d := 2047L;        Same (r, 16_1000000L, 2047L, -2L, 5L);
    r.e := -32768L;      Same (r, 16_1000000L, 2047L, -32768L, 5L);
    r.f := -7L;          Same (r, 16_1000000L, 2047L, -32768L, -7L);
    DEC (r.a, 3L);  DEC (r.d, 4095L);  INC (r.e, 32769L);  INC (r.f);
    Same (r, 16_FFFFFDL, -2048L, 1L, -6L);
    WITH a = r.a, d = r.d DO  a := 1L;  INC (d)  END;
    Same (r, 1L, -2047L, 1L, -6L);
  END Fields;

PROCEDURE Elements (VAR a: A;  VAR b: B) =
  BEGIN
    FOR i := 0 TO 7 DO a[i] := VAL (15 - i, LONGINT) END;
    FOR i := 0 TO 3 DO b[i] := VAL (-1000 * i, LONGINT) END;
    a[3] := 1L;  INC (a[5], 2L);  b[2] := 7L;
    FOR i := 0 TO 7 DO
      IF    i = 3 THEN Test.checkN (a[i], 1L);
      ELSIF i = 5 THEN Test.checkN (a[i], 12L);
      ELSE             Test.checkN (a[i], VAL (15 - i, LONGINT));
      END;
    END;
    FOR i := 0 TO 3 DO
      IF i = 2 THEN Test.checkN (b[i], 7L);
      ELSE Test.checkN (b[i], VAL (-1000 * i, LONGINT));
      END;
    END;
    WITH e = b[1] DO  e := e * 2L;  Test.checkN (b[1], -2000L)  END;
  END Elements;

VAR
  r: R;  ref := NEW (REF R);
  a: A;  b: B;
BEGIN
  Fields (r);  Fields (ref^);
  Elements (a, b);
  Test.done ();
END Main.
