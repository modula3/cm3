(* Packed designators in other places: ADR of an element of a packed array
   that is at a whole byte; the initial value of a long array of elements
   under a byte whose type excludes zero; an open array assigned to a
   fixed-array view of a variable of another type; INC and DEC of fields
   and elements of elements of packed arrays; the initial values of a
   packed array whose element type excludes zero, stored in the elements'
   own bits, not past the array.  The bytes ADR reaches depend on the
   target's byte order (stdout.pgm-big_endian).  The open array sets an
   integer's least significant byte to 1, so that each integer, and each
   traced reference made of one, is odd: a tagged reference, which the
   collector's barriers leave alone. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt;

TYPE
  Nib = BITS 4 FOR [0 .. 15];
  B24 = BITS 24 FOR [0 .. 16_FFFFFF];
  R   = RECORD x, w: BITS 4 FOR [0 .. 15];  y, z: BITS 8 FOR [0 .. 255] END;
  One = BITS 4 FOR [1 .. 10];
  AW  = ARRAY [0 .. BYTESIZE (INTEGER) - 1] OF CHAR;
  O   = OBJECT r: REF INTEGER;  i: INTEGER END;
  PR  = RECORD a: BITS 3 FOR [0 .. 7];  b: BITS 5 FOR [0 .. 31];
               c: BITS 8 FOR [0 .. 255] END;
  PE  = BITS 12 FOR RECORD f: BITS 4 FOR [0 .. 15];  g: BITS 8 FOR [0 .. 255] END;
  Row = BITS 12 FOR ARRAY [0 .. 2] OF BITS 4 FOR [0 .. 15];

VAR
  nibs: ARRAY [0 .. 7] OF Nib;
  b24s: ARRAY [0 .. 0] OF B24;  (* two would cross a 32-bit word *)
  rs: ARRAY [0 .. 2] OF BITS 24 FOR R;
  p: UNTRACED REF [0 .. 255];
  i := 1;
  gref: REF INTEGER;  gint: INTEGER;  go := NEW (O);
  chars: AW;
  lo, next: INTEGER;  (* the indexes in AW of an integer's least significant
                         byte and of the byte above it *)
  pr: PR;  ae: ARRAY [0 .. 1] OF PE;  rows: ARRAY [0 .. 3] OF Row;
  rp := NEW (REF PR);  sq: ARRAY [0 .. 3], [0 .. 3] OF BITS 4 FOR [0 .. 15];
  nr := NEW (REF RECORD a: ARRAY [0 .. 299] OF BITS 4 FOR [-8 .. -1];
                       tail: BITS 8 FOR [0 .. 255] END);

PROCEDURE I (v: INTEGER) = BEGIN IO.Put (Fmt.Int (v) & " ") END I;

PROCEDURE Adr () =
  BEGIN
    nibs[0] := 3;  nibs[1] := 9;  nibs[4] := 5;  nibs[5] := 12;
    p := ADR (nibs[0]);  I (p^);
    b24s[0] := 16_010203;
    p := ADR (b24s[i - 1]);  I (p^);
    rs[2].z := 77;  rs[1].x := 5;  rs[1].w := 10;  rs[1].y := 16_BC;
    p := ADR (rs[i + 1].z);  I (p^);
    p := ADR (rs[i]);  I (p^);
    IO.Put ("\n");
  END Adr;

PROCEDURE Init () =
  VAR a: ARRAY [0 .. 299] OF One;  n := 0;
  BEGIN
    FOR k := 0 TO LAST (a) DO INC (n, a[k]) END;
    I (a[0]);  I (a[299]);  I (n);
    IO.Put ("\n");
  END Init;

PROCEDURE T1 (READONLY o: ARRAY OF CHAR) =
  BEGIN LOOPHOLE (gint, AW) := o;  I (gint) END T1;
PROCEDURE T2 (READONLY o: ARRAY OF CHAR) =
  VAR l: INTEGER;  BEGIN LOOPHOLE (l, AW) := o;  I (l) END T2;
PROCEDURE T3 (READONLY o: ARRAY OF CHAR) =
  BEGIN LOOPHOLE (go.i, AW) := o;  I (go.i) END T3;
PROCEDURE T4 (READONLY o: ARRAY OF CHAR) =
  BEGIN LOOPHOLE (gref, AW) := o;  I (LOOPHOLE (gref, INTEGER));  gref := NIL END T4;
PROCEDURE T5 (READONLY o: ARRAY OF CHAR) =
  BEGIN LOOPHOLE (go.r, AW) := o;  I (LOOPHOLE (go.r, INTEGER));  go.r := NIL END T5;
PROCEDURE T6 (READONLY o: ARRAY OF CHAR) =
  VAR l: INTEGER;
  BEGIN
    WITH w = LOOPHOLE (l, AW) DO w := o;  w[next] := '\001' END;  I (l);
  END T6;
PROCEDURE T7 () =
  BEGIN LOOPHOLE (gref, AW) := chars;  I (LOOPHOLE (gref, INTEGER));  gref := NIL END T7;

PROCEDURE Incs () =
  BEGIN
    pr.c := 4;  INC (LOOPHOLE (pr.c, [0 .. 255]), 3);  I (pr.c);
    INC (ae[i].f, 3);  INC (ae[i - 1].g, 200);  DEC (ae[i].f);  I (ae[1].f);  I (ae[0].g);
    INC (rows[i][2], 5);  INC (rows[i + 1][i], 3);  DEC (rows[i + 1][i]);
    I (rows[1][2]);  I (rows[2][1]);
    INC (rp.a, 2);  INC (rp^.b, 30);  INC (rp.c, 255);  I (rp.a);  I (rp.b);  I (rp.c);
    INC (sq[i][i + 1], 9);  INC (sq[i + 1, 0]);  I (sq[1, 2]);  I (sq[2, 0]);
    IO.Put ("\n");
  END Incs;

BEGIN
  Adr ();
  Init ();
  gint := 1;
  IF LOOPHOLE (gint, AW)[0] = '\001' THEN
    lo := 0;  next := 1;
  ELSE
    lo := LAST (AW);  next := lo - 1;
  END;
  FOR k := 0 TO LAST (chars) DO chars[k] := '\000' END;
  chars[lo] := '\001';
  T1 (chars);  T2 (chars);  T3 (chars);  T4 (chars);  T5 (chars);  T6 (chars);  T7 ();
  IO.Put ("\n");
  Incs ();
  I (nr.a[0]);  I (nr.a[299]);  I (nr.tail);  IO.Put ("\n");
END Main.
