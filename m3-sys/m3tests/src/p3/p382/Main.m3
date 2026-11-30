(* Stores into an array held at a bit offset in a record: a field
   BITS 24 FOR ARRAY [0..2] OF CHAR after one of four bits.  The array has
   no address, so the MSIR walk copied it to a temporary to index it, and a
   store to an element went to the copy and was lost.  At a constant index
   an element now has a bit location, as a packed field has. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  C3 = ARRAY [0..2] OF CHAR;
  N3 = ARRAY [0..2] OF BITS 8 FOR [0..255];
  S3 = ARRAY [0..2] OF BITS 8 FOR [-128..127];
  P  = RECORD u: BITS 4 FOR [0..15];  v: BITS 4 FOR [-8..7] END;
  P2 = ARRAY [0..1] OF P;
  R  = RECORD b: BITS 4 FOR [0..15];  a: BITS 24 FOR C3;  c: BITS 4 FOR [0..15] END;
  Q  = RECORD b: BITS 4 FOR [0..15];  n: BITS 24 FOR N3;  c: BITS 4 FOR [0..15] END;
  Z  = RECORD b: BITS 4 FOR [0..15];  s: BITS 24 FOR S3;  c: BITS 4 FOR [0..15] END;
  T  = RECORD b: BITS 4 FOR [0..15];  p: BITS 16 FOR P2;  c: BITS 4 FOR [0..15] END;

VAR y: R;  q: Q;  z: Z;  t: T;  i := 2;  ry := NEW (REF R);

PROCEDURE Show () =
  BEGIN
    IO.Put (Fmt.Int (y.b) & " " & Fmt.Char (y.a[0]) & Fmt.Char (y.a[1]) & Fmt.Char (y.a[2])
      & " " & Fmt.Int (y.c) & " | " & Fmt.Int (q.b) & " " & Fmt.Int (q.n[0]) & " "
      & Fmt.Int (q.n[1]) & " " & Fmt.Int (q.n[2]) & " " & Fmt.Int (q.c) & " | "
      & Fmt.Int (z.b) & " " & Fmt.Int (z.s[0]) & " " & Fmt.Int (z.s[1]) & " "
      & Fmt.Int (z.s[2]) & " " & Fmt.Int (z.c) & " | " & Fmt.Int (t.b) & " "
      & Fmt.Int (t.p[0].u) & " " & Fmt.Int (t.p[0].v) & " " & Fmt.Int (t.p[1].u) & " "
      & Fmt.Int (t.p[1].v) & " " & Fmt.Int (t.c) & "\n");
  END Show;

BEGIN
  y.b := 5;  y.a := C3 {'a', 'b', 'c'};  y.c := 9;
  q.b := 6;  q.n := N3 {1, 2, 3};  q.c := 10;
  z.b := 7;  z.s := S3 {-1, 2, -3};  z.c := 11;
  t.b := 8;  t.p := P2 {P {11, -1}, P {12, 2}};  t.c := 12;
  Show ();
  y.a[2] := 'd';  q.n[0] := 255;  z.s[1] := -128;                    Show ();
  INC (q.n[1], 40);  DEC (q.n[2]);  INC (z.s[0], -i);  DEC (z.s[2], -i);
                                                                     Show ();
  WITH w = y.a[1], n = q.n[2], s = z.s[0] DO
    w := 'W';  n := n + 5;  s := -s;
  END;                                                               Show ();
  WITH w = y.a DO w[0] := 'A' END;                                   Show ();
  t.p[1].u := 15;  t.p[0].v := -8;  INC (t.p[1].v);                  Show ();
  t.p[0] := P {i, -i};                                               Show ();
  (* at an index that is not a constant, read *)
  IO.Put (Fmt.Char (y.a[i]) & " " & Fmt.Int (q.n[i - 2]) & " " & Fmt.Int (z.s[i - 1])
          & " " & Fmt.Int (t.p[i - 1].u) & " " & Fmt.Int (t.p[i - 2].v) & "\n");
  ry.b := 1;  ry.c := 2;  ry.a := y.a;  ry.a[1] := 'r';
  IO.Put (Fmt.Int (ry.b) & " " & Fmt.Char (ry.a[0]) & Fmt.Char (ry.a[1])
          & Fmt.Char (ry.a[i]) & " " & Fmt.Int (ry.c) & "\n");
END Main.
