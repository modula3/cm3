(* An ordinal packed into more bits than it needs (BITS 16 FOR
   [-100 .. 100]), outside a record or array: as a variable, a VALUE and a
   READONLY formal, a result, a referent and a WITH alias of one of those.
   Such a value is represented as its type less the BITS FOR, and an
   assignment stored it so, in eight bits; but a variable was declared and
   loaded, a referent loaded, and INC and DEC done, at the packed size:
   -3 read back 253, and a READONLY formal read the bytes after its
   actual.  In a record the field is the packed size both ways, and was
   right. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  N16 = BITS 16 FOR [-100 .. 100];
  N32 = BITS 32 FOR [-100 .. 100];
  N24 = BITS 24 FOR [-100 .. 100];
  U16 = BITS 16 FOR [0 .. 200];
  E16 = BITS 16 FOR BOOLEAN;
  R   = RECORD b: N32;  c: N24;  d: BITS 8 FOR [0 .. 255];  a: N16;  f: U16 END;

VAR
  a: N16;  b: N32;  c: N24;  f: U16;  e: E16;  m := -3;  bad := 0;  r: R;
  ra := NEW (REF N16);  rb := NEW (REF N32);  rc := NEW (REF N24);

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE P (va: N16;  READONLY ra: N16;  vb: N32;  READONLY rb: N32;
             vc: N24;  READONLY rc: N24;  READONLY rf: U16;  ve: E16) =
  BEGIN
    Chk ("va", va, -3);  Chk ("ra", ra, -3);  Chk ("vb", vb, -3);  Chk ("rb", rb, -3);
    Chk ("vc", vc, -3);  Chk ("rc", rc, -3);  Chk ("rf", rf, 200);
    Chk ("ve", ORD (ve), 1);
    va := va - 1;  vb := vb - 1;  vc := vc - 1;
    Chk ("va2", va, -4);  Chk ("vb2", vb, -4);  Chk ("vc2", vc, -4);
  END P;

PROCEDURE F (x: INTEGER): N24 =
  BEGIN
    RETURN x;
  END F;

BEGIN
  a := m;  b := m;  c := m;  f := 200;  e := m < 0;
  Chk ("a", a, -3);  Chk ("b", b, -3);  Chk ("c", c, -3);  Chk ("f", f, 200);
  Chk ("e", ORD (e), 1);
  P (a, a, b, b, c, c, f, e);
  P (m, m, m, m, m, m, 200, TRUE);
  Chk ("F", F (m) + F (-100), -103);
  ra^ := m;  rb^ := m;  rc^ := m;
  Chk ("ra^", ra^, -3);  Chk ("rb^", rb^, -3);  Chk ("rc^", rc^, -3);
  P (ra^, ra^, rb^, rb^, rc^, rc^, f, e);
  r.a := m;  r.b := m;  r.c := m;  r.d := 255;  r.f := 200;
  Chk ("r.a", r.a, -3);  Chk ("r.b", r.b, -3);  Chk ("r.c", r.c, -3);  Chk ("r.f", r.f, 200);
  P (r.a, r.a, r.b, r.b, r.c, r.c, r.f, e);
  WITH x = a, y = c, z = ra^, w = f DO
    Chk ("x", x, -3);  Chk ("y", y, -3);  Chk ("z", z, -3);  Chk ("w", w, 200);
    x := x - 1;  y := y - 1;  z := -100;  w := w - 1;
  END;
  Chk ("a2", a, -4);  Chk ("c2", c, -4);  Chk ("ra2", ra^, -100);  Chk ("f2", f, 199);
  Chk ("r.d", r.d, 255);  Chk ("r.b2", r.b, -3);
  INC (a, m);  INC (c, m);  INC (r.a, m);  INC (r.c, m);  DEC (rc^, 90);  DEC (f, 99);
  Chk ("a3", a, -7);  Chk ("c3", c, -7);  Chk ("r.a3", r.a, -6);  Chk ("r.c3", r.c, -6);
  Chk ("rc3", rc^, -93);  Chk ("f3", f, 100);  Chk ("b3", b, -3);
  Chk ("cmp", ORD (a < 0) + ORD (c < b) + ORD (MIN (a, c) = -7) + ORD (ABS (rc^) = 93), 4);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
