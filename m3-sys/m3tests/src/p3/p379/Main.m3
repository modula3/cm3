(* Arrays of elements a byte or more wide that are still addressed by bit
   (BITS 10 FOR ..., three to a word): array constructors with elements
   that are not constants.  Each element is stored at its own bit
   position, not as whole bytes.  The compiler used to take an element at
   bit 10 for an internal error. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  T10   = BITS 10 FOR [0..1023];
  A10   = ARRAY [0..2] OF T10;
  S10   = BITS 10 FOR [-512..511];
  SA    = ARRAY [0..2] OF S10;
  T12   = BITS 12 FOR [0..4095];
  A12   = ARRAY [0..1] OF T12;
  T9    = BITS 9 FOR [0..511];
  A9    = ARRAY [0..2] OF T9;
  Color = {Red, Green, Blue, Black};
  E10   = BITS 10 FOR Color;
  AE    = ARRAY [0..2] OF E10;
  R     = RECORD c: CHAR;  a: A10;  s: SA;  d: INTEGER END;
  AA    = ARRAY [0..1] OF A10;
  I3    = ARRAY [0..2] OF INTEGER;
  (* A field that excludes zero, at bit 4: its initial value is stored in
     its own four bits, not in its base type's byte. *)
  NZ    = BITS 4 FOR [-8 .. -1];
  PE    = BITS 8 FOR RECORD y: BITS 4 FOR [0 .. 15];  x: NZ END;
  PR1   = RECORD a: ARRAY [0 .. 1] OF PE;  tail: BITS 8 FOR [0 .. 255] END;
  PR3   = RECORD y: BITS 4 FOR [0 .. 15];  x: NZ;  tail: BITS 8 FOR [0 .. 255] END;

CONST
  C10 = A10 {1, 1000, 3};
  CS  = SA {-1, -512, 511};
  CR  = R {'q', A10 {1023, 0, ..}, SA {-2, ..}, 7};

VAR n := 1000;  i := 2;  bad := 0;  col := Color.Blue;
    g10 := C10;  gs := CS;  gr := CR;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE Chk10 (what: TEXT;  READONLY a: A10;  READONLY w: I3) =
  BEGIN
    FOR k := 0 TO 2 DO Chk (what & "[" & Fmt.Int (k) & "]", a[k], w[k]) END;
  END Chk10;

PROCEDURE ByVal (a: A10): INTEGER =
  BEGIN
    a[1] := 9;
    RETURN a[0] + a[1] + a[2];
  END ByVal;

PROCEDURE ByVar (VAR a: A10) =
  BEGIN
    a[i] := a[i - 1] + 1;
  END ByVar;

PROCEDURE Make (x: INTEGER): A10 =
  BEGIN
    RETURN A10 {x, x + 1, ..};
  END Make;

VAR v, u: A10;  s: SA;  t: A12;  q: A9;  e: AE;  r, r2: R;  aa: AA;
    ra: REF A10;
    pr1: REF PR1;  pr3: REF PR3;
BEGIN
  v := A10 {n, 7, ..};                 Chk10 ("c1", v, I3 {1000, 7, 7});
  v[i] := 99;                          Chk10 ("c2", v, I3 {1000, 7, 99});
  v := A10 {n - 1, n - 2, n - 3};      Chk10 ("c3", v, I3 {999, 998, 997});
  u := v;                              Chk10 ("c4", u, I3 {999, 998, 997});
  Chk ("eq1", ORD (u = v), 1);
  u[i] := 0;                           Chk ("eq2", ORD (u = v), 0);
  Chk ("eq3", ORD (A10 {1, n, 3} = C10), 1);
  Chk ("eq4", ORD (v = A10 {n - 1, n - 2, n - 3}), 1);
  Chk ("eq5", ORD (g10 = A10 {1, n, i + 1}), 1);
  FOR k := 0 TO 2 DO INC (v[k], k + 1) END;
                                       Chk10 ("c5", v, I3 {1000, 1000, 1000});
  s := SA {-n DIV 2, i, ..};
  Chk ("s0", s[0], -500);  Chk ("s1", s[1], 2);  Chk ("s2", s[2], 2);
  s[i] := -7;  s[i - 2] := -512;
  Chk ("s3", s[0], -512);  Chk ("s4", s[1], 2);  Chk ("s5", s[2], -7);
  s := SA {-1, ..};                    Chk ("s6", s[0] + s[1] + s[2], -3);
  Chk ("s7", gs[i - 1], -512);  Chk ("s8", ORD (gs = SA {-1, -n + 488, n - 489}), 1);
  t := A12 {n * 4, n};
  Chk ("t0", t[0], 4000);  Chk ("t1", t[1], 1000);
  t[i - 2] := 4095;                    Chk ("t2", t[0], 4095);  Chk ("t3", t[1], 1000);
  t := A12 {n, ..};                    Chk ("t4", t[0] + t[1], 2000);
  q := A9 {i, n DIV 2, ..};
  Chk ("q0", q[0], 2);  Chk ("q1", q[1], 500);  Chk ("q2", q[2], 500);
  q[i - 1] := 511;                     Chk ("q3", q[0], 2);  Chk ("q4", q[1], 511);
  Chk ("q5", q[2], 500);
  e := AE {col, Color.Black, ..};
  Chk ("e0", ORD (e[0]), 2);  Chk ("e1", ORD (e[1]), 3);  Chk ("e2", ORD (e[2]), 3);
  e[i] := Color.Red;                   Chk ("e3", ORD (e[1]), 3);  Chk ("e4", ORD (e[2]), 0);
  Chk ("e5", ORD (e = AE {col, Color.Black, Color.Red}), 1);
  v := A10 {n, 1, 2};
  Chk ("p1", ByVal (v), 1000 + 9 + 2);  Chk10 ("p2", v, I3 {1000, 1, 2});
  ByVar (v);                           Chk10 ("p3", v, I3 {1000, 1, 2});
  v := Make (n - 10);                  Chk10 ("p4", v, I3 {990, 991, 991});
  Chk10 ("p5", Make (i), I3 {2, 3, 3});
  Chk ("p6", Make (i)[i], 3);
  Chk ("p7", ByVal (A10 {n, n, ..}), 2009);
  r.c := 'x';  r.d := -1;  r.a := A10 {n, i, ..};  r.s := SA {-i, ..};
  Chk10 ("r1", r.a, I3 {1000, 2, 2});  Chk ("r2", r.s[0] + r.s[1] + r.s[2], -6);
  Chk ("r3", ORD (r.c), ORD ('x'));  Chk ("r4", r.d, -1);
  r.a[i] := 1023;  r.s[i] := 511;  r.s[0] := -512;
  Chk10 ("r5", r.a, I3 {1000, 2, 1023});
  Chk ("r6", r.s[0], -512);  Chk ("r7", r.s[2], 511);  Chk ("r8", r.s[1], -2);
  Chk ("r9", ORD (r.c), ORD ('x'));  Chk ("r10", r.d, -1);
  r2 := r;                             Chk ("r11", ORD (r2 = r), 1);
  r2.a[0] := 0;                        Chk ("r12", ORD (r2 = r), 0);
  r2 := R {'y', A10 {n, ..}, SA {-1, i, ..}, 5};
  Chk10 ("r13", r2.a, I3 {1000, 1000, 1000});
  Chk ("r14", r2.s[0], -1);  Chk ("r15", r2.s[2], 2);  Chk ("r16", r2.d, 5);
  Chk ("r17", gr.a[0], 1023);  Chk ("r18", gr.a[i], 0);  Chk ("r19", gr.s[i], -2);
  Chk ("r20", ORD (gr = R {'q', A10 {n + 23, 0, ..}, SA {-i, ..}, 7}), 1);
  ra := NEW (REF A10);
  ra^ := Make (7);                     Chk10 ("n1", ra^, I3 {7, 8, 8});
  ra[i] := n;  INC (ra[0], ra[1]);     Chk10 ("n2", ra^, I3 {15, 8, 1000});
  aa := AA {Make (1), A10 {n, ..}};
  Chk10 ("a1", aa[0], I3 {1, 2, 2});   Chk10 ("a2", aa[1], I3 {1000, 1000, 1000});
  aa[i - 1][i] := 17;  aa[0] := aa[1];
  Chk10 ("a3", aa[0], I3 {1000, 1000, 17});  Chk ("a4", aa[i - 1, i], 17);
  WITH w = v[i], z = aa[1] DO
    Chk ("w1", w, 991);  w := 5;  z[0] := w;
  END;
  Chk ("w2", v[2], 5);  Chk ("w3", aa[1][0], 5);
  pr1 := NEW (REF PR1);  pr3 := NEW (REF PR3);
  Chk ("i1", pr1.a[0].x, -8);  Chk ("i2", pr1.a[1].y, 0);  Chk ("i3", pr1.tail, 0);
  Chk ("i4", pr3.x, -8);  Chk ("i5", pr3.tail, 0);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
