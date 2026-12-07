(* A record of whole bytes whose fields are not where their own alignment
   would put them: BITS 16 FOR ... at an odd byte.  MSIR gave the record a
   struct type and each lowering laid the struct out for itself, a 16-bit
   member at an even byte, so the struct was not the record.  Fields read
   in place were right.  A constant of the record tripped an assertion in
   M3C, and lowered to LLVM a constant or a copy of the whole record (by
   value, an assignment) had its fields in the wrong bytes.  Such a record
   is now bytes to MSIR, as one with a field under a byte is. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Q = RECORD
        a: BITS 8 FOR [0 .. 255];
        b: BITS 16 FOR [0 .. 65535];
        c: BITS 8 FOR [-128 .. 127];
        d: BITS 16 FOR [-32768 .. 32767];
        e: BITS 8 FOR [0 .. 255];
        f: BITS 8 FOR BOOLEAN;
      END;
  N = RECORD x: BITS 8 FOR [0 .. 255];  q: Q;  t: TEXT;  y: BITS 8 FOR [0 .. 255] END;
  AQ = ARRAY [0 .. 2] OF Q;

CONST
  CQ = Q {4, 50000, -5, -30000, 6, TRUE};
  CN = N {1, Q {2, 3, -4, -5, 6, FALSE}, "t", 7};
  CA = AQ {CQ, Q {1, 2, 3, 4, 5, FALSE}, CQ};

VAR bad := 0;  n := 50000;  gq := CQ;  gn := CN;  ga := CA;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE ChkQ (what: TEXT;  READONLY q: Q;  a, b, c, d, e: INTEGER;  f: BOOLEAN) =
  BEGIN
    Chk (what & ".a", q.a, a);  Chk (what & ".b", q.b, b);  Chk (what & ".c", q.c, c);
    Chk (what & ".d", q.d, d);  Chk (what & ".e", q.e, e);
    Chk (what & ".f", ORD (q.f), ORD (f));
  END ChkQ;

PROCEDURE VQ (q: Q): INTEGER =
  BEGIN
    q.e := 0;
    RETURN q.a + q.b + q.c + q.d + ORD (q.f);
  END VQ;

PROCEDURE MQ (x: INTEGER): Q =
  VAR q: Q;
  BEGIN
    q.a := x MOD 256;  q.b := x;  q.c := -(x MOD 100);  q.d := -x DIV 2;
    q.e := 255;  q.f := x > 10;
    RETURN q;
  END MQ;

PROCEDURE VN (v: N): INTEGER =
  BEGIN
    RETURN v.x + VQ (v.q) + v.y;
  END VN;

VAR q, q2: Q;  v: N;  a: AQ;  r := NEW (REF Q);
BEGIN
  ChkQ ("CQ", CQ, 4, 50000, -5, -30000, 6, TRUE);
  ChkQ ("gq", gq, 4, 50000, -5, -30000, 6, TRUE);
  Chk ("vq1", VQ (gq), 4 + 50000 - 5 - 30000 + 1);
  Chk ("vq2", VQ (CQ), 20000);
  Chk ("vq3", VQ (Q {1, n, -1, -n DIV 2, 9, FALSE}), n - n DIV 2);
  q := gq;  q.b := 65535;  q.d := -32768;  q.c := -128;
  q2 := q;                             ChkQ ("q2", q2, 4, 65535, -128, -32768, 6, TRUE);
  Chk ("eq1", ORD (q2 = q), 1);        Chk ("eq2", ORD (q2 = gq), 0);
  q2.d := 0;                           ChkQ ("q", q, 4, 65535, -128, -32768, 6, TRUE);
  q := MQ (n);                         ChkQ ("mq", q, 80, 50000, 0, -25000, 255, TRUE);
  ChkQ ("mq2", MQ (7), 7, 7, -7, -4, 255, FALSE);
  Chk ("vq4", VQ (MQ (300)), 44 + 300 - 150 + 1);
  ChkQ ("CN.q", CN.q, 2, 3, -4, -5, 6, FALSE);
  ChkQ ("gn.q", gn.q, 2, 3, -4, -5, 6, FALSE);
  Chk ("gn.x", gn.x, 1);  Chk ("gn.y", gn.y, 7);  Chk ("gn.t", ORD (gn.t # NIL), 1);
  Chk ("vn1", VN (gn), 1 + 2 + 3 - 4 - 5 + 7);  Chk ("vn2", VN (CN), 4);
  v := gn;  v.q := q;  v.y := 200;
  ChkQ ("v.q", v.q, 80, 50000, 0, -25000, 255, TRUE);
  Chk ("v.x", v.x, 1);  Chk ("v.y", v.y, 200);  Chk ("vn3", VN (v), 1 + 80 + 25000 + 1 + 200);
  Chk ("eqn", ORD (v = gn), 0);  v := gn;  Chk ("eqn2", ORD (v = CN), 1);
  ChkQ ("ga0", ga[0], 4, 50000, -5, -30000, 6, TRUE);
  ChkQ ("ga1", ga[1], 1, 2, 3, 4, 5, FALSE);
  ChkQ ("ga2", ga[2], 4, 50000, -5, -30000, 6, TRUE);
  a := ga;  a[1] := a[0];  a[0] := MQ (7);  a[2].d := 1;
  ChkQ ("a0", a[0], 7, 7, -7, -4, 255, FALSE);
  ChkQ ("a1", a[1], 4, 50000, -5, -30000, 6, TRUE);
  ChkQ ("a2", a[2], 4, 50000, -5, 1, 6, TRUE);
  Chk ("va", VQ (a[1]) + VQ (a[2]), 20000 + 50001);
  r^ := a[2];  INC (r.b, 5);  DEC (r.d, 3);
  ChkQ ("r", r^, 4, 50005, -5, -2, 6, TRUE);  Chk ("vr", VQ (r^), 50003);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
