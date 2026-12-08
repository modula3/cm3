(* A record with a field BITS 24 FOR ..., as a value: passed by value,
   assigned, returned, compared, held in arrays and constants.  Lowered to
   LLVM the field was typed as a whole word, so the struct LLVM laid out
   was not the record, and a load or store of the whole record moved the
   wrong bytes. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  R = RECORD
        a: BITS 8 FOR [0..255];
        b: BITS 24 FOR [0..16_FFFFFF];
        c: INTEGER;
        d: ARRAY [0..2] OF CHAR;
      END;
  S = RECORD
        b: BITS 24 FOR [-16_800000..16_7FFFFF];
        a: BITS 8 FOR [-128..127];
        c: BITS 24 FOR [0..16_FFFFFF];
        e: BITS 8 FOR BOOLEAN;
      END;
  AR = ARRAY [0..2] OF R;

CONST
  CR = R {7, 16_0A0B0C, -5, ARRAY [0..2] OF CHAR {'x', 'y', 'z'}};
  CS = S {-2, -3, 16_FFFFFE, TRUE};

VAR bad := 0;  n := 16_0A0B0C;  gr := CR;  gs := CS;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE ChkR (what: TEXT;  READONLY r: R;  a, b, c: INTEGER;  d: CHAR) =
  BEGIN
    Chk (what & ".a", r.a, a);  Chk (what & ".b", r.b, b);  Chk (what & ".c", r.c, c);
    Chk (what & ".d", ORD (r.d[2]), ORD (d));
  END ChkR;

PROCEDURE ByVal (r: R): INTEGER =
  BEGIN
    r.b := r.b + 1;  r.a := 0;
    RETURN r.a + r.b + r.c;
  END ByVal;

PROCEDURE ByValS (s: S): INTEGER =
  BEGIN
    s.b := -s.b;
    RETURN s.b * 1000 + s.a * 100 + ORD (s.e) + (s.c - 16_FFFFF0);
  END ByValS;

PROCEDURE Make (x: INTEGER): R =
  VAR r: R;
  BEGIN
    r.a := x MOD 256;  r.b := x;  r.c := -x;  r.d[2] := 'm';
    RETURN r;
  END Make;

PROCEDURE Pass (r: R;  k: INTEGER): R =
  BEGIN
    IF k > 0 THEN RETURN Pass (r, k - 1) END;
    r.c := r.c + 1;
    RETURN r;
  END Pass;

VAR r, r2: R;  s, s2: S;  ar: AR;  rr: REF R;
BEGIN
  ChkR ("c", CR, 7, 16_0A0B0C, -5, 'z');
  ChkR ("g", gr, 7, 16_0A0B0C, -5, 'z');
  Chk ("v1", ByVal (gr), 16_0A0B0D - 5);
  ChkR ("v2", gr, 7, 16_0A0B0C, -5, 'z');
  Chk ("v3", ByVal (CR), 16_0A0B0D - 5);
  Chk ("v4", ByVal (R {1, n, 2, ARRAY [0..2] OF CHAR {'a', ..}}), n + 3);
  r := gr;                             ChkR ("r1", r, 7, 16_0A0B0C, -5, 'z');
  r.b := 16_FFFFFF;  r.a := 255;
  r2 := r;                             ChkR ("r2", r2, 255, 16_FFFFFF, -5, 'z');
  Chk ("r3", ORD (r2 = r), 1);         Chk ("r4", ORD (r2 = gr), 0);
  r2.b := 0;                           ChkR ("r5", r, 255, 16_FFFFFF, -5, 'z');
  r := Make (n);                       ChkR ("m1", r, 12, n, -n, 'm');
  ChkR ("m2", Make (513), 1, 513, -513, 'm');
  Chk ("m3", ByVal (Make (513)), 514 - 513);
  r := Pass (gr, 3);                   ChkR ("m4", r, 7, 16_0A0B0C, -4, 'z');
  Chk ("s1", ByValS (gs), 2000 - 300 + 1 + 14);
  Chk ("s2", gs.b, -2);  Chk ("s3", gs.a, -3);  Chk ("s4", gs.c, 16_FFFFFE);
  s := gs;  s.b := -16_800000;  s.c := 1;  s.e := FALSE;
  s2 := s;
  Chk ("s5", s2.b, -16_800000);  Chk ("s6", s2.a, -3);  Chk ("s7", s2.c, 1);
  Chk ("s8", ORD (s2.e), 0);  Chk ("s9", ORD (s2 = s), 1);  Chk ("s10", ORD (s2 = CS), 0);
  Chk ("s11", ByValS (S {n MOD 7, -1, 16_FFFFF0, FALSE}), -(n MOD 7) * 1000 - 100);
  FOR k := 0 TO 2 DO ar[k] := Make (n + k) END;
  ar[1] := ar[2];  ar[2] := gr;
  ChkR ("a0", ar[0], 12, n, -n, 'm');
  ChkR ("a1", ar[1], 14, n + 2, -n - 2, 'm');
  ChkR ("a2", ar[2], 7, 16_0A0B0C, -5, 'z');
  Chk ("a3", ByVal (ar[1]), n + 3 - n - 2);
  rr := NEW (REF R);
  rr^ := ar[1];                        ChkR ("n1", rr^, 14, n + 2, -n - 2, 'm');
  rr.b := 5;  r := rr^;                ChkR ("n2", r, 14, 5, -n - 2, 'm');
  Chk ("n3", ByVal (rr^), 6 - n - 2);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
