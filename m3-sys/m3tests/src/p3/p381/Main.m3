(* Signed values held in three bytes: BITS 24 FOR a range with negative
   members, as a variable, a referent, a parameter, a field of a record or
   an object, and in constants.  The MSIR walk widened what it loaded by
   zero, so -2 read back 16777214; the three-byte storage type said nothing
   of sign.  A constant record with such a field was laid out, lowered to
   C, with the field as a whole word. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  S24 = BITS 24 FOR [-16_800000..16_7FFFFF];
  S   = RECORD b: S24;  a: BITS 8 FOR [-128..127];  c: S24;  e: BITS 8 FOR BOOLEAN END;
  O   = OBJECT k: BITS 8 FOR [0..255];  b: S24;  n: INTEGER END;
  U   = RECORD a: BITS 8 FOR [0..255];  b: BITS 24 FOR [0..16_FFFFFF];  c: INTEGER END;

CONST
  CS = S {-2, -3, -16_800000, TRUE};
  CU = U {7, 16_FFFFFE, -5};

VAR x: S24;  m := -2;  bad := 0;
    rx := NEW (REF S24);  s: S;  o := NEW (O);  rs := NEW (REF S);
    as: ARRAY [0..2] OF S;  gs := CS;  gu := CU;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE P (v: S24;  READONLY z: S24): S24 =
  BEGIN
    Chk ("pv", v, -2);  Chk ("pz", z, -2);
    x := v - 1;
    RETURN v * 2;
  END P;

PROCEDURE V (s: S): INTEGER =
  BEGIN
    s.b := s.b - 1;
    RETURN s.b * 1000 + s.a;
  END V;

BEGIN
  x := m;                              Chk ("x", x, -2);
  rx^ := m;                            Chk ("rx", rx^, -2);
  Chk ("p", P (x, rx^), -4);           Chk ("x2", x, -3);
  INC (x, m);                          Chk ("x3", x, -5);
  x := -16_800000;                     Chk ("x4", x, -16_800000);
  s.b := m;  s.a := m;  s.c := m * 50;  s.e := TRUE;
  Chk ("s.b", s.b, -2);  Chk ("s.a", s.a, -2);  Chk ("s.c", s.c, -100);
  WITH w = s.b, c = s.c DO
    Chk ("w", w, -2);  w := w * 3;  Chk ("c", c, -100);  DEC (c, m);
  END;
  Chk ("s.b2", s.b, -6);  Chk ("s.c2", s.c, -98);
  INC (s.b, m);                        Chk ("s.b3", s.b, -8);
  Chk ("v", V (s), -9002);             Chk ("s.b4", s.b, -8);
  o.b := m;  o.k := 255;  o.n := -1;   Chk ("o.b", o.b, -2);
  rs.b := m;  rs.c := m;               Chk ("rs.b", rs.b, -2);  Chk ("rs.c", rs^.c, -2);
  as[1].b := m;  as[2].c := m;
  Chk ("as.b", as[-m - 1].b, -2);      Chk ("as.c", as[-m].c, -2);
  Chk ("cmp", ORD (s.b < 0), 1);  Chk ("min", MIN (s.b, 0), -8);  Chk ("abs", ABS (rs.b), 2);
  Chk ("CS.b", CS.b, -2);  Chk ("CS.a", CS.a, -3);  Chk ("CS.c", CS.c, -16_800000);
  Chk ("gs.b", gs.b, -2);  Chk ("gs.a", gs.a, -3);  Chk ("gs.c", gs.c, -16_800000);
  Chk ("gs.e", ORD (gs.e), 1);         Chk ("gs", ORD (gs = CS), 1);
  Chk ("gs.v", V (gs), -3003);         Chk ("CS.v", V (CS), -3003);
  s := S {m, m - 1, -16_800000, TRUE}; Chk ("eq", ORD (s = gs), 1);
  Chk ("gu.a", gu.a, 7);  Chk ("gu.b", gu.b, 16_FFFFFE);  Chk ("gu.c", gu.c, -5);
  Chk ("gu", ORD (gu = CU), 1);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
