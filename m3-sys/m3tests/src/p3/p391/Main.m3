(* A signed packed field read through an address that is not known to be
   aligned for it: a WITH alias of a field BITS 16 FOR [-100 .. 100] at an
   odd byte of its record.  The alias is aligned as the field's base type
   is, to a byte, so the 16 bits may straddle a word, and the load takes
   the two words apart and puts the field together
   (CG.LoadIndirectStraddling).  It left the field zero-extended whatever
   its type: -3 read 65533, and an assignment through the alias of a value
   computed from it failed its range check.  Read as r.a the field is
   loaded another way, and was right. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  N16 = BITS 16 FOR [-100 .. 100];
  N24 = BITS 24 FOR [-100 .. 100];
  N32 = BITS 32 FOR [-100 .. 100];
  U16 = BITS 16 FOR [0 .. 200];
  R   = RECORD                     (* no field crosses a 32-bit word *)
          d: BITS 8 FOR [0 .. 255];
          a: N16;                  (* at byte 1 *)
          g: BITS 8 FOR [0 .. 255];
          u: BITS 8 FOR [0 .. 255];
          c: N24;                  (* at byte 5 *)
          h: U16;                  (* at byte 8 *)
          k: N16;                  (* at byte 10 *)
          e: BITS 8 FOR [0 .. 255];
          f: BITS 24 FOR [0 .. 255];
          b: N32;                  (* at byte 16 *)
        END;

VAR r: R;  m := -3;  bad := 0;  rr := NEW (REF R);
    ar: ARRAY [0 .. 2] OF R;  i := 1;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      INC (bad);
      IO.Put (what & ": got " & Fmt.Int (got) & " want " & Fmt.Int (want) & "\n");
    END;
  END Chk;

PROCEDURE Via (VAR x: R): INTEGER =
  BEGIN
    WITH a = x.a, c = x.c, k = x.k DO
      a := a - 1;  c := c * 2;  k := -k;
      RETURN a * 10000 + c * 100 + k;
    END;
  END Via;

BEGIN
  r.d := 255;  r.a := m;  r.c := m * 10;  r.g := 255;  r.u := 255;
  r.h := 200;  r.e := 255;  r.k := -100;  r.f := 255;  r.b := m - 1;
  Chk ("r.a", r.a, -3);  Chk ("r.c", r.c, -30);  Chk ("r.k", r.k, -100);
  WITH wa = r.a, wc = r.c, wh = r.h, wk = r.k, wb = r.b DO
    Chk ("wa", wa, -3);  Chk ("wc", wc, -30);  Chk ("wh", wh, 200);
    Chk ("wk", wk, -100);  Chk ("wb", wb, -4);
    wa := wa * 2;  wc := wc - 1;  wh := wh - 1;  wk := wk + 2;  wb := -wb;
    Chk ("wa2", wa, -6);  Chk ("wc2", wc, -31);  Chk ("wk2", wk, -98);
    INC (wa, m);  DEC (wc, m);
  END;
  Chk ("r.a2", r.a, -9);  Chk ("r.c2", r.c, -28);  Chk ("r.h2", r.h, 199);
  Chk ("r.k2", r.k, -98);  Chk ("r.b2", r.b, 4);
  Chk ("r.d", r.d, 255);  Chk ("r.g", r.g, 255);  Chk ("r.u", r.u, 255);
  Chk ("r.e", r.e, 255);  Chk ("r.f", r.f, 255);
  Chk ("via", Via (r), -100000 - 5600 + 98);
  Chk ("r.a3", r.a, -10);  Chk ("r.c3", r.c, -56);  Chk ("r.k3", r.k, 98);
  rr^ := r;
  WITH wa = rr.a, wc = rr.c DO
    Chk ("rr.a", wa, -10);  Chk ("rr.c", wc, -56);  wa := -100;  wc := -wc - 156;
  END;
  Chk ("rr.a2", rr.a, -100);  Chk ("rr.c2", rr.c, -100);  Chk ("rr.d", rr.d, 255);
  ar[i] := r;
  WITH wa = ar[i].a, wk = ar[i].k DO
    Chk ("ar.a", wa, -10);  Chk ("ar.k", wk, 98);  wa := wa + wk - 98;
  END;
  Chk ("ar.a2", ar[1].a, -10);  Chk ("ar0", ar[0].a + ar[2].a, 0);
  IF bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (bad) & " bad\n") END;
END Main.
