MODULE Main;
IMPORT XP, IO, Fmt;

VAR fails := 0;

PROCEDURE Check (what: TEXT; got, want: INTEGER) =
  BEGIN
    IF got # want THEN
      IO.Put ("FAIL " & what & ": " & Fmt.Int (got) & " # " & Fmt.Int (want) & "\n");
      INC (fails);
    END;
  END Check;

PROCEDURE CheckR (what: TEXT; got, want: LONGREAL) =
  BEGIN
    IF got # want THEN
      IO.Put ("FAIL " & what & ": " & Fmt.LongReal (got) & " # " & Fmt.LongReal (want) & "\n");
      INC (fails);
    END;
  END CheckR;

PROCEDURE Locals () =
  (* results into locals, used in expressions and passed straight on *)
  VAR b1: XP.B1;  b2: XP.B2;  b3: XP.B3;  s6: XP.S6;  p2: XP.P2;  p4: XP.P4;
      d1: XP.D1;  f2: XP.F2;  id: XP.ID;  a := XP.A4 {1, 2, 3, 4};  s := XP.S {1, 64, 65};
      guard1 := 16_5A5A5A5A;  k := 0;  want := 0;  guard2 := 16_25A5A5A5;
  BEGIN
    b1 := XP.mk1 (7);  Check ("mk1", b1.a, 7);
    b2 := XP.mk2 (8, 9);  Check ("mk2", b2.a * 10 + b2.b, 89);
    b3 := XP.mk3 (4);  Check ("mk3", b3.a * 100 + b3.b * 10 + b3.c, 456);
    s6 := XP.mk6 (30);  Check ("mk6", s6.a * 10000 + s6.b * 100 + s6.c, 303132);
    p2 := XP.mkp2 (-3, 4);  Check ("mkp2", p2.x * 10 + p2.y, -26);
    p4 := XP.mkp4 (-5, 6);  Check ("mkp4", p4.x * 1000 + p4.y, -4994);
    d1 := XP.mkd (2.5D0);  CheckR ("mkd", d1.d, 2.5D0);
    f2 := XP.mkf (1.5, -2.0);  CheckR ("mkf", FLOAT (f2.a, LONGREAL) * 10.0D0 + FLOAT (f2.b, LONGREAL), 13.0D0);
    id := XP.mkid (11, 0.25D0);  CheckR ("mkid", FLOAT (id.i * 100 + id.j, LONGREAL) + id.d, 1112.25D0);
    (* a result used directly, in an expression *)
    Check ("mkp4().y", XP.mkp4 (1, 2).y + XP.mk2 (3, 4).b * 10 + XP.mk1 (5).a * 100, 542);
    CheckR ("mkd().d", XP.mkd (0.5D0).d + FLOAT (XP.mkf (1.0, 2.0).b, LONGREAL), 2.5D0);
    (* nested: a C result passed straight to C *)
    Check ("sump4(mkp4())", XP.sump4 (XP.mkp4 (12, 34)), 12034);
    CheckR ("sumd(mkd(), mkf())", XP.sumd (XP.mkd (0.5D0), XP.mkf (2.0, 3.0)), 320.5D0);
    Check ("small", XP.small (XP.mk1 (1), XP.mk2 (2, 3), XP.mk3 (4), XP.mk6 (5), 6),
           1 + 2 * 10 + 3 * 100 + 4 * 1000 + 6 * 10000 + 7 * 100000 + 6 * 1000000);
    CheckR ("sumid", XP.sumid (1, XP.mkid (2, 0.5D0), 4), 1.0D0 + 20.0D0 + 300.0D0 + 0.5D0 + 4000.0D0);
    Check ("suma", XP.suma (5, a, s), 5 + 1 + 40 + 2 * 100 + 3 * 1000);
    (* __stdcall *)
    Check ("mkp4s", XP.mkp4s (7, 8).x * 10 + XP.mkp4s (7, 8).y, 78);
    Check ("mk1s", XP.mk1s (200).a, 200);
    Check ("sumas", XP.sumas (a, 5), 4326);
    Check ("sump4s", XP.sump4s (1, XP.mkp4s (2, 3)), 2004);
    (* in a loop: the stack stays balanced *)
    FOR i := 1 TO 1000 DO
      k := k + XP.mkp4 (i, 1).x - XP.mk1 (i MOD 256).a + XP.mkp4s (0, 1).y;
      k := k + XP.sumas (a, 0) - XP.mk3 (0).c;
    END;
    want := 0;
    FOR i := 1 TO 1000 DO want := want + i - i MOD 256 + 1 + 4321 - 2 END;
    Check ("loop", k, want);
    Check ("guard1", guard1, 16_5A5A5A5A);
    Check ("guard2", guard2, 16_25A5A5A5);
  END Locals;

BEGIN
  Locals ();
  IF fails = 0 THEN IO.Put ("probe ok\n") ELSE IO.Put (Fmt.Int (fails) & " failures\n") END;
END Main.
