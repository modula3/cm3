(* Records holding floats in arrays, passed by value to and returned from C
   functions through EXTERNAL procedures.  (Modula-3 cannot define an
   EXTERNAL procedure, so C cannot call one with records by value.)  The
   C conventions place such records by
   their members' types: floats in floating-point registers (all four of
   F4 and PA, as a homogeneous aggregate on AArch64; by eightbyte on
   x86-64, where V2 is one integer eightbyte and one floating-point one). *)

MODULE Main;

IMPORT IO, Fmt, XF;

PROCEDURE R (x: LONGREAL): TEXT =
  BEGIN
    RETURN Fmt.LongReal (x, Fmt.Style.Fix, 3);
  END R;

VAR
  v2 := XF.V2 {n := 7, v := ARRAY OF REAL {1.5, 2.25}};
  f4 := XF.F4 {v := ARRAY OF REAL {1.0, 2.0, 4.0, 8.5}};
  pa := XF.PA {p := ARRAY OF XF.AB {XF.AB {1.0, 2.0}, XF.AB {3.0, 4.0}}};
  d2 := XF.D2 {d := ARRAY OF LONGREAL {1.25D0, -2.5D0}};
  m: XF.V2;  q: XF.PA;  e: XF.D2;  r: XF.F4;
BEGIN
  IO.Put ("sumv2 " & R (XF.sumv2 (v2)) & "\n");
  m := XF.mkv2 (3, 0.75);
  IO.Put ("mkv2 " & Fmt.Int (m.n) & " " & R (FLOAT (m.v[0], LONGREAL)) & " "
          & R (FLOAT (m.v[1], LONGREAL)) & "\n");
  IO.Put ("sumf4 " & R (FLOAT (XF.sumf4 (f4), LONGREAL)) & "\n");
  q := XF.scalepa (pa, 2.0);
  IO.Put ("scalepa " & R (FLOAT (q.p[0].a, LONGREAL)) & " " & R (FLOAT (q.p[0].b, LONGREAL))
          & " " & R (FLOAT (q.p[1].a, LONGREAL)) & " " & R (FLOAT (q.p[1].b, LONGREAL)) & "\n");
  e := XF.swapd2 (d2);
  IO.Put ("swapd2 " & R (e.d[0]) & " " & R (e.d[1]) & "\n");
  r := XF.roundtrip (XF.V2 {n := 5, v := ARRAY OF REAL {0.5, 0.25}}, f4,
                    XF.PA {p := ARRAY OF XF.AB {XF.AB {10.0, 20.0}, XF.AB {30.0, 40.0}}});
  IO.Put ("roundtrip " & R (FLOAT (r.v[0], LONGREAL)) & " " & R (FLOAT (r.v[1], LONGREAL))
          & " " & R (FLOAT (r.v[2], LONGREAL)) & " " & R (FLOAT (r.v[3], LONGREAL)) & "\n");
END Main.
