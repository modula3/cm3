MODULE Main;

(* A record with packed fields has the same layout in the C that M3C writes as
   in Modula-3, so that C gets it right by value, and what is after it too.
   M3C gave each field its C type, which C moved to where that type is
   aligned, or a bit field, which C put where it liked. *)

IMPORT Test, XC;

VAR
  p := XC.P {a := 1, x := 1000, b := 2, c := 3, y := 2000, d := 4};
  q := XC.Q {a := 16_ABC, b := 16_123, c := 16_45, d := 16_DEF, e := 16_678, f := 16_90};
  f := XC.F {x := 1.0D0, b := 31, y := 2.0D0};
  g := XC.F {x := 3.0D0, b := 30, y := 4.0D0};
  s := XC.S {a := 16_FFF, b := 0, c := 255, d := 16_FFF, e := 0, f := 255,
             k := 1, l := 2, m := 3, r := 5000.0};
  a := ARRAY [0 .. 1] OF XC.S {s, ..};
BEGIN
  Test.checkI (XC.p (5, p, 6), 5603010);
  Test.checkI (ROUND (XC.f (5, f, g, 6)), 5649);
  Test.checkI (XC.s (5, s, 6), 5605321);
  a[1].k := 9;
  Test.checkI (XC.s (5, a[1], 6), 5605329);
  p := XC.swap (p, 77);
  Test.checkI (p.a, 1);  Test.checkI (p.x, 2000);  Test.checkI (p.b, 2);
  Test.checkI (p.c, 3);  Test.checkI (p.y, 1000);  Test.checkI (p.d, 77);
  Test.checkB (XC.same (q, 7) = q, TRUE);
  Test.done ();
END Main.
