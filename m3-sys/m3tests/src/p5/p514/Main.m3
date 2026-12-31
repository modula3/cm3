MODULE Main;

(* Small records with packed fields, passed to C and returned by value.  C
   passes them in registers, floating-point or general as the bytes hold
   REALs and LONGREALs or anything else.  The MSIR back ends passed the
   address of a record with a field that is not whole bytes. *)

IMPORT Test, XC;

VAR
  d := XC.D {x := 1.0D0, b := 2};
  e := XC.E {b := 3, x := 4.0D0};
  g := XC.G {r := 5.0, b := 6, x := 7.0D0};
  h := XC.H {a := 5, b := 21, c := 123, d := 45, e := 6};
  n := XC.N {n := 3, h := g};
  a := XC.A {a := ARRAY [0 .. 1] OF XC.I {
               XC.I {k := 1, l := 2, r := 3.0}, XC.I {k := 4, l := 5, r := 6.0}}};

PROCEDURE CheckL (x: LONGREAL;  i: INTEGER) =
  BEGIN  Test.checkI (ROUND (x), i)  END CheckL;

BEGIN
  CheckL (XC.d (d, 8, 9.0D0), 98021);
  CheckL (XC.e (8, e, 9.0D0), 98034);
  CheckL (XC.g (g, 8, 9.0D0), 98567);
  Test.checkI (XC.h (h, 7), 76045123);
  CheckL (XC.n (n, 8), 85673);
  CheckL (XC.a (a, 7), 7654321);
  (* more than there are registers for *)
  CheckL (XC.many (d, d, d, d, d), 2811111);

  d := XC.mkd (11.0D0, 12);
  CheckL (d.x, 11);  Test.checkI (d.b, 12);
  e := XC.mke (13.0D0, 14);
  CheckL (e.x, 13);  Test.checkI (e.b, 14);
  g := XC.mkg (15.0D0, 7);
  CheckL (g.x, 15);  Test.checkI (g.b, 7);  Test.checkI (ROUND (g.r), 16);
  h := XC.mkh (h, 2);
  Test.checkI (h.a, 5);  Test.checkI (h.b, 21);  Test.checkI (h.c, 45);
  Test.checkI (h.d, 123);  Test.checkI (h.e, 2);
  a := XC.mka (a);
  Test.checkI (a.a[0].k, 4);  Test.checkI (a.a[0].l, 5);  Test.checkI (ROUND (a.a[0].r), 6);
  Test.checkI (a.a[1].k, 1);  Test.checkI (a.a[1].l, 2);  Test.checkI (ROUND (a.a[1].r), 3);
  Test.done ();
END Main.
