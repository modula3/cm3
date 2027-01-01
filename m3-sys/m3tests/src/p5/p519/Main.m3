MODULE Main;

(* NEW of a REF RECORD with initial values for its fields.  The compiler
   prepared each value for the type of the field before it, and the first
   for no type at all, so it refused array constructors as values. *)

IMPORT Test;

TYPE
  C3 = ARRAY [0..2] OF CHAR;
  I4 = ARRAY [0..3] OF INTEGER;
  P = RECORD a, b: INTEGER END;
  Q = RECORD n: INTEGER; c: C3 END;
  R = RECORD n: INTEGER; c: C3; i: I4; p: P; q: Q; r: LONGREAL END;
  S = RECORD n: INTEGER; c := C3 {'x', 'y', 'z'} END;
  M = ARRAY [0..1] OF C3;
  U = RECORD m: M; c: C3 END;

VAR one := 1;  two := '2';

PROCEDURE CheckC (READONLY c: C3;  x, y, z: CHAR) =
  BEGIN
    Test.check (c[0] = x AND c[1] = y AND c[2] = z);
  END CheckC;

PROCEDURE Constants () =
  VAR
    a := NEW (REF R, c := C3 {'1', '2', '3'});
    b := NEW (REF R, n := 1, c := C3 {'4', '5', '6'});
    c := NEW (REF R, c := C3 {'7', '8', '9'}, i := I4 {1, 2, 3, 4}, n := 5);
    d := NEW (UNTRACED REF R, r := 1.5d0, i := I4 {5, 6, ..}, p := P {7, 8},
              q := Q {9, C3 {'a', 'b', 'c'}}, c := C3 {'d', ..});
    e := NEW (REF S, c := C3 {'1', '2', '3'});
    f := NEW (REF S);
    g := NEW (REF U, m := M {C3 {'1', '2', '3'}, C3 {'4', '5', '6'}},
              c := C3 {'7', '8', '9'});
  BEGIN
    CheckC (a.c, '1', '2', '3');
    Test.checkI (b.n, 1);  CheckC (b.c, '4', '5', '6');
    Test.checkI (c.n, 5);  CheckC (c.c, '7', '8', '9');
    Test.checkI (c.i[0], 1);  Test.checkI (c.i[3], 4);
    Test.check (d.r = 1.5d0);
    Test.checkI (d.i[0], 5);  Test.checkI (d.i[1], 6);  Test.checkI (d.i[3], 6);
    Test.checkI (d.p.a, 7);  Test.checkI (d.p.b, 8);
    Test.checkI (d.q.n, 9);  CheckC (d.q.c, 'a', 'b', 'c');
    CheckC (d.c, 'd', 'd', 'd');
    CheckC (e.c, '1', '2', '3');
    CheckC (f.c, 'x', 'y', 'z');
    CheckC (g.m[0], '1', '2', '3');  CheckC (g.m[1], '4', '5', '6');
    CheckC (g.c, '7', '8', '9');
  END Constants;

PROCEDURE Variables () =
  VAR
    a := NEW (REF R, c := C3 {'1', two, '3'});
    b := NEW (REF R, n := one, c := C3 {'4', two, '6'}, i := I4 {one, ..},
              p := P {one, one + 1}, q := Q {one, C3 {two, ..}});
    c := NEW (REF R, i := b.i, c := a.c, q := b.q);
  BEGIN
    CheckC (a.c, '1', '2', '3');
    Test.checkI (b.n, 1);  CheckC (b.c, '4', '2', '6');
    Test.checkI (b.i[0], 1);  Test.checkI (b.i[3], 1);
    Test.checkI (b.p.a, 1);  Test.checkI (b.p.b, 2);
    Test.checkI (b.q.n, 1);  CheckC (b.q.c, '2', '2', '2');
    Test.checkI (c.i[3], 1);  CheckC (c.c, '1', '2', '3');
    CheckC (c.q.c, '2', '2', '2');
  END Variables;

BEGIN
  Constants ();
  Variables ();
  Test.done ();
END Main.
