UNSAFE MODULE Main;

(* Packed fields and elements that do not start at a byte and hold something
   other than a number: a record, an array of characters, a set and an
   enumeration seen through LOOPHOLE.  The compiler failed on most of
   these: it could not load them, compare them or raise them. *)

IMPORT Test;

TYPE
  N4 = BITS 4 FOR [0..15];
  In = RECORD a, b: N4 END;
  C3 = ARRAY [0..2] OF CHAR;
  S4 = SET OF [0..3];
  S20 = SET OF [0..19];
  Hue = {H0, H1, H2, H3, H4, H5, H6, H7, H8, H9, H10, H11, H12, H13, H14, H15};
  E4 = BITS 4 FOR Hue;
  Rec = RECORD x: N4;  in: BITS 8 FOR In;  y: N4;  i: INTEGER END;
  Arr = RECORD x: N4;  a: BITS 24 FOR C3;  y: N4 END;
  Set = RECORD x: BITS 3 FOR [0..7];  s: BITS 20 FOR S20;  y: BITS 9 FOR [0..511] END;
  Small = RECORD x: BITS 3 FOR [0..7];  s: BITS 4 FOR S4;  y: BITS 9 FOR [0..511] END;

EXCEPTION E (In);

VAR k := 11;  one := 1;

PROCEDURE Records () =
  VAR r, s: Rec;  v: In;
  BEGIN
    r.x := 1;  r.in := In {2, 3};  r.y := 4;  r.i := k;
    s := r;  s.x := 9;
    Test.check (r.in = s.in);
    Test.check (r # s);
    s.in.b := 7;
    Test.check (r.in # s.in);
    v := s.in;
    Test.checkI (v.a * 16 + v.b, 16_27);
    Test.check (v = s.in);
    TRY RAISE E (r.in) EXCEPT E (w) => v := w END;
    Test.checkI (v.a * 16 + v.b, 16_23);
    TRY RAISE E (s.in) EXCEPT E (w) => v := w END;
    Test.checkI (v.a * 16 + v.b, 16_27);
  END Records;

PROCEDURE Arrays () =
  VAR r, s: Arr;  c := NEW (REF ARRAY OF CHAR, 3);
  BEGIN
    r.x := 5;  r.a := C3 {'a', 'b', 'c'};  r.y := 9;
    s.x := 6;  s.a := C3 {'a', 'b', 'c'};  s.y := 1;
    c[0] := 'a';  c[1] := 'b';  c[2] := 'c';
    Test.check (r.a = s.a);
    Test.check (c^ = r.a);
    Test.check (r.a = c^);
    s.a[2] := 'd';
    Test.check (r.a # s.a);
    Test.check (c^ # s.a);
    Test.checkI (s.x * 16 + s.y, 16_61);
  END Arrays;

PROCEDURE Sets () =
  VAR r, s: Set;  t, u: Small;
  BEGIN
    r.x := 1;  r.s := S20 {1, k, 19};  r.y := 300;
    s := r;
    Test.check (r = s AND r.s = s.s);
    s.x := 6;  s.y := 1;
    Test.check (r # s AND r.s = s.s);
    s.s := s.s - S20 {19};
    Test.check (r.s # s.s AND s.s <= r.s AND s.s < r.s);
    t.x := 1;  t.s := S4 {one, 3};  t.y := 300;
    u.x := 6;  u.s := S4 {one, 3};  u.y := 1;
    Test.check (t.s = u.s AND t # u);
    u.s := u.s + S4 {2};
    Test.check (t.s # u.s AND t.s <= u.s);
  END Sets;

PROCEDURE Loopholes () =
  VAR r: Rec;  a: ARRAY [0..7] OF N4;  i := 3;
  BEGIN
    r.x := 0;  r.y := 0;
    LOOPHOLE (r.x, E4) := Hue.H9;
    Test.checkI (r.x, 9);
    WITH w = LOOPHOLE (r.y, E4) DO w := Hue.H7 END;
    Test.checkI (r.y, 7);
    Test.checkI (ORD (LOOPHOLE (r.y, E4)), 7);
    FOR j := 0 TO 7 DO a[j] := j END;
    LOOPHOLE (a[i], E4) := Hue.H12;
    WITH w = LOOPHOLE (a[i + 1], E4) DO w := Hue.H6 END;
    Test.checkI (a[2], 2);  Test.checkI (a[3], 12);
    Test.checkI (a[4], 6);  Test.checkI (a[5], 5);
  END Loopholes;

BEGIN
  Records ();
  Arrays ();
  Sets ();
  Loopholes ();
  Test.done ();
END Main.
