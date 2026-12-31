MODULE Main;

(* Packed fields of more than 32 bits, which only 64-bit targets have. *)

IMPORT Test;

CONST Big = 16_FFFFFFFFFF;

TYPE
  R = RECORD
    a: BITS 4 FOR [0 .. 15] := 0;
    b: BITS 40 FOR [0 .. Big] := 0;
    c: BITS 20 FOR [-16_80000 .. 16_7FFFF] := 0;
    d: BITS 48 FOR [-16_800000000000 .. 16_7FFFFFFFFFFF] := 0;
    e: BITS 16 FOR [0 .. 16_FFFF] := 0;
    f: BITS 8 FOR [0 .. 255] := 0;
    g: BITS 32 FOR [0 .. 16_FFFFFFFF] := 0;   (* at an odd byte *)
    h: BITS 24 FOR [0 .. 16_FFFFFF] := 0;
  END;

PROCEDURE Same (READONLY r: R;  a, b, c, d, e, f, g, h: INTEGER) =
  BEGIN
    Test.checkI (r.a, a);  Test.checkI (r.b, b);  Test.checkI (r.c, c);
    Test.checkI (r.d, d);  Test.checkI (r.e, e);  Test.checkI (r.f, f);
    Test.checkI (r.g, g);  Test.checkI (r.h, h);
  END Same;

PROCEDURE Stores (VAR r: R) =
  BEGIN
    r.b := Big;           Same (r, 0, Big, 0, 0, 0, 0, 0, 0);
    r.c := -1;            Same (r, 0, Big, -1, 0, 0, 0, 0, 0);
    r.b := 0;             Same (r, 0, 0, -1, 0, 0, 0, 0, 0);
    r.d := -1;            Same (r, 0, 0, -1, -1, 0, 0, 0, 0);
    r.g := 16_FFFFFFFF;   Same (r, 0, 0, -1, -1, 0, 0, 16_FFFFFFFF, 0);
    INC (r.d, 3);  INC (r.c);  DEC (r.g);  INC (r.b, 16_100000001);
    Same (r, 0, 16_100000001, 0, 2, 0, 0, 16_FFFFFFFE, 0);
    WITH b = r.b, d = r.d, g = r.g DO  INC (b);  DEC (d, 4);  INC (g) END;
    Same (r, 0, 16_100000002, 0, -2, 0, 0, 16_FFFFFFFF, 0);
    r.a := 15;  r.e := 16_FFFF;  r.f := 255;  r.h := 16_FFFFFF;
    Same (r, 15, 16_100000002, 0, -2, 16_FFFF, 255, 16_FFFFFFFF, 16_FFFFFF);
  END Stores;

VAR  v: R;  ref := NEW (REF R);
BEGIN
  Stores (v);  Stores (ref^);
  Test.done ();
END Main.
