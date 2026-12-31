MODULE Main;

(* A store to a packed field changes no other field.  Two threads can each
   update a field without a lock, if one of the two is not packed: a store to
   a packed field must not store the bytes of the other again. *)

IMPORT Test, Thread;

CONST N = 2000000;

TYPE
  Byte = [0 .. 255];
  R = RECORD
    a: BITS 3 FOR [0 .. 7] := 0;
    b: BITS 11 FOR [-1024 .. 1023] := 0;
    c: BITS 18 FOR [0 .. 16_3FFFF] := 0;
    d: BITS 24 FOR [-16_800000 .. 16_7FFFFF] := 0;
    e: BITS 8 FOR Byte := 0;
    f: BITS 8 FOR Byte := 0;
    g: BITS 16 FOR [0 .. 16_FFFF] := 0;       (* at an odd byte *)
    h: BITS 8 FOR Byte := 0;
    i: BITS 20 FOR ARRAY [0 .. 1] OF BITS 10 FOR [0 .. 1023] :=
         ARRAY [0 .. 1] OF BITS 10 FOR [0 .. 1023] {0, ..};
    j: BITS 12 FOR RECORD
         x: BITS 2 FOR [0 .. 3] := 0;
         y: BITS 10 FOR [0 .. 1023] := 0;
       END;
  END;
  Near = RECORD
    p: BITS 20 FOR [0 .. 16_FFFFF] := 0;      (* bytes 0 to 2 *)
    q: Byte := 0;                             (* byte 3, not packed *)
    r: BITS 24 FOR [0 .. 16_FFFFFF] := 0;     (* bytes 4 to 6 *)
    s: Byte := 0;                             (* byte 7, not packed *)
  END;
  Root = OBJECT near: Near;
    p: BITS 20 FOR [0 .. 16_FFFFF] := 0;
    q: Byte := 0;
  END;
  Packed = Thread.Closure OBJECT OVERRIDES apply := Count END;

PROCEDURE Same (READONLY r: R;  a, b, c, d, e, f, g, h, i0, i1, x, y: INTEGER) =
  BEGIN
    Test.checkI (r.a, a);  Test.checkI (r.b, b);  Test.checkI (r.c, c);
    Test.checkI (r.d, d);  Test.checkI (r.e, e);  Test.checkI (r.f, f);
    Test.checkI (r.g, g);  Test.checkI (r.h, h);
    Test.checkI (r.i[0], i0);  Test.checkI (r.i[1], i1);
    Test.checkI (r.j.x, x);  Test.checkI (r.j.y, y);
  END Same;

PROCEDURE Stores (VAR r: R;  one: INTEGER) =
  BEGIN
    r.b := -1024;    Same (r, 0, -1024, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    r.c := 16_3FFFF; Same (r, 0, -1024, 16_3FFFF, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    r.b := 0;        Same (r, 0, 0, 16_3FFFF, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    r.d := -1;       Same (r, 0, 0, 16_3FFFF, -1, 0, 0, 0, 0, 0, 0, 0, 0);
    r.c := 0;        Same (r, 0, 0, 0, -1, 0, 0, 0, 0, 0, 0, 0, 0);
    r.g := 16_FFFF;  Same (r, 0, 0, 0, -1, 0, 0, 16_FFFF, 0, 0, 0, 0, 0);
    r.d := 0;        Same (r, 0, 0, 0, 0, 0, 0, 16_FFFF, 0, 0, 0, 0, 0);
    r.i[1] := 1023;  Same (r, 0, 0, 0, 0, 0, 0, 16_FFFF, 0, 0, 1023, 0, 0);
    r.g := 0;        Same (r, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1023, 0, 0);
    r.j.y := 1023;   Same (r, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1023, 0, 1023);
    r.i[one] := 1;   Same (r, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1023);
    r.i[one-1] := 5; Same (r, 0, 0, 0, 0, 0, 0, 0, 0, 5, 1, 0, 1023);
    INC (r.b, 7);  DEC (r.b, 9);  INC (r.c, 3);  DEC (r.d, 4);  INC (r.g, 5);
    DEC (r.j.y);  INC (r.i[0], 2);
    Same (r, 0, -2, 3, -4, 0, 0, 5, 0, 7, 1, 0, 1022);
    WITH b = r.b, d = r.d, g = r.g, y = r.j.y DO
      INC (b);  DEC (d);  INC (g);  y := 512;
    END;
    Same (r, 0, -1, 3, -5, 0, 0, 6, 0, 7, 1, 0, 512);
    r.a := 7;  r.e := 255;  r.f := 255;  r.h := 255;  r.j.x := 3;
    Same (r, 7, -1, 3, -5, 255, 255, 6, 255, 7, 1, 3, 512);
  END Stores;

VAR
  v   : R;
  ref := NEW (REF R);
  o   := NEW (Root);

PROCEDURE Count (<*UNUSED*> self: Packed): REFANY =
  BEGIN
    FOR i := 1 TO N DO
      WITH x = i MOD 16_100000 DO o.near.p := x;  o.near.r := x;  o.p := x END;
    END;
    RETURN NIL;
  END Count;

PROCEDURE Race () =
  VAR t := Thread.Fork (NEW (Packed));  bad := 0;
  BEGIN
    FOR i := 1 TO N DO
      WITH x = i MOD 256 DO
        o.near.q := x;  o.near.s := x;  o.q := x;
        IF o.near.q # x OR o.near.s # x OR o.q # x THEN INC (bad) END;
      END;
    END;
    EVAL Thread.Join (t);
    Test.checkI (bad, 0);
    Test.checkI (o.near.p, N MOD 16_100000);
    Test.checkI (o.near.r, N MOD 16_100000);
    Test.checkI (o.p, N MOD 16_100000);
  END Race;

BEGIN
  Stores (v, 1);  Stores (ref^, 1);
  Race ();
  Test.done ();
END Main.
