(* A variable whose type is a packed scalar type is represented as the type
   less its BITS FOR (#1498, #1501): BITS 20 FOR [0 .. 16_FFFFF] is
   thirty-two bits, all of which a load reads.  Its initialization stored
   the packed type instead, twenty bits of the thirty-two:

   - On a big-endian target those are the high-order bits, so VAR t := r.f,
     with f a field of that type holding 54, read 221184 (54 * 2^12).
   - On any target a signed value was not extended into the rest: with
     BITS 20 FOR [-16_80000 .. 16_7FFFF], -524287 read 524289.
   - A packed type wider than its representation, BITS 16 FOR [0 .. 255],
     stored two bytes in the variable's one.

   The same went for a variable's initial value from a constant (VAR c: T
   := 54), its default (5 for [5 .. 16_FFFFF]) and a global's static value,
   for the result of a function of the type returned from inside
   TRY-FINALLY, and for the default of a REF to the type's referent.

   Each is checked here for a 20-bit type, and a variable initialized from
   a field and from a constant for every size, 1 to 31 bits and, where
   INTEGER has 64, 33 to 63 (Wide), unsigned and signed.  The other shapes
   such a value takes, an array element, a WITH alias, a parameter, an
   exception's argument, a record or array of them, are checked too. *)
MODULE Main;
IMPORT IO, Fmt, Check, Wide;
FROM Check IMPORT Chk, Size;

TYPE
  Flag = BITS 1 FOR BOOLEAN;
  T20 = BITS 20 FOR [0 .. 16_FFFFF];
  M20 = BITS 20 FOR [5 .. 16_FFFFF];        (* its default is 5, not 0 *)
  W16 = BITS 16 FOR [0 .. 255];              (* wider than a byte *)
  E16 = BITS 16 FOR [0 .. 999];
  R = RECORD a: Flag;  b: T20;  c: BITS 11 FOR [0 .. 1] END;
  RW = RECORD a: BITS 8 FOR [0 .. 255];  w: W16;  z: BITS 8 FOR [0 .. 255] END;
  T10 = BITS 10 FOR [0 .. 999];
  A = ARRAY [0 .. 2] OF T10;

EXCEPTION E (T20);

VAR
  r := R {a := TRUE, b := 54, c := 1};
  rw := RW {a := 1, w := 77, z := 2};
  arr := A {11, 22, 33};
  g1: T20 := 54;
  g2: M20;
  g3 := r.b;
  g4: Flag := TRUE;
  g5: W16 := 77;
  g6 := rw.w;

PROCEDURE Ret (READONLY x: R): T20 =
  BEGIN
    TRY RETURN x.b FINALLY Chk ("FINALLY", x.b, 54) END;
  END Ret;

PROCEDURE Ret2 (READONLY x: R): T20 =
  BEGIN
    RETURN x.b;
  END Ret2;

PROCEDURE ByValue (v: T20;  READONLY w: T20) =
  VAR t := v;
  BEGIN
    Chk ("value formal", v, 54);  Chk ("READONLY formal", w, 54);
    Chk ("t := value formal", t, 54);
  END ByValue;

PROCEDURE Globals () =
  BEGIN
    Chk ("global := 54", g1, 54);  Chk ("global default", g2, 5);
    Chk ("global := field", g3, 54);  Chk ("global Flag := TRUE", ORD (g4), 1);
    Chk ("global W16 := 77", g5, 77);  Chk ("global := W16 field", g6, 77);
  END Globals;

PROCEDURE Locals (READONLY x: R;  i: INTEGER) =
  VAR before := 16_5A5A;  t := x.b;  c: T20 := 54;  d: M20;  z: T20 := 0;
      e := arr[i];  f := x.a;  w := rw.w;  after := 16_3C3C;
  BEGIN
    Chk ("t := field", t, 54);  Chk ("c := 54", c, 54);  Chk ("default", d, 5);
    Chk ("z := 0", z, 0);  Chk ("t := element", e, 33);
    Chk ("Flag := field", ORD (f), 1);  Chk ("W16 := field", w, 77);
    Chk ("before", before, 16_5A5A);  Chk ("after", after, 16_3C3C);
    t := x.b + 1;  Chk ("t := field + 1", t, 55);
  END Locals;

PROCEDURE Others (READONLY x: R;  i: INTEGER) =
  VAR r2 := x;  a2 := arr;  p := NEW (REF M20);  q := NEW (REF T20);
      o := NEW (REF ARRAY OF E16, 3);
  BEGIN
    WITH w = x.b DO Chk ("WITH field", w, 54) END;
    WITH w = Ret2 (x) DO Chk ("WITH result", w, 54) END;
    Chk ("result from TRY-FINALLY", Ret (x), 54);
    Chk ("result", Ret2 (x), 54);
    ByValue (x.b, x.b);
    TRY RAISE E (x.b) EXCEPT E (v) => Chk ("exception argument", v, 54) END;
    Chk ("record copy", r2.b, 54);  Chk ("array copy", a2[i], 33);
    Chk ("REF default", p^, 5);
    q^ := x.b;  Chk ("REF := field", q^, 54);
    o[1] := 999;  Chk ("open array element", o[1], 999);
    Chk ("open array default", o[0], 0);
  END Others;

TYPE
  U1 = BITS 1 FOR [0 .. 16_1];  S1 = BITS 1 FOR [-16_1 .. 16_0];
  RU1 = RECORD a: Flag;  f: U1 END;  RS1 = RECORD a: Flag;  f: S1 END;
  U2 = BITS 2 FOR [0 .. 16_3];  S2 = BITS 2 FOR [-16_2 .. 16_1];
  RU2 = RECORD a: Flag;  f: U2 END;  RS2 = RECORD a: Flag;  f: S2 END;
  U3 = BITS 3 FOR [0 .. 16_7];  S3 = BITS 3 FOR [-16_4 .. 16_3];
  RU3 = RECORD a: Flag;  f: U3 END;  RS3 = RECORD a: Flag;  f: S3 END;
  U4 = BITS 4 FOR [0 .. 16_F];  S4 = BITS 4 FOR [-16_8 .. 16_7];
  RU4 = RECORD a: Flag;  f: U4 END;  RS4 = RECORD a: Flag;  f: S4 END;
  U5 = BITS 5 FOR [0 .. 16_1F];  S5 = BITS 5 FOR [-16_10 .. 16_F];
  RU5 = RECORD a: Flag;  f: U5 END;  RS5 = RECORD a: Flag;  f: S5 END;
  U6 = BITS 6 FOR [0 .. 16_3F];  S6 = BITS 6 FOR [-16_20 .. 16_1F];
  RU6 = RECORD a: Flag;  f: U6 END;  RS6 = RECORD a: Flag;  f: S6 END;
  U7 = BITS 7 FOR [0 .. 16_7F];  S7 = BITS 7 FOR [-16_40 .. 16_3F];
  RU7 = RECORD a: Flag;  f: U7 END;  RS7 = RECORD a: Flag;  f: S7 END;
  U8 = BITS 8 FOR [0 .. 16_FF];  S8 = BITS 8 FOR [-16_80 .. 16_7F];
  RU8 = RECORD a: Flag;  f: U8 END;  RS8 = RECORD a: Flag;  f: S8 END;
  U9 = BITS 9 FOR [0 .. 16_1FF];  S9 = BITS 9 FOR [-16_100 .. 16_FF];
  RU9 = RECORD a: Flag;  f: U9 END;  RS9 = RECORD a: Flag;  f: S9 END;
  U10 = BITS 10 FOR [0 .. 16_3FF];  S10 = BITS 10 FOR [-16_200 .. 16_1FF];
  RU10 = RECORD a: Flag;  f: U10 END;  RS10 = RECORD a: Flag;  f: S10 END;
  U11 = BITS 11 FOR [0 .. 16_7FF];  S11 = BITS 11 FOR [-16_400 .. 16_3FF];
  RU11 = RECORD a: Flag;  f: U11 END;  RS11 = RECORD a: Flag;  f: S11 END;
  U12 = BITS 12 FOR [0 .. 16_FFF];  S12 = BITS 12 FOR [-16_800 .. 16_7FF];
  RU12 = RECORD a: Flag;  f: U12 END;  RS12 = RECORD a: Flag;  f: S12 END;
  U13 = BITS 13 FOR [0 .. 16_1FFF];  S13 = BITS 13 FOR [-16_1000 .. 16_FFF];
  RU13 = RECORD a: Flag;  f: U13 END;  RS13 = RECORD a: Flag;  f: S13 END;
  U14 = BITS 14 FOR [0 .. 16_3FFF];  S14 = BITS 14 FOR [-16_2000 .. 16_1FFF];
  RU14 = RECORD a: Flag;  f: U14 END;  RS14 = RECORD a: Flag;  f: S14 END;
  U15 = BITS 15 FOR [0 .. 16_7FFF];  S15 = BITS 15 FOR [-16_4000 .. 16_3FFF];
  RU15 = RECORD a: Flag;  f: U15 END;  RS15 = RECORD a: Flag;  f: S15 END;
  U16 = BITS 16 FOR [0 .. 16_FFFF];  S16 = BITS 16 FOR [-16_8000 .. 16_7FFF];
  RU16 = RECORD a: Flag;  f: U16 END;  RS16 = RECORD a: Flag;  f: S16 END;
  U17 = BITS 17 FOR [0 .. 16_1FFFF];  S17 = BITS 17 FOR [-16_10000 .. 16_FFFF];
  RU17 = RECORD a: Flag;  f: U17 END;  RS17 = RECORD a: Flag;  f: S17 END;
  U18 = BITS 18 FOR [0 .. 16_3FFFF];  S18 = BITS 18 FOR [-16_20000 .. 16_1FFFF];
  RU18 = RECORD a: Flag;  f: U18 END;  RS18 = RECORD a: Flag;  f: S18 END;
  U19 = BITS 19 FOR [0 .. 16_7FFFF];  S19 = BITS 19 FOR [-16_40000 .. 16_3FFFF];
  RU19 = RECORD a: Flag;  f: U19 END;  RS19 = RECORD a: Flag;  f: S19 END;
  U20 = BITS 20 FOR [0 .. 16_FFFFF];  S20 = BITS 20 FOR [-16_80000 .. 16_7FFFF];
  RU20 = RECORD a: Flag;  f: U20 END;  RS20 = RECORD a: Flag;  f: S20 END;
  U21 = BITS 21 FOR [0 .. 16_1FFFFF];  S21 = BITS 21 FOR [-16_100000 .. 16_FFFFF];
  RU21 = RECORD a: Flag;  f: U21 END;  RS21 = RECORD a: Flag;  f: S21 END;
  U22 = BITS 22 FOR [0 .. 16_3FFFFF];  S22 = BITS 22 FOR [-16_200000 .. 16_1FFFFF];
  RU22 = RECORD a: Flag;  f: U22 END;  RS22 = RECORD a: Flag;  f: S22 END;
  U23 = BITS 23 FOR [0 .. 16_7FFFFF];  S23 = BITS 23 FOR [-16_400000 .. 16_3FFFFF];
  RU23 = RECORD a: Flag;  f: U23 END;  RS23 = RECORD a: Flag;  f: S23 END;
  U24 = BITS 24 FOR [0 .. 16_FFFFFF];  S24 = BITS 24 FOR [-16_800000 .. 16_7FFFFF];
  RU24 = RECORD a: Flag;  f: U24 END;  RS24 = RECORD a: Flag;  f: S24 END;
  U25 = BITS 25 FOR [0 .. 16_1FFFFFF];  S25 = BITS 25 FOR [-16_1000000 .. 16_FFFFFF];
  RU25 = RECORD a: Flag;  f: U25 END;  RS25 = RECORD a: Flag;  f: S25 END;
  U26 = BITS 26 FOR [0 .. 16_3FFFFFF];  S26 = BITS 26 FOR [-16_2000000 .. 16_1FFFFFF];
  RU26 = RECORD a: Flag;  f: U26 END;  RS26 = RECORD a: Flag;  f: S26 END;
  U27 = BITS 27 FOR [0 .. 16_7FFFFFF];  S27 = BITS 27 FOR [-16_4000000 .. 16_3FFFFFF];
  RU27 = RECORD a: Flag;  f: U27 END;  RS27 = RECORD a: Flag;  f: S27 END;
  U28 = BITS 28 FOR [0 .. 16_FFFFFFF];  S28 = BITS 28 FOR [-16_8000000 .. 16_7FFFFFF];
  RU28 = RECORD a: Flag;  f: U28 END;  RS28 = RECORD a: Flag;  f: S28 END;
  U29 = BITS 29 FOR [0 .. 16_1FFFFFFF];  S29 = BITS 29 FOR [-16_10000000 .. 16_FFFFFFF];
  RU29 = RECORD a: Flag;  f: U29 END;  RS29 = RECORD a: Flag;  f: S29 END;
  U30 = BITS 30 FOR [0 .. 16_3FFFFFFF];  S30 = BITS 30 FOR [-16_20000000 .. 16_1FFFFFFF];
  RU30 = RECORD a: Flag;  f: U30 END;  RS30 = RECORD a: Flag;  f: S30 END;
  U31 = BITS 31 FOR [0 .. 16_7FFFFFFF];  S31 = BITS 31 FOR [-16_40000000 .. 16_3FFFFFFF];
  RU31 = RECORD a: Flag;  f: U31 END;  RS31 = RECORD a: Flag;  f: S31 END;

VAR
  ru1 := RU1 {TRUE, 16_1};  rs1 := RS1 {TRUE, -16_1};
  ru2 := RU2 {TRUE, 16_3};  rs2 := RS2 {TRUE, -16_1};
  ru3 := RU3 {TRUE, 16_5};  rs3 := RS3 {TRUE, -16_3};
  ru4 := RU4 {TRUE, 16_9};  rs4 := RS4 {TRUE, -16_7};
  ru5 := RU5 {TRUE, 16_11};  rs5 := RS5 {TRUE, -16_F};
  ru6 := RU6 {TRUE, 16_21};  rs6 := RS6 {TRUE, -16_1F};
  ru7 := RU7 {TRUE, 16_41};  rs7 := RS7 {TRUE, -16_3F};
  ru8 := RU8 {TRUE, 16_81};  rs8 := RS8 {TRUE, -16_7F};
  ru9 := RU9 {TRUE, 16_101};  rs9 := RS9 {TRUE, -16_FF};
  ru10 := RU10 {TRUE, 16_201};  rs10 := RS10 {TRUE, -16_1FF};
  ru11 := RU11 {TRUE, 16_401};  rs11 := RS11 {TRUE, -16_3FF};
  ru12 := RU12 {TRUE, 16_801};  rs12 := RS12 {TRUE, -16_7FF};
  ru13 := RU13 {TRUE, 16_1001};  rs13 := RS13 {TRUE, -16_FFF};
  ru14 := RU14 {TRUE, 16_2001};  rs14 := RS14 {TRUE, -16_1FFF};
  ru15 := RU15 {TRUE, 16_4001};  rs15 := RS15 {TRUE, -16_3FFF};
  ru16 := RU16 {TRUE, 16_8001};  rs16 := RS16 {TRUE, -16_7FFF};
  ru17 := RU17 {TRUE, 16_10001};  rs17 := RS17 {TRUE, -16_FFFF};
  ru18 := RU18 {TRUE, 16_20001};  rs18 := RS18 {TRUE, -16_1FFFF};
  ru19 := RU19 {TRUE, 16_40001};  rs19 := RS19 {TRUE, -16_3FFFF};
  ru20 := RU20 {TRUE, 16_80001};  rs20 := RS20 {TRUE, -16_7FFFF};
  ru21 := RU21 {TRUE, 16_100001};  rs21 := RS21 {TRUE, -16_FFFFF};
  ru22 := RU22 {TRUE, 16_200001};  rs22 := RS22 {TRUE, -16_1FFFFF};
  ru23 := RU23 {TRUE, 16_400001};  rs23 := RS23 {TRUE, -16_3FFFFF};
  ru24 := RU24 {TRUE, 16_800001};  rs24 := RS24 {TRUE, -16_7FFFFF};
  ru25 := RU25 {TRUE, 16_1000001};  rs25 := RS25 {TRUE, -16_FFFFFF};
  ru26 := RU26 {TRUE, 16_2000001};  rs26 := RS26 {TRUE, -16_1FFFFFF};
  ru27 := RU27 {TRUE, 16_4000001};  rs27 := RS27 {TRUE, -16_3FFFFFF};
  ru28 := RU28 {TRUE, 16_8000001};  rs28 := RS28 {TRUE, -16_7FFFFFF};
  ru29 := RU29 {TRUE, 16_10000001};  rs29 := RS29 {TRUE, -16_FFFFFFF};
  ru30 := RU30 {TRUE, 16_20000001};  rs30 := RS30 {TRUE, -16_1FFFFFFF};
  ru31 := RU31 {TRUE, 16_40000001};  rs31 := RS31 {TRUE, -16_3FFFFFFF};

PROCEDURE Size1 (READONLY ru: RU1;  READONLY rs: RS1) =
  VAR u := ru.f;  s := rs.f;  cu: U1 := 16_1;  cs: S1 := -16_1;
  BEGIN Size (1, u, s, cu, cs, 16_1, -16_1) END Size1;

PROCEDURE Size2 (READONLY ru: RU2;  READONLY rs: RS2) =
  VAR u := ru.f;  s := rs.f;  cu: U2 := 16_3;  cs: S2 := -16_1;
  BEGIN Size (2, u, s, cu, cs, 16_3, -16_1) END Size2;

PROCEDURE Size3 (READONLY ru: RU3;  READONLY rs: RS3) =
  VAR u := ru.f;  s := rs.f;  cu: U3 := 16_5;  cs: S3 := -16_3;
  BEGIN Size (3, u, s, cu, cs, 16_5, -16_3) END Size3;

PROCEDURE Size4 (READONLY ru: RU4;  READONLY rs: RS4) =
  VAR u := ru.f;  s := rs.f;  cu: U4 := 16_9;  cs: S4 := -16_7;
  BEGIN Size (4, u, s, cu, cs, 16_9, -16_7) END Size4;

PROCEDURE Size5 (READONLY ru: RU5;  READONLY rs: RS5) =
  VAR u := ru.f;  s := rs.f;  cu: U5 := 16_11;  cs: S5 := -16_F;
  BEGIN Size (5, u, s, cu, cs, 16_11, -16_F) END Size5;

PROCEDURE Size6 (READONLY ru: RU6;  READONLY rs: RS6) =
  VAR u := ru.f;  s := rs.f;  cu: U6 := 16_21;  cs: S6 := -16_1F;
  BEGIN Size (6, u, s, cu, cs, 16_21, -16_1F) END Size6;

PROCEDURE Size7 (READONLY ru: RU7;  READONLY rs: RS7) =
  VAR u := ru.f;  s := rs.f;  cu: U7 := 16_41;  cs: S7 := -16_3F;
  BEGIN Size (7, u, s, cu, cs, 16_41, -16_3F) END Size7;

PROCEDURE Size8 (READONLY ru: RU8;  READONLY rs: RS8) =
  VAR u := ru.f;  s := rs.f;  cu: U8 := 16_81;  cs: S8 := -16_7F;
  BEGIN Size (8, u, s, cu, cs, 16_81, -16_7F) END Size8;

PROCEDURE Size9 (READONLY ru: RU9;  READONLY rs: RS9) =
  VAR u := ru.f;  s := rs.f;  cu: U9 := 16_101;  cs: S9 := -16_FF;
  BEGIN Size (9, u, s, cu, cs, 16_101, -16_FF) END Size9;

PROCEDURE Size10 (READONLY ru: RU10;  READONLY rs: RS10) =
  VAR u := ru.f;  s := rs.f;  cu: U10 := 16_201;  cs: S10 := -16_1FF;
  BEGIN Size (10, u, s, cu, cs, 16_201, -16_1FF) END Size10;

PROCEDURE Size11 (READONLY ru: RU11;  READONLY rs: RS11) =
  VAR u := ru.f;  s := rs.f;  cu: U11 := 16_401;  cs: S11 := -16_3FF;
  BEGIN Size (11, u, s, cu, cs, 16_401, -16_3FF) END Size11;

PROCEDURE Size12 (READONLY ru: RU12;  READONLY rs: RS12) =
  VAR u := ru.f;  s := rs.f;  cu: U12 := 16_801;  cs: S12 := -16_7FF;
  BEGIN Size (12, u, s, cu, cs, 16_801, -16_7FF) END Size12;

PROCEDURE Size13 (READONLY ru: RU13;  READONLY rs: RS13) =
  VAR u := ru.f;  s := rs.f;  cu: U13 := 16_1001;  cs: S13 := -16_FFF;
  BEGIN Size (13, u, s, cu, cs, 16_1001, -16_FFF) END Size13;

PROCEDURE Size14 (READONLY ru: RU14;  READONLY rs: RS14) =
  VAR u := ru.f;  s := rs.f;  cu: U14 := 16_2001;  cs: S14 := -16_1FFF;
  BEGIN Size (14, u, s, cu, cs, 16_2001, -16_1FFF) END Size14;

PROCEDURE Size15 (READONLY ru: RU15;  READONLY rs: RS15) =
  VAR u := ru.f;  s := rs.f;  cu: U15 := 16_4001;  cs: S15 := -16_3FFF;
  BEGIN Size (15, u, s, cu, cs, 16_4001, -16_3FFF) END Size15;

PROCEDURE Size16 (READONLY ru: RU16;  READONLY rs: RS16) =
  VAR u := ru.f;  s := rs.f;  cu: U16 := 16_8001;  cs: S16 := -16_7FFF;
  BEGIN Size (16, u, s, cu, cs, 16_8001, -16_7FFF) END Size16;

PROCEDURE Size17 (READONLY ru: RU17;  READONLY rs: RS17) =
  VAR u := ru.f;  s := rs.f;  cu: U17 := 16_10001;  cs: S17 := -16_FFFF;
  BEGIN Size (17, u, s, cu, cs, 16_10001, -16_FFFF) END Size17;

PROCEDURE Size18 (READONLY ru: RU18;  READONLY rs: RS18) =
  VAR u := ru.f;  s := rs.f;  cu: U18 := 16_20001;  cs: S18 := -16_1FFFF;
  BEGIN Size (18, u, s, cu, cs, 16_20001, -16_1FFFF) END Size18;

PROCEDURE Size19 (READONLY ru: RU19;  READONLY rs: RS19) =
  VAR u := ru.f;  s := rs.f;  cu: U19 := 16_40001;  cs: S19 := -16_3FFFF;
  BEGIN Size (19, u, s, cu, cs, 16_40001, -16_3FFFF) END Size19;

PROCEDURE Size20 (READONLY ru: RU20;  READONLY rs: RS20) =
  VAR u := ru.f;  s := rs.f;  cu: U20 := 16_80001;  cs: S20 := -16_7FFFF;
  BEGIN Size (20, u, s, cu, cs, 16_80001, -16_7FFFF) END Size20;

PROCEDURE Size21 (READONLY ru: RU21;  READONLY rs: RS21) =
  VAR u := ru.f;  s := rs.f;  cu: U21 := 16_100001;  cs: S21 := -16_FFFFF;
  BEGIN Size (21, u, s, cu, cs, 16_100001, -16_FFFFF) END Size21;

PROCEDURE Size22 (READONLY ru: RU22;  READONLY rs: RS22) =
  VAR u := ru.f;  s := rs.f;  cu: U22 := 16_200001;  cs: S22 := -16_1FFFFF;
  BEGIN Size (22, u, s, cu, cs, 16_200001, -16_1FFFFF) END Size22;

PROCEDURE Size23 (READONLY ru: RU23;  READONLY rs: RS23) =
  VAR u := ru.f;  s := rs.f;  cu: U23 := 16_400001;  cs: S23 := -16_3FFFFF;
  BEGIN Size (23, u, s, cu, cs, 16_400001, -16_3FFFFF) END Size23;

PROCEDURE Size24 (READONLY ru: RU24;  READONLY rs: RS24) =
  VAR u := ru.f;  s := rs.f;  cu: U24 := 16_800001;  cs: S24 := -16_7FFFFF;
  BEGIN Size (24, u, s, cu, cs, 16_800001, -16_7FFFFF) END Size24;

PROCEDURE Size25 (READONLY ru: RU25;  READONLY rs: RS25) =
  VAR u := ru.f;  s := rs.f;  cu: U25 := 16_1000001;  cs: S25 := -16_FFFFFF;
  BEGIN Size (25, u, s, cu, cs, 16_1000001, -16_FFFFFF) END Size25;

PROCEDURE Size26 (READONLY ru: RU26;  READONLY rs: RS26) =
  VAR u := ru.f;  s := rs.f;  cu: U26 := 16_2000001;  cs: S26 := -16_1FFFFFF;
  BEGIN Size (26, u, s, cu, cs, 16_2000001, -16_1FFFFFF) END Size26;

PROCEDURE Size27 (READONLY ru: RU27;  READONLY rs: RS27) =
  VAR u := ru.f;  s := rs.f;  cu: U27 := 16_4000001;  cs: S27 := -16_3FFFFFF;
  BEGIN Size (27, u, s, cu, cs, 16_4000001, -16_3FFFFFF) END Size27;

PROCEDURE Size28 (READONLY ru: RU28;  READONLY rs: RS28) =
  VAR u := ru.f;  s := rs.f;  cu: U28 := 16_8000001;  cs: S28 := -16_7FFFFFF;
  BEGIN Size (28, u, s, cu, cs, 16_8000001, -16_7FFFFFF) END Size28;

PROCEDURE Size29 (READONLY ru: RU29;  READONLY rs: RS29) =
  VAR u := ru.f;  s := rs.f;  cu: U29 := 16_10000001;  cs: S29 := -16_FFFFFFF;
  BEGIN Size (29, u, s, cu, cs, 16_10000001, -16_FFFFFFF) END Size29;

PROCEDURE Size30 (READONLY ru: RU30;  READONLY rs: RS30) =
  VAR u := ru.f;  s := rs.f;  cu: U30 := 16_20000001;  cs: S30 := -16_1FFFFFFF;
  BEGIN Size (30, u, s, cu, cs, 16_20000001, -16_1FFFFFFF) END Size30;

PROCEDURE Size31 (READONLY ru: RU31;  READONLY rs: RS31) =
  VAR u := ru.f;  s := rs.f;  cu: U31 := 16_40000001;  cs: S31 := -16_3FFFFFFF;
  BEGIN Size (31, u, s, cu, cs, 16_40000001, -16_3FFFFFFF) END Size31;

PROCEDURE AllSizes () =
  BEGIN
    Size1 (ru1, rs1);
    Size2 (ru2, rs2);
    Size3 (ru3, rs3);
    Size4 (ru4, rs4);
    Size5 (ru5, rs5);
    Size6 (ru6, rs6);
    Size7 (ru7, rs7);
    Size8 (ru8, rs8);
    Size9 (ru9, rs9);
    Size10 (ru10, rs10);
    Size11 (ru11, rs11);
    Size12 (ru12, rs12);
    Size13 (ru13, rs13);
    Size14 (ru14, rs14);
    Size15 (ru15, rs15);
    Size16 (ru16, rs16);
    Size17 (ru17, rs17);
    Size18 (ru18, rs18);
    Size19 (ru19, rs19);
    Size20 (ru20, rs20);
    Size21 (ru21, rs21);
    Size22 (ru22, rs22);
    Size23 (ru23, rs23);
    Size24 (ru24, rs24);
    Size25 (ru25, rs25);
    Size26 (ru26, rs26);
    Size27 (ru27, rs27);
    Size28 (ru28, rs28);
    Size29 (ru29, rs29);
    Size30 (ru30, rs30);
    Size31 (ru31, rs31);
  END AllSizes;

BEGIN
  Globals ();
  Locals (r, 2);
  Others (r, 2);
  AllSizes ();
  Wide.AllSizes ();
  IF Check.bad = 0 THEN IO.Put ("ok\n") ELSE IO.Put (Fmt.Int (Check.bad) & " bad\n") END;
END Main.
