MODULE Main;

(* Named record constants, one of this unit and one imported: a compiler may
   keep one copy of each, so nothing that starts from the constant may change
   it: a VALUE parameter, a variable it is assigned to, a result, a field or an
   element that it fills, a new record.  Each is changed here and the constant
   read again. *)

IMPORT Test, Text, Consts, RTCollector;

TYPE
  Color = {Red, Green, Blue};
  Arr = ARRAY [0..3] OF INTEGER;
  Rec = RECORD
    i   : INTEGER;
    t   : TEXT;
    a   : Arr;
    p   : Consts.Pt;
    s   : SET OF [0..199];
    c   : Color;
    f   : LONGREAL;
    proc: PROCEDURE (): INTEGER;
  END;
  Obj = OBJECT r := C END;

CONST
  C = Rec {i := 7, t := "seven", a := Arr {1, 2, 3, 4}, p := Consts.Here,
           s := SET OF [0..199] {1, 64, 199}, c := Color.Green, f := 2.5D0,
           proc := Nine};
  Two = ARRAY [0..1] OF Rec {C, C};

PROCEDURE Nine (): INTEGER = BEGIN RETURN 9 END Nine;

PROCEDURE Same (READONLY r: Rec): BOOLEAN =
  BEGIN
    RETURN r.i = 7 AND Text.Equal (r.t, "seven") AND r.a = Arr {1, 2, 3, 4}
       AND r.p = Consts.Pt {3, 4} AND r.s = SET OF [0..199] {1, 64, 199}
       AND r.c = Color.Green AND r.f = 2.5D0 AND r.proc () = 9;
  END Same;

PROCEDURE SameBits (READONLY b: Consts.Packed): BOOLEAN =
  BEGIN
    RETURN b.a = 5 AND b.b = 4097 AND Text.Equal (b.t, "bits");
  END SameBits;

PROCEDURE Spoil (VAR r: Rec) =
  BEGIN
    r.i := 0;  r.t := "x" & r.t;  r.a[2] := 99;  r.p.y := 98;
    r.s := r.s + SET OF [0..199] {100};  r.c := Color.Blue;  r.f := 0.0D0;
  END Spoil;

PROCEDURE ByValue (<*NOWARN*> r: Rec) = BEGIN Spoil (r);  Test.check (r.i = 0) END ByValue;

PROCEDURE PtByValue (p: Consts.Pt): INTEGER =
  BEGIN INC (p.x, 10);  p.y := 0;  RETURN p.x + p.y END PtByValue;

PROCEDURE BitsByValue (b: Consts.Packed) =
  BEGIN b.a := 1;  b.b := 2;  b.t := NIL;  Test.check (b.b = 2) END BitsByValue;

PROCEDURE Result (): Rec = BEGIN RETURN C END Result;

PROCEDURE Default (<*NOWARN*> r := C): INTEGER =
  BEGIN r.a[0] := 50;  RETURN r.a[0] + r.a[1] END Default;

PROCEDURE Check () =
  BEGIN
    Test.check (Same (C));  Test.check (Same (Two[0]));  Test.check (Same (Two[1]));
    Test.check (SameBits (Consts.Bits));
    Test.checkI (Consts.Here.x, 3);  Test.checkI (Consts.Here.y, 4);
    Test.checkI (C.a[2], 3);  Test.checkI (C.p.y, 4);  Test.check (64 IN C.s);
    Test.checkI (C.proc (), 9);
  END Check;

VAR
  v: Rec;
  a: ARRAY [0..2] OF Rec;
  b: Consts.Packed;
  q := NEW (REF Rec);
  o: Obj;
BEGIN
  Check ();
  ByValue (C);  Check ();
  Test.checkI (PtByValue (Consts.Here), 13);  Test.checkI (PtByValue (C.p), 13);
  Check ();
  BitsByValue (Consts.Bits);  Check ();
  v := C;  Spoil (v);  Check ();
  v := Result ();  Test.check (Same (v));  Spoil (v);  Check ();
  FOR i := 0 TO 2 DO a[i] := C END;
  Spoil (a[1]);  Test.check (Same (a[0]));  Test.check (Same (a[2]));  Check ();
  b := Consts.Bits;  INC (b.b);  b.t := "other";  Test.checkI (b.b, 4098);  Check ();
  q^ := C;  Spoil (q^);  Check ();
  o := NEW (Obj);  Spoil (o.r);  o := NEW (Obj);  Test.check (Same (o.r));  Check ();
  Test.checkI (Default (), 52);  Test.checkI (Default (), 52);  Check ();
  WITH w = C DO
    FOR i := 0 TO LAST (w.a) DO Test.checkI (w.a[i], i + 1) END;
    v := w;
  END;
  Spoil (v);
  RTCollector.Collect ();  Check ();
  Test.done ();
END Main.
