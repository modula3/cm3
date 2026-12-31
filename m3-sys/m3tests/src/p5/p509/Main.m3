MODULE Main;

(* A packed field can hold a record or an array at an odd byte.  What is in it
   is then less aligned than its type wants.  It is read and written there,
   and the record or the array is copied to be passed by value, or READONLY
   since its type is packed.  (No scalar crosses a word, of 32 bits either.) *)

IMPORT Test;

TYPE
  Num = [0 .. 1000];
  In = RECORD
    n: Num := 7;
    k: BITS 8 FOR [0 .. 255] := 1;
    l: BITS 8 FOR [0 .. 255] := 0;
  END;
  Row = ARRAY [0 .. 0] OF Num;
  Out = RECORD
    a: BITS 8 FOR [0 .. 255] := 255;
    in: BITS 32 FOR In := In {};
    b: BITS 24 FOR [0 .. 16_FFFFFF] := 16_FFFFFF;
    c: BITS 8 FOR [0 .. 255] := 255;
    row: BITS 16 FOR Row := Row {4};
    d: BITS 8 FOR [0 .. 255] := 255;
  END;
  Obj = OBJECT  o: Out;  END;

PROCEDURE Sum (READONLY r: In): INTEGER =
  BEGIN RETURN r.k + r.l + r.n END Sum;

PROCEDURE Total (READONLY a: ARRAY OF Num): INTEGER =
  VAR t := 0;
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO INC (t, a[i]) END;
    RETURN t;
  END Total;

PROCEDURE Twice (n: Num): INTEGER =
  BEGIN RETURN n + n END Twice;

PROCEDURE Changed (r: In): In =
  BEGIN INC (r.n);  RETURN r END Changed;

PROCEDURE Try (VAR o: Out;  zero: INTEGER) =
  VAR r: In;
  BEGIN
    o.in.n := 8;  INC (o.in.n);
    Test.checkI (o.in.n, 9);
    Test.checkI (Sum (o.in), 10);
    Test.checkI (Twice (o.in.n), 18);
    r := Changed (o.in);
    Test.checkI (r.n, 10);
    Test.checkI (o.in.n, 9);
    o.in := r;
    WITH in = o.in, n = o.in.n DO
      INC (n, 5);  INC (in.n);  in.k := 2;
      Test.checkI (n, 16);
      Test.checkI (Sum (in), 18);
      Test.checkI (Twice (n), 32);
    END;
    o.row[zero] := 38;  INC (o.row[0], 2);
    WITH row = o.row, e = o.row[zero] DO
      INC (e);  INC (row[zero]);
      Test.checkI (e, 42);
      Test.checkI (Total (row), 42);
    END;
    Test.checkI (Total (o.row), 42);
    Test.checkI (o.a, 255);
    Test.checkI (o.b, 16_FFFFFF);
    Test.checkI (o.c, 255);
    Test.checkI (o.d, 255);
  END Try;

VAR
  v   : Out;
  ref := NEW (REF Out);
  obj := NEW (Obj);
BEGIN
  Try (v, 0);  Try (ref^, 0);  Try (obj.o, 0);
  INC (obj.o.in.n);  INC (ref.in.n);
  Test.checkI (obj.o.in.n + ref.in.n + v.in.n, 50);
  Test.done ();
END Main.
