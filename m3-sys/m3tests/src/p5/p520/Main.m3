(* As p503, but the value that another thread writes, read once, goes through
   a parameter, a procedure's result, or a record or an array in the frame
   before it is checked and used.  A compiler that puts the procedures in line,
   or that takes the value from the source of a copy, could read the variable
   twice. *)

MODULE Main;
IMPORT AtomicBoolean, IO, Fmt, Thread;

CONST
  Reads = 1000000;
  Wild  = 16_123456;

TYPE
  Rec = RECORD k: INTEGER := 0;  pad: ARRAY [0 .. 4] OF INTEGER END;
  Big = ARRAY [0 .. 63] OF INTEGER;
  Obj = OBJECT r: Rec;  b := Big {0, ..} END;
  Way = {Param, Result, Record, Array, Value, Var, RecordResult, Indirect};
  Counts = ARRAY [0 .. 8] OF INTEGER;
  Writer = Thread.Closure OBJECT OVERRIDES apply := Write END;

VAR
  stop := AtomicBoolean.T {FALSE};
  o := NEW (Obj);
  indirect := Get;
  count := ARRAY Way OF Counts {Counts {0, ..}, ..};

PROCEDURE Write (<*UNUSED*> self: Writer): REFANY =
  VAR i := 0;
  BEGIN
    WHILE NOT AtomicBoolean.Load (stop) DO
      o.r.k := i MOD 8;
      o.b[i MOD 64] := i;
      o.r.k := Wild;
      INC (i);
    END;
    RETURN NIL;
  END Write;

PROCEDURE Get (o: Obj): INTEGER = BEGIN RETURN o.r.k END Get;

PROCEDURE GetVar (o: Obj;  VAR k: INTEGER) = BEGIN k := o.r.k END GetVar;

PROCEDURE GetRec (o: Obj): Rec = BEGIN RETURN o.r END GetRec;

PROCEDURE SelectParam (k: INTEGER;  VAR c: Counts): INTEGER =
  BEGIN
    CASE k OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectParam;

PROCEDURE SelectResult (o: Obj;  VAR c: Counts): INTEGER =
  BEGIN
    CASE Get (o) OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectResult;

PROCEDURE SelectRecord (o: Obj;  VAR c: Counts): INTEGER =
  VAR r := o.r;
  BEGIN
    CASE r.k OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectRecord;

PROCEDURE SelectArray (o: Obj;  i: [0 .. 1];  VAR c: Counts): INTEGER =
  VAR a: ARRAY [0 .. 1] OF INTEGER;
  BEGIN
    a[0] := o.r.k;  a[1] := o.r.k;
    CASE a[i] OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectArray;

PROCEDURE SelectValue (r: Rec;  VAR c: Counts): INTEGER =
  BEGIN
    CASE r.k OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectValue;

PROCEDURE SelectVar (o: Obj;  VAR c: Counts): INTEGER =
  VAR k: INTEGER;
  BEGIN
    GetVar (o, k);
    CASE k OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectVar;

PROCEDURE SelectRecordResult (o: Obj;  VAR c: Counts): INTEGER =
  VAR r := GetRec (o);
  BEGIN
    CASE r.k OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectRecordResult;

PROCEDURE SelectIndirect (o: Obj;  VAR c: Counts): INTEGER =
  BEGIN
    CASE indirect (o) OF
    | 0 => INC (c[0]);  RETURN 3;
    | 1 => INC (c[1]);  RETURN 1;
    | 2 => INC (c[2]);  RETURN 4;
    | 3 => INC (c[3]);  RETURN 1;
    | 4 => INC (c[4]);  RETURN 5;
    | 5 => INC (c[5]);  RETURN 9;
    | 6 => INC (c[6]);  RETURN 2;
    | 7 => INC (c[7]);  RETURN 6;
    ELSE   INC (c[8]);  RETURN 0;
    END;
  END SelectIndirect;

PROCEDURE Same (o: Obj;  i: [0 .. 63]): BOOLEAN =
  (* b is a copy of a, and not of o.b. *)
  VAR a := o.b;  b := a;
  BEGIN
    RETURN a[i] = b[i];
  END Same;

PROCEDURE Fill (VAR a: Big;  o: Obj) = BEGIN a := o.b END Fill;

PROCEDURE SameVar (o: Obj;  i: [0 .. 63]): BOOLEAN =
  VAR a, b: Big;
  BEGIN
    Fill (a, o);  b := a;
    RETURN a[i] = b[i];
  END SameVar;

VAR n, sum, differ, differVar := 0;
BEGIN
  WITH t = Thread.Fork (NEW (Writer)) DO
    FOR i := 1 TO Reads DO
      INC (sum, SelectParam (o.r.k, count[Way.Param]));
      INC (sum, SelectResult (o, count[Way.Result]));
      INC (sum, SelectRecord (o, count[Way.Record]));
      INC (sum, SelectArray (o, i MOD 2, count[Way.Array]));
      INC (sum, SelectValue (o.r, count[Way.Value]));
      INC (sum, SelectVar (o, count[Way.Var]));
      INC (sum, SelectRecordResult (o, count[Way.RecordResult]));
      INC (sum, SelectIndirect (o, count[Way.Indirect]));
      IF NOT Same (o, i MOD 64) THEN INC (differ) END;
      IF NOT SameVar (o, i MOD 64) THEN INC (differVar) END;
    END;
    AtomicBoolean.Store (stop, TRUE);
    EVAL Thread.Join (t);
  END;
  FOR w := FIRST (Way) TO LAST (Way) DO
    n := 0;
    FOR i := FIRST (Counts) TO LAST (Counts) DO INC (n, count[w][i]) END;
    IF n # Reads THEN
      IO.Put (Fmt.Int (ORD (w)) & ": " & Fmt.Int (n) & "\n");
    END;
  END;
  IF differ # 0 OR differVar # 0 THEN
    IO.Put ("copies differ: " & Fmt.Int (differ) & " " & Fmt.Int (differVar) & "\n");
  END;
  IF sum >= 0 THEN IO.Put ("OK\n") END;
END Main.
