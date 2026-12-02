(* Moved from p268, which was duplicated by an unrelated test in the
   packedVars branch. *) 

(* There were some bugs to do with loophole and shifts in the C++ backend.
   These prevented grisu from being used when built with that backend.
   Various bugs in C++ backend have been fixed and grisu should now work.
*) 

(* Grisu vs. C backend *)

UNSAFE MODULE Main;

IMPORT Grisu;
IMPORT IEEE;

IMPORT IO, Fmt, Scan, Text;
IMPORT Random;
IMPORT ETimer;

IMPORT LongRealRep AS LR;
IMPORT Word;
IMPORT DragonT;

CONST
  MaxSignifDigits          = 17;
  PrintValidate  : BOOLEAN = FALSE;
  PrintBench     : BOOLEAN = TRUE;
  DebugBench     : BOOLEAN = FALSE;

TYPE
  T = LONGREAL;
  BufType = ARRAY [0 .. MaxSignifDigits - 1] OF [0 .. 9];
  CharBuf = ARRAY [0 .. 20] OF CHAR;
  Int32 = BITS 32 FOR [-16_7FFFFFFF .. 16_7FFFFFFF];

  IEEEClass = {SignalingNaN, QuietNaN, Infinity, Normal, Denormal, Zero};

  DecimalApprox = RECORD
                    class : IEEEClass;
                    sign  : [0 .. 1];
                    len   : [1 .. MaxSignifDigits];
                    digits: ARRAY [0 .. MaxSignifDigits - 1] OF [0 .. 9];
                    exp   : INTEGER;
                    errorSign: [-1 .. 1]
                  END;

VAR
  res         : BOOLEAN;
  v, elapsed  : LONGREAL;
  buf         : BufType;
  length      : CARDINAL;
  decimalPoint: INTEGER;
  bad         : INTEGER  := 0;
  r           : Random.T;
  t           : ETimer.T;

PROCEDURE CHECK (r: BOOLEAN) =
  BEGIN
    IF NOT r THEN
      IO.Put("ERROR status\n\n");
    ELSE
      IO.Put("status ok\n");
    END;
  END CHECK;

PROCEDURE CHECK_EQT (t1: TEXT; buf: BufType; length: INTEGER) =
  VAR
    t2: TEXT;
    cb: CharBuf;
  BEGIN
    IO.Put("length ");
    IO.PutInt(length);
    IO.Put("  ");
    FOR i := 0 TO length - 1 DO cb[i] := VAL(ORD('0') + buf[i], CHAR); END;

    t2 := Text.FromChars(SUBARRAY(cb, 0, length));
    IF NOT Text.Equal(t1, t2) THEN
      IO.Put("digits - Error - should be " & t1 & " is " & t2 & "\n");
    ELSE
      IO.Put("digits ok " & t1 & " " & t2 & "\n");
    END;
  END CHECK_EQT;

PROCEDURE CHECK_EQN (t1, t2: INTEGER) =
  BEGIN
    IF t1 # t2 THEN
      IO.Put("ERROR point\n");
      IO.Put("should be " & Fmt.Int(t1) & " is " & Fmt.Int(t2) & "\n");
    ELSE
      IO.Put("point ok " & Fmt.Int(t1) & "\n");
    END;
    IO.Put("\n");
  END CHECK_EQN;

PROCEDURE SimpleReal () =
  VAR single: REAL;
  BEGIN
    (* simple Fmt.Real tests *)
    single := 7.1E-46;
    IO.Put("7.1E-46 -> " & Fmt.Real(single) & "\n");
    single := 2.1E2;
    IO.Put("2.1E2 -> " & Fmt.Real(single) & "\n");
    single := 32.1234E5;
    IO.Put("32.1234E5 -> " & Fmt.Real(single) & "\n");
    single := 0.003E7;
    IO.Put("0.003E7 -> " & Fmt.Real(single) & "\n");
    single := 5.5E2;
    IO.Put("5.5E2 -> " & Fmt.Real(single) & "\n");
  END SimpleReal;

PROCEDURE SimpleLongReal () =
  VAR v: LONGREAL;
  BEGIN
    (* simple Fmt.LongReal tests *)
    v := 1.0D0;
    IO.Put("1.0D0 -> " & Fmt.LongReal(v) & "\n");
    v := 2.0D1;
    IO.Put("2.0D1 -> " & Fmt.LongReal(v) & "\n");
    v := 4.8765432D78;
    IO.Put("4.8765432D78 -> " & Fmt.LongReal(v) & "\n");
    v := 9.0123456789012345D307;
    IO.Put("9.0123456789012345 -> " & Fmt.LongReal(v) & "\n");
    v := 3.1234456789012345D-306;
    IO.Put("3.1234456789012345D-306 -> " & Fmt.LongReal(v) & "\n");
  END SimpleLongReal;

PROCEDURE FastDtoaShortestVariousDoubles () =
  VAR
    status            : BOOLEAN;
    point             : INTEGER;
    length            : CARDINAL;
    buffer            : BufType;
    min_double                      := 5.0D-324;
    max_double                      := 1.7976931348623157D308;
    smallest_normal64               := 16_0010000000000000L;
    largest_denormal64              := 16_000FFFFFFFFFFFFFL;
    d                 : IEEE.Double;
    v                 : LONGREAL;
  BEGIN
    IO.Put("\nVarious doubles\n");

    (* not using shortest asking for 6 digits precision *)
    status :=
      Grisu.FastDtoa(12.3456789d4, Grisu.FastDtoaMode.FAST_DTOA_PRECISION,
                     6, buffer, length, point);
    CHECK(status);
    CHECK_EQT("123457", buffer, length);
    CHECK_EQN(5, point);

    (* not using shortest asking for 9 digits precision *)
    status := Grisu.FastDtoa(
                12.34567890123d4, Grisu.FastDtoaMode.FAST_DTOA_PRECISION,
                9, buffer, length, point);
    CHECK(status);
    CHECK_EQT("123456789", buffer, length);
    CHECK_EQN(5, point);

    (* passing in REAL, asking for shortest single *)
    status := Grisu.FastDtoa(FLOAT(1.2e3, LONGREAL),
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST_SINGLE,
                             0, buffer, length, point);
    CHECK(status);
    CHECK_EQT("12", buffer, length);
    CHECK_EQN(3, point);

    (* Error this REAL is outside minimum *)
    status := Grisu.FastDtoa(FLOAT(7.1e-46, LONGREAL),
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST_SINGLE,
                             0, buffer, length, point);
    CHECK(status);

    status := Grisu.FastDtoa(2.2250738585072014d-308,
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);
    CHECK(status);
    CHECK_EQT("22250738585072014", buffer, length);
    CHECK_EQN(-308, point);

    (* numbers from original grisu test *)

    status :=
      Grisu.FastDtoa(min_double, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                     buffer, length, point);
    IO.Put("min double \n");
    CHECK(status);
    CHECK_EQT("5", buffer, length);
    CHECK_EQN(-324, point);

    status :=
      Grisu.FastDtoa(max_double, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                     buffer, length, point);
    IO.Put("max double \n");
    CHECK(status);
    CHECK_EQT("17976931348623157", buffer, length);
    CHECK_EQN(308, point);

    status :=
      Grisu.FastDtoa(4294967272.0D0, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST,
                     0, buffer, length, point);
    CHECK(status);
    CHECK_EQT("4294967272", buffer, length);
    CHECK_EQN(9, point);

    status := Grisu.FastDtoa(4.1855804968213567D298,
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);
    CHECK(status);
    CHECK_EQT("4185580496821357", buffer, length);
    CHECK_EQN(298, point);

    status := Grisu.FastDtoa(5.5626846462680035D-309,
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);
    CHECK(status);
    CHECK_EQT("5562684646268003", buffer, length);
    CHECK_EQN(-309, point);

    status :=
      Grisu.FastDtoa(2147483648.0D0, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST,
                     0, buffer, length, point);
    CHECK(status);
    CHECK_EQT("2147483648", buffer, length);
    CHECK_EQN(9, point);

    d := NEW(IEEE.Double).init(LOOPHOLE(smallest_normal64, LONGREAL));
    v := d.value();
    status := Grisu.FastDtoa(v, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);
    IO.Put("smallest normal \n");
    CHECK(status);
    CHECK_EQT("22250738585072014", buffer, length);
    CHECK_EQN(-308, point);

    d := NEW(IEEE.Double).init(LOOPHOLE(largest_denormal64, LONGREAL));
    v := d.value();
    status := Grisu.FastDtoa(v, Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);
    IO.Put("largest denormal \n");
    CHECK(status);
    CHECK_EQT("2225073858507201", buffer, length);
    CHECK_EQN(-308, point);

    (* Not all FastDtoa variants manage to compute this number.*)
    status := Grisu.FastDtoa(3.5844466002796428D+298,
                             Grisu.FastDtoaMode.FAST_DTOA_SHORTEST, 0,
                             buffer, length, point);

    CHECK(status);
    IF status THEN
      CHECK_EQT("35844466002796428", buffer, length);
      CHECK_EQN(298, point);
    END;

  END FastDtoaShortestVariousDoubles;

PROCEDURE RandReal (): REAL =
  VAR
    t1, t2: INTEGER;
    txt   : TEXT;
    res   : REAL;
  BEGIN
    t1 := r.integer(1, LAST(Int32));
    t2 := r.integer(-37, 37);
    txt := "1." & Fmt.Int(t1) & "D" & Fmt.Int(t2);

    res := Scan.Real(txt); <* NOWARN *>
    RETURN res;
  END RandReal;

PROCEDURE RandLongReal (): LONGREAL =
  VAR
    t1, t2: INTEGER;
    txt   : TEXT;
    res   : LONGREAL;
  BEGIN
    t1 := r.integer(1, LAST(INTEGER));
    t2 := r.integer(-305, 305);
    txt := "1." & Fmt.Int(t1) & "D" & Fmt.Int(t2);

    res := Scan.LongReal(txt); <* NOWARN *>
    RETURN res;
  END RandLongReal;

(* This benchmarks Fmt.Real and Fmt.LongReal which calls grisu3 or
   dragon *)
PROCEDURE Benchmark () = <*NOWARN*>
  CONST N = 100000;
  VAR
    resR, resL: TEXT;
    xx        : INTEGER;
    yy        : Int32;
    single_v  : REAL;
  BEGIN
    IO.Put("\nBenchmark - Fmt.LongReal and Fmt.Real\n");
    r := NEW(Random.Default).init();

    t := ETimer.New("time1");
    ETimer.Enable();
    ETimer.ResetAll();
    ETimer.Push(t);

    FOR i := 0 TO N DO

      (* this random will mostly fall between 249 and 250 exponent since
         that is where most numbers are v :=
         r.longreal(-1.1D250,1.1D250); *)
      xx := r.integer(FIRST(INTEGER), LAST(INTEGER));
      v := LOOPHOLE(xx, LONGREAL);
      resL := Fmt.LongReal(v);

      yy := r.integer(FIRST(Int32), LAST(Int32));
      single_v := LOOPHOLE(yy, REAL);
      resR := Fmt.Real(single_v);

      IF DebugBench THEN IO.Put(resL & "\n"); IO.Put(resR & "\n"); END;
    END;

    elapsed := ETimer.Elapsed(t);
    IF PrintBench THEN
      IO.Put("Benchmark iters " & Fmt.Int(N) & " time: "
               & Fmt.LongReal(elapsed) & "\n");
    END;
  END Benchmark;

PROCEDURE Validate (grisu: BOOLEAN) =
  CONST NTests = 10000;
  VAR
    grisuMode                  := Grisu.FastDtoaMode.FAST_DTOA_SHORTEST;
    percentFail: REAL;
    da         : DecimalApprox;
  BEGIN
    IF grisu THEN
      IO.Put("\nValidate FastDtoa\n");
    ELSE
      IO.Put("\nValidate Dragon\n");
    END;

    r := NEW(Random.Default).init();
    t := ETimer.New("time1");
    ETimer.Enable();
    ETimer.ResetAll();
    ETimer.Push(t);
    bad := 0;

    FOR i := 0 TO NTests DO

      CASE i MOD 3 OF
      | 0 => grisuMode := Grisu.FastDtoaMode.FAST_DTOA_SHORTEST;
      | 1 => grisuMode := Grisu.FastDtoaMode.FAST_DTOA_PRECISION;
      | 2 => grisuMode := Grisu.FastDtoaMode.FAST_DTOA_SHORTEST_SINGLE;
      END;

      IF grisuMode = Grisu.FastDtoaMode.FAST_DTOA_SHORTEST_SINGLE THEN
        v := FLOAT(RandReal(), LONGREAL);
      ELSE
        v := RandLongReal();
      END;

      IF grisu THEN
        res :=
          Grisu.FastDtoa(
            v, grisuMode,
            requestedDigits := 15, (* only releveant for dtoa_precision *)
            buffer := buf, length := length, decimalPoint := decimalPoint);

        IF res THEN
          IF PrintValidate THEN
            FOR i := 0 TO length - 1 DO IO.PutInt(buf[i]); END;
            IO.Put(" -- ");
            IO.PutInt(length);
            IO.Put(" -- ");
            IO.PutInt(decimalPoint);
            IO.Put("\n");
          END;
        ELSE
          INC(bad);
          IF PrintValidate THEN
            IO.Put("  -- Grisu failed " & Fmt.LongReal(v) & "\n");
          END;
        END;
      ELSE
        (* dragon *)
        da := DoDragon(v);
      END;
    END;

    elapsed := ETimer.Elapsed(t);

    percentFail := FLOAT(bad, REAL) / FLOAT(NTests, REAL) * 100.0E0;
    IF PrintValidate THEN
      IO.Put("Validate time: " & Fmt.LongReal(elapsed) & " - Number tested "
               & Fmt.Int(NTests) & " - " & Fmt.Int(bad) & " failed "
               & Fmt.Real(percentFail) & "%\n");
    END;

  END Validate;

PROCEDURE DoDragon (x: T): DecimalApprox =
  VAR
    xx                             := LOOPHOLE(x, LR.T);
    res            : DecimalApprox;
    exp, sig0, sig1: INTEGER;
    count          : CARDINAL;
  BEGIN
    (* we have the lower 32 bits in significand1, the upper 20 bits in
       significand0 and may be a bit to set at the top (if bits = 53) *)

    sig1 := Word.And(xx.significand1, 16_ffffffff);
    sig0 := Word.And(xx.significand0, 16_fffff);

    IF xx.exponent = 0 THEN
      exp := -1021;
    ELSE
      exp := xx.exponent - 1022;
      sig0 := Word.Or(sig0, 16_100000); (* add the implied 53rd bit *)
    END;

    DragonT.F(exp, 0, 0, sig0, sig1, 53, DragonT.CutoffMode.normal, 0,
              res.digits, count, res.exp);
    RETURN res;
  END DoDragon;

BEGIN

  FastDtoaShortestVariousDoubles();

  SimpleReal();
  SimpleLongReal();

  Validate(TRUE);
  Validate(FALSE);
(*
  Benchmark();
*)
END Main.
