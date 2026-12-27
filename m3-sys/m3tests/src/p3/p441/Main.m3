(* Test m3core Unwind, thin layer over over libgcc _Unwind_Backtrace.
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior or caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC, RTStack, Unwind;
FROM UnwindTest IMPORT Init, Rec;

CONST Depth = 4;
VAR
  debug := FALSE;
  depth := 0;
  local: ARRAY [0 .. Depth] OF ADDRESS; (* a local in each frame of Rec *)
  failures := 0;

PROCEDURE Backtrace()=
  VAR index := 0;
      reason := Unwind.ReasonCode.None;
  PROCEDURE Backtrace_Visit(context: Unwind.Context):Unwind.ReasonCode=
  BEGIN
    IF debug THEN
      RTIO.PutInt(index);
      RTIO.PutText(":");
      RTIO.PutText("pc:"); RTIO.PutAddr(Unwind.IP(context));
      RTIO.PutText(" sp:"); RTIO.PutAddr(Unwind.CFA(context));
      RTIO.PutText(" start:"); RTIO.PutAddr(Unwind.RegionStart(context));
      RTIO.PutText("\n");
      RTIO.Flush();
    END;
    INC(index);
    RETURN Unwind.ReasonCode.None;
  END Backtrace_Visit;

BEGIN
  reason := Unwind.Backtrace(Backtrace_Visit);<*NOWARN*>
  IF debug THEN
    RTIO.PutText("backtrace:");
    RTIO.PutInt(ORD(reason));
    RTIO.PutText("\n");
    RTIO.Flush();
  END;
END Backtrace;

PROCEDURE Check(ok: BOOLEAN;  what: TEXT): BOOLEAN =
  BEGIN
    IF NOT ok THEN
      INC(failures);
      IO.Put("FAIL: " & what & "\n")
    END;
    RETURN ok;
  END Check;

PROCEDURE Walk()=
  VAR
    n := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
    walkLocal := ADR(walkLocal);(* a local of this frame *)
    prev_pc: ADDRESS := NIL;
    prev_sp: ADDRESS := NIL;

  PROCEDURE Walk_Visit(uc: Unwind.Context):Unwind.ReasonCode=
  VAR walkVisitLocal := ADR(walkVisitLocal); (* a local of this frame *)
      proc: ADDRESS := NIL;  file, name: RTProcedureSRC.Name;
      f: RTStack.Frame;
  BEGIN
    f.pc := Unwind.IP(uc);(* instruction pointer *)
    f.sp := Unwind.CFA(uc);(* canonical frame address *)
    IF f.pc = NIL OR n >= 100 THEN RETURN Unwind.ReasonCode.NormalStop END;
    f.startIP := Unwind.RegionStart(uc);

   (* _Unwind does not give end of function. Assume we are within function if we got a start. Or both NIL. *)
    f.endIP := NIL;
    IF f.startIP # NIL THEN
      f.endIP := f.pc;
    END;

    IF debug THEN
      RTIO.PutText("n:"); RTIO.PutInt(n);
      RTIO.PutText(" walkLocal:"); RTIO.PutAddr(ADR(walkLocal));
      RTIO.PutText(" walkVisitLocal:"); RTIO.PutAddr(ADR(walkVisitLocal));
      RTIO.PutText(" pc:"); RTIO.PutAddr(f.pc);
      RTIO.PutText(" sp:"); RTIO.PutAddr(f.sp);
      RTIO.PutText(" startIP:"); RTIO.PutAddr(f.startIP);
      RTIO.PutText(" endIP:"); RTIO.PutAddr(f.endIP);
      RTIO.PutText("\n");
      RTIO.Flush();
    END;

    EVAL Check(prev_sp < f.sp, "sp grows towards the caller");
    IF prev_pc # NIL THEN
      FOR i := FIRST(local) TO LAST(local) DO
        IF prev_sp <= local[i] AND local[i] < f.sp THEN found[i] := TRUE END;
      END;
    END;

   (* Unwind starts in itself then proceeds to caller: its pc lies
       in this procedure (or in Rec, if this one was inlined there), and the
       frame after it lies above this procedure's locals.  Only that upper
       bound is checked: "sp" may be a frame pointer (x86, ARM64),
       with the frame's locals on either side of it. *)
    proc := NIL;
    RTProcedureSRC.FromPC(f.pc - 1, proc, file, name);

	(* The conditions here might be a bit off. If they fail, they can probably be relaxed. *)

    EVAL Check(f.sp > walkVisitLocal, "CFA above trace function");
    EVAL Check(n < 2 OR f.sp > walkLocal, "CFA usually above caller (2)");
    EVAL Check(n < 1 OR f.sp > walkLocal, "CFA usually above caller (1)");
    EVAL Check(f.pc # NIL, "f.pc # NIL");

    EVAL Check(n # 0 OR proc = LOOPHOLE(Walk, ADDRESS), "Unwind pc 0 is Walk");
    EVAL Check(n = 0 OR n > Depth OR proc = LOOPHOLE(Rec, ADDRESS), "Unwind pc 1..Depth is Rec");
    EVAL Check(n = 0 OR n > (Depth + 1) OR proc = LOOPHOLE(Rec, ADDRESS), "Unwind pc 1..Depth+1 is Rec");

    prev_pc := f.pc;
    prev_sp := f.sp;

    INC(n);
    RETURN Unwind.ReasonCode.None;
  END Walk_Visit;

  BEGIN
    FOR i := FIRST(found) TO LAST(found) DO found[i] := FALSE END;

    IF debug THEN
      RTIO.PutText("\nlocal[0]:"); RTIO.PutAddr(local[0]);
      RTIO.PutText("\nlocal[1]:"); RTIO.PutAddr(local[1]);
      RTIO.PutText("\nlocal[2]:"); RTIO.PutAddr(local[2]);
      RTIO.PutText("\nlocal[3]:"); RTIO.PutAddr(local[3]);
      RTIO.PutText("\nlocal[4]:"); RTIO.PutAddr(local[4]);
      RTIO.PutText("\n");
      RTIO.Flush();
    END;

    IF Unwind.Present() THEN
      EVAL Unwind.Backtrace(Walk_Visit);<*NOWARN*>

      IF NOT Check(n > Depth, "at least Depth frames") THEN
        RTIO.PutText("n:");
        RTIO.PutInt(n);
        RTIO.PutText(" Depth:");
        RTIO.PutInt(Depth);
        RTIO.PutText("\n");
        RTIO.Flush();
      END;
      FOR i := FIRST(found) TO LAST(found) DO
        EVAL Check(found[i], "each local lies in a frame");
      END;
    END;
  END Walk;

VAR repeat := FALSE;

BEGIN
  Init();
  debug := RTParams.IsPresent("debug");

  REPEAT
    IF debug THEN
      RTIO.PutText("Unwind.Backtrace(context)\n");
      RTIO.Flush();
    END;

    IF Unwind.Present() THEN
      Backtrace();
    END;

    IF debug THEN
      RTIO.PutText("Walk:");
      RTIO.PutAddr(LOOPHOLE(Walk, ADDRESS));
      RTIO.PutText(" Rec:");
      RTIO.PutAddr(LOOPHOLE(Rec, ADDRESS));
      RTIO.PutText(" Unwind.Backtrace:");
      RTIO.PutAddr(LOOPHOLE(Unwind.Backtrace, ADDRESS));
      RTIO.PutText("\n");
      RTIO.Flush();
    END;

    depth := 0;
    Rec(depth, ADR(local), Depth, LOOPHOLE(Walk, ADDRESS));

    repeat := (failures # 0 AND NOT debug);
    debug := TRUE;
    IF repeat THEN
      RTIO.PutText("\n\n--- again verbose upon failure ---\n\n");
      RTIO.Flush();
    END;
  UNTIL NOT repeat;
 
  IF failures = 0 THEN
    IO.Put("ok\n");
  END;

END Main.
