(* Test m3core Unwind, thin layer over over libgcc _Unwind_Backtrace.
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT Compiler, IO, RTIO, RTParams, RTProcedureSRC, RTStack, Unwind;
FROM UnwindTest IMPORT NoOpt;

CONST Depth = 4;
VAR
  debug := FALSE;
  depth := 0;
  local: ARRAY [0 .. Depth] OF ADDRESS; (* a local in each frame of Rec *)
  failures := 0;
  finally := 0;

PROCEDURE Finally(a:INTEGER)=BEGIN
  TRY FINALLY
    INC(finally, a);
    DEC(finally, a);
    INC(finally, 1);
    EVAL NoOpt(ADR(a));
  END;
END Finally;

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
  reason := Unwind.Backtrace(Backtrace_Visit);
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

PROCEDURE Walk():INTEGER=
  VAR
    n := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
    walkLocal := NoOpt(ADR(walkLocal));(* a local of this frame *)
    prev_pc: ADDRESS := NIL;
    prev_sp: ADDRESS := NIL;

  PROCEDURE Walk_Visit(uc: Unwind.Context):Unwind.ReasonCode=
  VAR walkVisitLocal := NoOpt(ADR(walkVisitLocal));(* a local of this frame *)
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

    IF prev_pc # NIL THEN
      EVAL Check(prev_sp < f.sp, "sp grows towards the caller");
      FOR i := FIRST(local) TO LAST(local) DO
        IF prev_sp <= local[i] AND local[i] < f.sp THEN found[i] := TRUE END;
      END;
    END;

   (* Unwind starts in its itself then proceeds to caller: its pc lies
       in this procedure(or in Rec, if this one was inlined there), and the
       frame after it lies above this procedure's locals.  Only that upper
       bound is checked: "sp" may be a frame pointer(I386_NT, and ARM64_NT's
       fast mode), with the frame's locals on either side of it. *)
    proc := NIL;
    RTProcedureSRC.FromPC(f.pc - 1, proc, file, name);

    EVAL Check(f.sp > ADR(walkVisitLocal), "CFA above trace function");
    EVAL Check(n < 3 OR f.sp > ADR(walkLocal), "CFA usually above caller");
    EVAL Check(f.pc # NIL, "f.pc # NIL");

    IF n <= Depth+1 THEN
      EVAL Check(proc = LOOPHOLE(Walk, ADDRESS) OR proc = LOOPHOLE(Rec, ADDRESS),
                  "Unwind is Walk or Rec(0..Depth)");
    END;
    IF n > 0 AND n <= Depth+1 THEN
      EVAL Check(proc = LOOPHOLE(Rec, ADDRESS), "Unwind > 0 is Rec(pc)(1..Depth)");
    END;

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
      EVAL Unwind.Backtrace(Walk_Visit);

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
    RETURN NoOpt(NIL);
  END Walk;

PROCEDURE Rec(VAR n: INTEGER):INTEGER=
  VAR here := n;
  BEGIN
    TRY
      local[n] := ADR(here);
      INC(here);
      IF here = Depth+1 THEN here := Walk() ELSE here := Rec(here) END;
      RETURN NoOpt(ADR(here)); (* no tail call *)
    FINALLY
      Finally(Compiler.ThisLine());
    END;
  END Rec;

VAR repeat := FALSE;

BEGIN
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
      RTIO.PutText(" Rec\n");
      RTIO.Flush();
    END;

    depth := 0;
    EVAL Rec(depth);

    repeat := (failures # 0 AND NOT debug);
    debug := TRUE;
    IF repeat THEN
      RTIO.PutText("\n\n--- again verbose upon failure ---\n\n");
      RTIO.Flush();
    END;
  UNTIL NOT repeat;
 
  IF failures = 0 THEN
    IO.Put("ok ");
    IO.PutInt(finally);
    IO.Put("\n");
  END;

END Main.
