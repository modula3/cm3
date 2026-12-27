(* Test m3core RTUnwind, layer over over libgcc _Unwind_Backtrace (and in near
* future, otherwise on Darwin and NT).
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior or caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC;
FROM UnwindTest IMPORT Init, Rec;
FROM RTStack IMPORT Frame;
FROM RTUnwind IMPORT CFA_Less, CFA_LessOrEqual, CFA_Greater, CFA_GreaterOrEqual,
 Present, ReasonCode, ReasonCode_None, ReasonCode_NormalStop, IP, CFA, RegionStart, Context, Backtrace;
FROM RTIO IMPORT PutAddr, PutInt, PutText, Flush;

CONST Depth = 4;
VAR
  debug := FALSE;
  depth := 0;
  local := ARRAY [0 .. Depth] OF ADDRESS{NIL, ..}; (* a local in each frame of Rec *)
  failures := 0;

TYPE BacktraceContext = RECORD
  index := 0;
END;

PROCEDURE Backtrace_Visit(registerContext: Context; untypedContext: ADDRESS):ReasonCode=
VAR context := LOOPHOLE(untypedContext, UNTRACED REF BacktraceContext);
BEGIN
  IF debug THEN
    PutInt(context.index);
    PutText(":");
    PutText("pc:"); PutAddr(IP(registerContext));
    PutText(" sp:"); PutAddr(CFA(registerContext));
    PutText(" start:"); PutAddr(RegionStart(registerContext));
    PutText("\n");
    Flush();
  END;
  INC(context.index);
  RETURN ReasonCode_None;
END Backtrace_Visit;

PROCEDURE Backtrace()=
  VAR context := BacktraceContext{};
      reason := ReasonCode_None;
BEGIN
  reason := Backtrace(Backtrace_Visit, ADR(context));
  IF debug THEN
    PutText("backtrace:");
    PutInt(ORD(reason));
    PutText("\n");
    Flush();
  END;
END Backtrace;

TYPE WalkContext = RECORD
  n := 0;
  found := ARRAY [0 .. Depth] OF BOOLEAN{FALSE, ..};
  walkLocal: ADDRESS := NIL; (* a local of this frame *)
  prev_pc: ADDRESS := NIL;
  prev_sp: ADDRESS := NIL;
END;

PROCEDURE Check(ok: BOOLEAN;  what: TEXT): BOOLEAN =
  BEGIN
    IF NOT ok THEN
      INC(failures);
      IO.Put("FAIL: " & what & "\n")
    END;
    RETURN ok;
  END Check;

PROCEDURE Walk_Visit(registerContext: Context; untypedContext: ADDRESS):ReasonCode=
VAR walkVisitLocal := ADR(walkVisitLocal); (* a local of this frame *)
    proc: ADDRESS := NIL;
    file: RTProcedureSRC.Name;
    name: RTProcedureSRC.Name;
    f := Frame{};
    context := LOOPHOLE(untypedContext, UNTRACED REF WalkContext);
BEGIN
  f.pc := IP(registerContext);(* instruction pointer *)
  f.sp := CFA(registerContext);(* canonical frame address *)
  IF f.pc = NIL OR context.n >= 100 THEN RETURN ReasonCode_NormalStop END;
  f.startIP := RegionStart(registerContext);
  f.endIP := RegionStart(registerContext);

  IF debug THEN
    PutText("n:"); PutInt(context.n);
    PutText(" walkLocal:"); PutAddr(ADR(context.walkLocal));
    PutText(" walkVisitLocal:"); PutAddr(ADR(walkVisitLocal));
    PutText(" pc:"); PutAddr(f.pc);
    PutText(" sp:"); PutAddr(f.sp);
    PutText(" startIP:"); PutAddr(f.startIP);
    PutText(" endIP:"); PutAddr(f.endIP);
    PutText("\n");
    Flush();
  END;

  EVAL Check(CFA_Less(context.prev_sp, f.sp), "sp grows towards the caller");
  IF context.prev_pc # NIL THEN
    FOR i := FIRST(local) TO LAST(local) DO
      IF CFA_LessOrEqual(context.prev_sp, local[i]) AND CFA_Less(local[i], f.sp) THEN context.found[i] := TRUE END;
    END;
  END;

 (* RTUnwind starts in itself then proceeds to caller: its pc lies
    in this procedure (or in Rec, if this one was inlined there), and the
    frame after it lies above this procedure's locals.  Only that upper
    bound is checked: "sp" may be a frame pointer (x86, ARM64),
    with the frame's locals on either side of it. *)
  proc := NIL;
  RTProcedureSRC.FromPC(f.pc - 1, proc, file, name);

  (* The conditions here might be a bit off. If they fail, they can probably be relaxed. *)

  EVAL Check(CFA_Greater(f.sp, walkVisitLocal), "CFA above trace function");
  EVAL Check(context.n < 2 OR CFA_Greater(f.sp, context.walkLocal), "CFA usually above caller (2)");
  EVAL Check(context.n < 1 OR CFA_Greater(f.sp, context.walkLocal), "CFA usually above caller (1)");
  EVAL Check(f.pc # NIL, "f.pc # NIL");

  EVAL Check(context.n # 0 OR proc = LOOPHOLE(Walk, ADDRESS), "RTUnwind pc 0 is Walk");
  EVAL Check(context.n = 0 OR context.n > Depth OR proc = LOOPHOLE(Rec, ADDRESS), "RTUnwind pc 1..Depth is Rec");
  EVAL Check(context.n = 0 OR context.n > (Depth + 1) OR proc = LOOPHOLE(Rec, ADDRESS), "RTUnwind pc 1..Depth+1 is Rec");

  context.prev_pc := f.pc;
  context.prev_sp := f.sp;

  INC(context.n);
  RETURN ReasonCode_None;
END Walk_Visit;

PROCEDURE Walk()=
  VAR context := WalkContext{};
  BEGIN
    context.walkLocal := ADR(context);(* a local of this frame *)
    FOR i := FIRST(context.found) TO LAST(context.found) DO context.found[i] := FALSE END;

    IF debug THEN
      PutText("\nlocal[0]:"); PutAddr(local[0]);
      PutText("\nlocal[1]:"); PutAddr(local[1]);
      PutText("\nlocal[2]:"); PutAddr(local[2]);
      PutText("\nlocal[3]:"); PutAddr(local[3]);
      PutText("\nlocal[4]:"); PutAddr(local[4]);
      PutText("\n");
      Flush();
    END;

    IF Present() THEN
      EVAL Backtrace(Walk_Visit, ADR(context));

      IF NOT Check(context.n > Depth, "at least Depth frames") THEN
        PutText("n:");
        PutInt(context.n);
        PutText(" Depth:");
        PutInt(Depth);
        PutText("\n");
        Flush();
      END;
      FOR i := FIRST(context.found) TO LAST(context.found) DO
        EVAL Check(context.found[i], "each local lies in a frame");
      END;
    END;
  END Walk;

VAR repeat := FALSE;

BEGIN
  Init();
  debug := RTParams.IsPresent("debug");

  REPEAT
    IF debug THEN
      PutText("RTUnwind.Backtrace(context)\n");
      Flush();
    END;

    IF Present() THEN
      Backtrace();
    END;

    IF debug THEN
      PutText("Walk:");
      PutAddr(LOOPHOLE(Walk, ADDRESS));
      PutText(" Rec:");
      PutAddr(LOOPHOLE(Rec, ADDRESS));
      PutText(" RTUnwind.Backtrace:");
      PutAddr(LOOPHOLE(Backtrace, ADDRESS));
      PutText("\n");
      Flush();
    END;

    depth := 0;
    Rec(depth, ADR(local), Depth, LOOPHOLE(Walk, ADDRESS));

    repeat := (failures # 0 AND NOT debug);
    debug := TRUE;
    IF repeat THEN
      PutText("\n\n--- again verbose upon failure ---\n\n");
      Flush();
    END;
  UNTIL NOT repeat;
 
  IF failures = 0 THEN
    IO.Put("ok\n");
  END;

END Main.
