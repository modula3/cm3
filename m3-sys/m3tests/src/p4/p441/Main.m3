(* Test m3core RTUnwind, layer over over libgcc _Unwind_Backtrace (and in near
* future, otherwise on Darwin and NT).
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior or caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC, RTUnwind;
FROM UnwindTest IMPORT Init, Rec;
FROM RTStack IMPORT Frame;
FROM RTUnwind IMPORT CFA_Less, CFA_LessOrEqual, CFA_Greater,
  Context, Present, ReasonCode, NoReason, NormalStop, IP, IPInfo, IPForFunctionLookup,
  CFA, RegionStart, RegionEnd;
FROM RTIO IMPORT PutAddr, PutInt, PutText, Flush;

CONST Depth = 4;
VAR
  debug := RTParams.IsPresent("debug");
  depth := 0;
  local := ARRAY [0 .. Depth] OF ADDRESS{NIL, ..}; (* a local in each frame of Rec *)
  failures := 0;

PROCEDURE Backtrace()=
VAR index := 0;

PROCEDURE Visit(registerContext: Context):ReasonCode=
VAR info := FALSE;
    pc2 := IPInfo(registerContext, info);
    pcFun := IPForFunctionLookup(registerContext);
    f := Frame{pc := IP(registerContext),
               sp := CFA(registerContext), (* canonical frame address *)
               startIP := RegionStart(registerContext),
               endIP := RegionEnd(registerContext)};
BEGIN
  <* ASSERT NOT info *>
  <* ASSERT f.pc = pc2 *>
  <* ASSERT f.pc = NIL OR (f.pc - 1) = pcFun *>
  IF debug THEN
    PutInt(index);
    PutText(":");
    PutText("pc:"); PutAddr(f.pc);
    PutText("pcFun:"); PutAddr(pcFun);
    PutText(" sp:"); PutAddr(f.sp);
    PutText(" start:"); PutAddr(f.startIP);
    PutText(" end:"); PutAddr(f.endIP);
    PutText("\n");
    Flush();
  END;
  INC(index);
  RETURN NoReason;
END Visit;

BEGIN
  RTUnwind.Backtrace(Visit);<*NOWARN*>(*passing closure to external*)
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
VAR walkLocal := ADR(walkLocal); (* a local of this frame *)
    n := 0;
    found := ARRAY [0 .. Depth] OF BOOLEAN{FALSE, ..};
    prev := Frame{};

PROCEDURE Visit(registerContext: Context):ReasonCode=
VAR walkVisitLocal := ADR(walkVisitLocal); (* a local of this frame *)
    proc: ADDRESS := NIL;
    file: RTProcedureSRC.Name := NIL;
    name: RTProcedureSRC.Name := NIL;
    info := FALSE;
    pc2 := IPInfo(registerContext, info);
    pcFun := IPForFunctionLookup(registerContext);
    f := Frame{pc := IP(registerContext),
               sp := CFA(registerContext), (* canonical frame address *)
               startIP := RegionStart(registerContext),
               endIP := RegionEnd(registerContext)};
BEGIN

  IF f.pc = NIL OR n >= 100 THEN RETURN NormalStop END;

  (* For testing purposes (we have no signal handling tests.) *)
  <* ASSERT NOT info *>
  <* ASSERT f.pc = pc2 *>
  <* ASSERT (f.pc - 1) = pcFun *>

  IF debug THEN
    PutText("n:"); PutInt(n);
    PutText(" walkLocal:"); PutAddr(walkLocal);
    PutText(" walkVisitLocal:"); PutAddr(walkVisitLocal);
    PutText(" pc:"); PutAddr(f.pc);
    PutText(" pcFun:"); PutAddr(pcFun);
    PutText(" sp:"); PutAddr(f.sp);
    PutText(" startIP:"); PutAddr(f.startIP);
    PutText(" endIP:"); PutAddr(f.endIP);
    PutText("\n");
    Flush();
  END;

  IF prev.pc # NIL THEN
    EVAL Check(CFA_Less(prev.sp, f.sp), "sp grows towards the caller");
    FOR i := FIRST(local) TO LAST(local) DO
      IF CFA_LessOrEqual(prev.sp, local[i]) AND CFA_Less(local[i], f.sp) THEN found[i] := TRUE END;
    END;
  END;

 (* RTUnwind starts in itself then proceeds to caller: its pc lies
    in this procedure (or in Rec, if this one was inlined there), and the
    frame after it lies above this procedure's locals.  Only that upper
    bound is checked: "sp" may be a frame pointer (x86, ARM64),
    with the frame's locals on either side of it. *)
  proc := NIL;
  RTProcedureSRC.FromPC(pcFun, proc, file, name);

  (* The conditions here might be a bit off. If they fail, they can probably be relaxed. *)

  IF NOT Check(CFA_Greater(f.sp, walkVisitLocal), "CFA above trace function") THEN
    PutAddr(f.sp); PutText(" "); PutAddr(walkVisitLocal); PutText("\n");
  END;
  IF NOT Check(n < 2 OR CFA_Greater(f.sp, walkLocal), "CFA usually above caller (2)") THEN
    PutInt(n); PutText(" "); PutAddr(f.sp); PutText(" "); PutAddr(walkLocal); PutText("\n");
  END;
  IF NOT Check(n < 1 OR CFA_Greater(f.sp, walkLocal), "CFA usually above caller (1)") THEN
    PutInt(n); PutText(" "); PutAddr(f.sp); PutText(" "); PutAddr(walkLocal); PutText("\n");
  END;
  IF NOT Check(f.pc # NIL, "f.pc # NIL") THEN
    PutAddr(f.pc); PutText("\n");
  END;

  IF NOT Check(n # 0 OR proc = LOOPHOLE(Walk, ADDRESS), "RTUnwind pc 0 is Walk") THEN
    PutInt(n); PutText(" "); PutAddr(proc); PutText(" "); PutAddr(LOOPHOLE(Walk, ADDRESS)); PutText("\n");
  END;
  IF NOT Check(n = 0 OR n > Depth OR proc = LOOPHOLE(Rec, ADDRESS), "RTUnwind pc 1..Depth is Rec") THEN
    PutInt(n); PutText(" "); PutAddr(proc); PutText(" "); PutAddr(LOOPHOLE(Rec, ADDRESS)); PutText("\n");
  END;
  IF NOT Check(n = 0 OR n > (Depth + 1) OR proc = LOOPHOLE(Rec, ADDRESS), "RTUnwind pc 1..Depth+1 is Rec") THEN
    PutInt(n); PutText(" "); PutAddr(proc); PutText(" "); PutAddr(LOOPHOLE(Rec, ADDRESS)); PutText("\n");
  END;

  Flush();
  prev := f;
  INC(n);
  RETURN NoReason;
END Visit;

  BEGIN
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
      RTUnwind.Backtrace(Visit);<*NOWARN*>(*passing closure to external*)

      IF NOT Check(n > Depth, "at least Depth frames") THEN
        PutText("n:");
        PutInt(n);
        PutText(" Depth:");
        PutInt(Depth);
        PutText("\n");
        Flush();
      END;
      FOR i := FIRST(found) TO LAST(found) DO
        EVAL Check(found[i], "each local lies in a frame");
      END;
    END;
  END Walk;

VAR repeat := FALSE;

BEGIN
  Init();

  REPEAT
    IF debug THEN
      PutText("RTUnwind.Backtrace\n");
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
