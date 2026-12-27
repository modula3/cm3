(* Test m3core RTUnwind, thin layer over Unwind, thin layer over libgcc _Unwind_Backtrace.
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior or caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC, RTUnwind;
FROM UnwindTest IMPORT Init, Rec;

CONST Depth = 4;
VAR
  debug := FALSE;
  depth := 0;
  local: ARRAY [0 .. Depth] OF ADDRESS; (* a local in each frame of Rec *)
  failures := 0;

PROCEDURE Check(ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF RTUnwind.Present() AND NOT ok THEN INC(failures); IO.Put("FAIL: " & what & "\n") END;
  END Check;

PROCEDURE Walk()=
  VAR
    n := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
    prev_sp: ADDRESS := NIL;
    (* a local of this frame *)
    mine := ADR(mine);
    proc: ADDRESS;  file, name: RTProcedureSRC.Name;

  PROCEDURE Visit(VAR f: RTUnwind.Frame):BOOLEAN=
  BEGIN

    IF debug THEN
      RTIO.PutText("n:"); RTIO.PutInt(n);
      RTIO.PutText(" walk:"); RTIO.PutAddr(LOOPHOLE(Walk, ADDRESS));
      RTIO.PutText(" mine:"); RTIO.PutAddr(ADR(mine));
      RTIO.PutText(" pc:"); RTIO.PutAddr(f.pc);
      RTIO.PutText(" sp:"); RTIO.PutAddr(f.sp);
      RTIO.PutText(" startIP:"); RTIO.PutAddr(f.startIP);
      RTIO.PutText(" endIP:"); RTIO.PutAddr(f.endIP);
      RTIO.PutText("\n");
      RTIO.Flush();
    END;

    IF f.pc = NIL OR n >= 100 THEN RETURN FALSE; END;
    <*ASSERT f.sp # NIL*>

    IF n > 0 THEN
      Check(prev_sp < f.sp, "sp grows towards the caller");
      FOR i := FIRST(local) TO LAST(local) DO
        IF prev_sp <= local[i] AND local[i] < f.sp THEN found[i] := TRUE END;
      END;
    END;

    proc := NIL;
    IF f.pc # NIL THEN RTProcedureSRC.FromPC(f.pc - 1, proc, file, name) END;
    IF n = 0 THEN
      Check(proc = LOOPHOLE(Walk, ADDRESS), "Backtrace gives its caller's frame(pc)");
    ELSIF n <= Depth THEN
      Check(proc = LOOPHOLE(Rec, ADDRESS), "Backtrace gives its caller's frame(pc)");
    END;
    Check(n = 0 OR mine < f.sp, "Backtrace gives its caller's frame(sp)");

    prev_sp := f.sp;
    INC(n);
    RETURN TRUE;(* keep walking *)
  END Visit;

  BEGIN
    FOR i := FIRST(found) TO LAST(found) DO found[i] := FALSE END;
    IF debug THEN
      RTIO.PutText("\nlocal[0]:"); RTIO.PutAddr(local[0]);
      RTIO.PutText("\nlocal[1]:"); RTIO.PutAddr(local[1]);
      RTIO.PutText("\nlocal[2]:"); RTIO.PutAddr(local[2]);
      RTIO.PutText("\nlocal[3]:"); RTIO.PutAddr(local[3]);
      RTIO.PutText("\nlocal[4]:"); RTIO.PutAddr(local[4]);
      RTIO.PutText("\n");
    END;

    IF RTUnwind.Present() THEN
      RTUnwind.Backtrace(Visit);
    END;

    Check(n > Depth, "at least Depth frames");
    FOR i := FIRST(found) TO LAST(found) DO
      Check(found[i], "each local lies in a frame");
    END;
  END Walk;

VAR repeat := FALSE;

BEGIN
  Init();
  debug := RTParams.IsPresent("debug");

  REPEAT
    IF debug THEN
      RTIO.PutText("RTUnwind.Backtrace(frame)\n");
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
