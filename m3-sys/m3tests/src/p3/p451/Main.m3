(* Test m3core RTUnwind, thin layer over Unwind, thin layer over libgcc _Unwind_Backtrace.
* This is based on p429 test of RTStack.
*
* RTStack + _Unwind_Backtrace do not combine well.
* They both want to own the looping, leading either to quadratic behavior caching.
* RTUnwind cedes control to _Unwind_Backtrace, performing without cache.
*)
UNSAFE MODULE Main;
IMPORT Compiler, IO, RTIO, RTParams, RTProcedureSRC, RTUnwind;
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

PROCEDURE Check(ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF RTUnwind.Present() AND NOT ok THEN INC(failures); IO.Put("FAIL: " & what & "\n") END;
  END Check;

PROCEDURE Walk():INTEGER=
  VAR
    n := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
    prev_sp: ADDRESS := NIL;
    (* a local of this frame *)
    mine := NoOpt(ADR(mine));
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
    Check(n > 0 OR proc = LOOPHOLE(Walk, ADDRESS), "Backtrace gives its caller's frame(pc)");
    Check(n = 0 OR n > Depth-4 OR proc = LOOPHOLE(Rec, ADDRESS), "Backtrace gives its caller's frame(pc)");
    Check(n = 0 OR ADR(mine) < f.sp, "Backtrace gives its caller's frame(sp)");

    prev_sp := f.sp;
    INC(n);
    RETURN TRUE;(* keep walking *)
  END Visit;

  BEGIN
    TRY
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
      RETURN NoOpt(NIL);
    FINALLY
      Finally(Compiler.ThisLine());
    END;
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
      RTIO.PutText("RTUnwind.Backtrace(frame)\n");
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
