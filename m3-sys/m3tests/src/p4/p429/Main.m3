UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC, RTStack, UnwindTest;

CONST Depth = 4;
VAR
  debug := FALSE;
  depth := 0;
  local: ARRAY [0 .. Depth] OF ADDRESS;  (* a local in each frame of Rec *)
  failures := 0;

PROCEDURE Check (ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF NOT ok THEN INC (failures); IO.Put ("FAIL: " & what & "\n") END;
  END Check;

PROCEDURE Walk () =
  VAR
    f, g: RTStack.Frame;  n, m := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
    mine := 0;  (* a local of this frame *)
    proc: ADDRESS;  file, name: RTProcedureSRC.Name;
  BEGIN
    IF NOT RTStack.Has_walker () THEN RETURN END;
    FOR i := FIRST (found) TO LAST (found) DO found[i] := FALSE END;
    RTStack.CurrentFrame (f);

    IF debug THEN
      RTIO.PutText("\nlocal[0]:"); RTIO.PutAddr(local[0]);
      RTIO.PutText("\nlocal[1]:"); RTIO.PutAddr(local[1]);
      RTIO.PutText("\nlocal[2]:"); RTIO.PutAddr(local[2]);
      RTIO.PutText("\nlocal[3]:"); RTIO.PutAddr(local[3]);
      RTIO.PutText("\nlocal[4]:"); RTIO.PutAddr(local[4]);
      RTIO.PutText("\n");
    END;

    WHILE f.pc # NIL AND n < 100 DO

    IF debug THEN
      RTIO.PutText("f.pc:"); RTIO.PutAddr(f.pc);
      RTIO.PutText(" f.sp:"); RTIO.PutAddr(f.sp);
      RTIO.PutText(" f.startIP:"); RTIO.PutAddr(f.startIP);
      RTIO.PutText(" f.endIP:"); RTIO.PutAddr(f.endIP);
      RTIO.PutText("\n");
      RTIO.Flush();
    END;

      IF f.startIP # NIL THEN
        Check (f.startIP <= f.pc - 1 AND f.pc - 1 < f.endIP,
               "pc in its procedure");
      END;
      RTStack.PreviousFrame (f, g);

      IF debug THEN
        RTIO.PutText(" g.sp:"); RTIO.PutAddr(g.sp);
        RTIO.PutText(" g.pc:"); RTIO.PutAddr(g.pc);
        RTIO.PutText("\n");
        RTIO.Flush();
      END;

      IF g.pc # NIL THEN
        Check (f.sp < g.sp, "sp grows towards the caller");
        FOR i := FIRST (local) TO LAST (local) DO
          IF f.sp <= local[i] AND local[i] < g.sp THEN found[i] := TRUE END;
        END;
      END;
      f := g;  INC (n);
    END;
    Check (n > Depth, "at least Depth frames");
    FOR i := FIRST (found) TO LAST (found) DO
      Check (found[i], "each local lies in a frame");
    END;

    (* CurrentFrame gives the frame of its caller, not its own: its pc lies
       in this procedure (or in Rec, if this one was inlined there), and the
       frame after it lies above this procedure's locals.  Only that upper
       bound is checked: "sp" may be a frame pointer (I386_NT, and ARM64_NT
       in UnwindTest's fast mode), with the frame's locals on either side
       of it. *)
    RTStack.CurrentFrame (f);
    RTStack.PreviousFrame (f, g);
    proc := NIL;
    IF f.pc # NIL THEN RTProcedureSRC.FromPC (f.pc - 1, proc, file, name) END;
    Check (proc = LOOPHOLE (Walk, ADDRESS) OR proc = LOOPHOLE (Rec, ADDRESS),
           "CurrentFrame gives its caller's frame (pc)");
    Check (f.pc # NIL AND g.pc # NIL AND ADR (mine) < g.sp,
           "CurrentFrame gives its caller's frame (sp)");

    (* Stepping in place, as RTException's stack dump does, ends after as
       many frames as stepping into another variable. *)
    RTStack.CurrentFrame (f);
    WHILE f.pc # NIL AND m < 1000 DO
      RTStack.PreviousFrame (f, f);  INC (m);
    END;
    Check (m = n, "PreviousFrame (f, f) steps as PreviousFrame (f, g) does");
  END Walk;

PROCEDURE Rec (VAR n: INTEGER) =
  VAR here := n;
  BEGIN
    local[n] := ADR (here);
    INC (here);
    IF here = Depth+1 THEN Walk () ELSE Rec (here) END;
  END Rec;

VAR f: RTStack.Frame;

BEGIN
  debug := RTParams.IsPresent ("unwind-debug") OR RTParams.IsPresent ("debug");

  UnwindTest.Init();
  UnwindTest.StackBounds (debug);

  (* Test fast and full. *)

  FOR mode := 0 TO 1 DO
    IF debug THEN
      RTIO.PutText ("mode:");
      RTIO.PutInt (mode);
      RTIO.PutText ("\n");
    END;
    UnwindTest.set_mode(mode);
    UnwindTest.eh_show_backtrace(debug);
    UnwindTest.eh_DumpStack(debug);
    depth := 0;
    Rec (depth);
    UnwindTest.show_backtrace (debug);
    UnwindTest.unwind_null_function_entry (debug);
  END;

  UnwindTest.FrameFromContext (f, debug);

  IF failures = 0 THEN IO.Put ("ok\n") END;
END Main.
