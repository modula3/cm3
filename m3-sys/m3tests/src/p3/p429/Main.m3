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

  PROCEDURE WalkInternal1 (f: RTStack.Frame) =

    VAR
      n := 0;  found: ARRAY [0 .. Depth] OF BOOLEAN;
      pc, sp: ADDRESS;

    BEGIN
      FOR i := FIRST (found) TO LAST (found) DO found[i] := FALSE END;

      IF debug THEN
        RTIO.PutText("\nlocal[0]:"); RTIO.PutAddr(local[0]);
        RTIO.PutText("\nlocal[1]:"); RTIO.PutAddr(local[1]);
        RTIO.PutText("\nlocal[2]:"); RTIO.PutAddr(local[2]);
        RTIO.PutText("\nlocal[3]:"); RTIO.PutAddr(local[3]);
        RTIO.PutText("\nlocal[4]:"); RTIO.PutAddr(local[4]);
        RTIO.PutText("\n");
      END;

      WHILE RTStack.pc (f) # NIL AND n < 100 DO

        IF debug THEN
          RTIO.PutText("pc:"); RTIO.PutAddr(RTStack.pc (f));
          RTIO.PutText(" sp:"); RTIO.PutAddr(RTStack.sp (f));
          RTIO.PutText(" startIP:"); RTIO.PutAddr(RTStack.startIP (f));
          RTIO.PutText(" endIP:"); RTIO.PutAddr(RTStack.endIP (f));
          RTIO.PutText("\n");
          RTIO.Flush();
        END;

        IF RTStack.startIP (f) # NIL THEN
          Check (RTStack.startIP (f) <= RTStack.pc (f) - 1 AND RTStack.pc (f) - 1 < RTStack.endIP (f),
                 "pc in its procedure");
        END;
        pc := RTStack.pc (f);
        sp := RTStack.sp (f);
        RTStack.PreviousFrame (f);
        IF RTStack.pc (f) # NIL THEN
          Check (sp < RTStack.sp (f), "sp grows towards the caller");
          FOR i := FIRST (local) TO LAST (local) DO
            IF sp <= local[i] AND local[i] < RTStack.sp (f) THEN found[i] := TRUE END;
          END;
        END;
        INC (n);
      END;
      Check (n > Depth, "at least Depth frames");
      FOR i := FIRST (found) TO LAST (found) DO
        Check (found[i], "each local lies in a frame");
      END;
    END WalkInternal1;

  PROCEDURE WalkInternal2 (f: RTStack.Frame) =
    VAR
      pc, sp: ADDRESS;
      mine := 0;  (* a local of this frame *)
      proc: ADDRESS;  file, name: RTProcedureSRC.Name;
    BEGIN
      (* CurrentFrame gives the frame of its caller, not its own: its pc lies
         in Walk (or in Rec, if this one was inlined there), and the
         frame after it lies above this procedure's locals.  Only that upper
         bound is checked: "sp" may be a frame pointer (I386_NT, and ARM64_NT
         in UnwindTest's fast mode), with the frame's locals on either side
         of it. *)
      pc := RTStack.pc (f);
      sp := RTStack.sp (f);
      RTStack.PreviousFrame (f);
      proc := NIL;
      IF pc # NIL THEN RTProcedureSRC.FromPC (pc - 1, proc, file, name) END;
      Check (proc = LOOPHOLE (Walk, ADDRESS) OR proc = LOOPHOLE (Rec, ADDRESS),
             "CurrentFrame gives its caller's frame (pc)");
      Check (pc # NIL AND RTStack.pc (f) # NIL AND ADR (mine) < sp,
             "CurrentFrame gives its caller's frame (sp)");

    END WalkInternal2;

  PROCEDURE WalkInternal3 (f: RTStack.Frame) =
    BEGIN
      RTStack.PreviousFrame (f);
    END WalkInternal3;

  BEGIN
    IF NOT RTStack.Has_walker () THEN RETURN END;
    RTStack.CallWithCurrentFrame (WalkInternal1);
    RTStack.CallWithCurrentFrame (WalkInternal2);
    RTStack.CallWithCurrentFrame (WalkInternal3); (* avoid tail call on previous line *)
  END Walk;

PROCEDURE Rec (VAR n: INTEGER) =
  VAR here := n;
  BEGIN
    local[n] := ADR (here);
    INC (here);
    IF here = Depth+1 THEN Walk () ELSE Rec (here) END;
  END Rec;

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

  IF failures = 0 THEN IO.Put ("ok\n") END;
END Main.
