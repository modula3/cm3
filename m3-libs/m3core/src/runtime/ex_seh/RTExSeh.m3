(* Copyright (C) 2026, the Critical Mass Modula-3 contributors.       *)
(* See the file COPYRIGHT for a full description.                     *)

(* ex_seh's raise and filters: see RTExSeh.i3, and M3C's start_try and
   end_try for the code that calls them. *)

UNSAFE MODULE RTExSeh EXPORTS RTException, RTExSeh;

IMPORT RT0, RTIO, RTOS, RTParams, RTStack, RTProcedure, RTProcedureSRC;
IMPORT RuntimeError, RTWinExc, WinBase, WinBaseTypes, WinNT;

TYPE
  Act = UNTRACED REF RT0.RaiseActivation;
  ExceptionList = UNTRACED REF (*ARRAY OF*) RT0.ExceptionUID;

VAR
  DEBUG := FALSE;
  dump_enabled := FALSE;
  m3c_faults := FALSE;  (* @M3sehfaults: M3C's filters take hardware faults *)

(*----------------------------------------------------------------- raise ---*)

PROCEDURE Raise (VAR act: RT0.RaiseActivation) RAISES ANY =
  VAR arg := ADR (act);
  BEGIN
    IF DEBUG THEN
      PutExcept ("RAISE", act);
      RTIO.Flush ();
      DumpStack ();
    END;
    (* Continuable: if nothing takes it, RTSignal's unhandled-exception
       filter continues it, and RaiseException returns.  (Under a debugger
       the debugger has the second chance instead.)  The activation stays
       in this frame while the filters copy it. *)
    WinBase.RaiseException (RTWinExc.M3Code, 0, 1,
                            LOOPHOLE (ADR (arg), WinBaseTypes.PUINT32));
    (* Nothing handled it: by 2.3.7 the RAISE itself is the error.  Invoke
       the backstop here, as RTExFrame.Raise does, with the stack intact and
       before any FINALLY or LOCK clause runs. *)
    InvokeBackstop (act, raises := FALSE);
  END Raise;

PROCEDURE ResumeRaise (VAR a: RT0.RaiseActivation) RAISES ANY =
  BEGIN
    (* the end of a TRY FINALLY lowered as a handler: raise it again *)
    IF DEBUG THEN PutExcept ("RERAISE", a); RTIO.Flush () END;
    Raise (a);
  END ResumeRaise;

(*--------------------------------------------------------------- filters ---*)

PROCEDURE Listed (uid: RT0.ExceptionUID;  ex: ExceptionList): BOOLEAN =
  BEGIN
    WHILE (ex^ # 0) DO
      IF (ex^ = uid) THEN RETURN TRUE END;
      INC (ex, ADRSIZE (ex^));
    END;
    RETURN FALSE;
  END Listed;

(* The Modula-3 activation of exception record r, if it is a Modula-3
   raise's, or NIL. *)
PROCEDURE M3Act (r: WinNT.PEXCEPTION_RECORD): Act =
  BEGIN
    IF (r.ExceptionCode = RTWinExc.M3Code) AND (r.NumberParameters >= 1) THEN
      RETURN LOOPHOLE (r.ExceptionInformation[0], Act);
    END;
    RETURN NIL;
  END M3Act;

PROCEDURE Except (info, handles, act: ADDRESS): INTEGER =
  VAR
    xp := LOOPHOLE (info, WinNT.PEXCEPTION_POINTERS);
    r  := xp.ExceptionRecord;
    a  := M3Act (r);
    ex := LOOPHOLE (handles, ExceptionList);
    faults := TRUE;
    err: RT0.ExceptionPtr;
  BEGIN
    IF (handles = LOOPHOLE (M3CAny, ADDRESS)) THEN
      ex := NIL;  faults := m3c_faults;
    END;
    IF (r.ExceptionFlags MOD 16_8 >= 16_2) THEN
      (* EXCEPTION_UNWINDING, EXCEPTION_EXIT_UNWIND: not a search *)
      RETURN ContinueSearch;
    END;
    IF (a # NIL) THEN
      IF (ex = NIL) OR Listed (a.exception.uid, ex) THEN
        IF DEBUG THEN PutExcept ("HANDLER", a^); RTIO.Flush () END;
        LOOPHOLE (act, Act)^ := a^;
        RETURN ExecuteHandler;
      END;
      RETURN ContinueSearch;
    END;
    IF NOT faults THEN RETURN ContinueSearch END;
    (* a hardware fault, taken only by RuntimeError.E or ELSE *)
    FOR i := FIRST (RTWinExc.SysErrs) TO LAST (RTWinExc.SysErrs) - 1 DO
      IF (RTWinExc.SysErrs[i].err = r.ExceptionCode) THEN
        err := RuntimeError.Self ();
        IF (ex # NIL) AND NOT Listed (err.uid, ex) THEN
          RETURN ContinueSearch;
        END;
        WITH z = LOOPHOLE (act, Act)^ DO
          z := RT0.RaiseActivation {
                 exception := err,
                 arg       := LOOPHOLE (ORD (RTWinExc.SysErrs[i].rte), ADDRESS),
                 module    := NIL,
                 line      := 0,
                 pc        := r.ExceptionAddress,
                 info0     := NIL,
                 info1     := NIL,
                 un_except := NIL,
                 un_arg    := NIL };
          IF DEBUG THEN PutExcept ("FAULT", z); RTIO.Flush () END;
        END;
        RETURN ExecuteHandler;
      END;
    END;
    RETURN ContinueSearch;
  END Except;

PROCEDURE Raises (info, raises, act: ADDRESS): INTEGER =
  VAR
    xp := LOOPHOLE (info, WinNT.PEXCEPTION_POINTERS);
    r  := xp.ExceptionRecord;
    a  := M3Act (r);
    ex := LOOPHOLE (raises, ExceptionList);
  BEGIN
    IF (r.ExceptionFlags MOD 16_8 >= 16_2) OR (a = NIL) THEN
      RETURN ContinueSearch;
    END;
    IF (a.exception.implicit # 0) THEN RETURN ContinueSearch END;
    IF (ex # NIL) AND Listed (a.exception.uid, ex) THEN
      RETURN ContinueSearch;
    END;
    LOOPHOLE (act, Act)^ := a^;
    RETURN ExecuteHandler;
  END Raises;

PROCEDURE Blocked (act: ADDRESS) RAISES ANY =
  BEGIN
    InvokeBackstop (LOOPHOLE (act, Act)^, raises := TRUE);
  END Blocked;

(*----------------------------------------------------------- diagnostics ---*)

TYPE CharArr = REF ARRAY OF CHAR;

PROCEDURE AllocBuf (size: INTEGER): ADDRESS =
  VAR arr: CharArr;
  BEGIN
    arr := NEW (CharArr, size);
    RETURN ADR (arr[0]);
  END AllocBuf;

PROCEDURE DumpStack () =
  CONST CallInstructionSize = 1;  (* a return address less one is in the call *)
  VAR here, f: RTStack.Frame;
  BEGIN
    IF NOT DEBUG AND NOT dump_enabled THEN RETURN END;
    IF NOT RTStack.Has_walker () THEN
      RTIO.PutText ("(no stack dump: this target has no stack walker)\n");
      RTIO.Flush ();
      RETURN;
    END;
    RTOS.LockHeap ();
    RTIO.PutText ("------------------------- STACK DUMP ---------------------------\n");
    RTIO.PutText ("----PC----      ----SP----      --------Procedure--------\n");
    RTStack.CurrentFrame (here);
    RTStack.PreviousFrame (here, f); (* skip self *)
    WHILE (f.pc # NIL) DO
      RTIO.PutAddr (f.pc - CallInstructionSize, 10);
      RTIO.PutText ("  ");
      RTIO.PutAddr (f.sp, 10);
      RTIO.PutText ("  [");
      PutProcName (f.pc);
      RTIO.PutText ("]\n");
      RTStack.PreviousFrame (f, f);
    END;
    RTIO.PutText ("----------------------------------------------------------------\n");
    RTIO.Flush ();
    RTOS.UnlockHeap ();
  END DumpStack;

PROCEDURE PutProcName (pc: ADDRESS) =
  (* As RTExStack.PutProcName: the Modula-3 procedure "pc" lies in, from
     the runtime's procedure tables, if any. *)
  CONST MaxProcSize = 20000;
  VAR proc: RTProcedure.Proc;  file, name: RTProcedureSRC.Name;
  BEGIN
    RTProcedureSRC.FromPC (pc - 1, proc, file, name);
    IF (proc = NIL) OR (name = NIL) OR (pc - proc > MaxProcSize) THEN
      RETURN;
    END;
    RTIO.PutString (name);
    RTIO.PutText (" + ");
    RTIO.PutHex (pc - proc);
  END PutProcName;

PROCEDURE PutExcept (tag: TEXT;  READONLY a: RT0.RaiseActivation) =
  BEGIN
    RTIO.PutText ("---> ");   RTIO.PutText (tag);
    RTIO.PutText (":  en=");  RTIO.PutAddr (a.exception);
    RTIO.PutText (" uid=");   RTIO.PutHex (a.exception.uid);
    RTIO.Flush ();
    RTIO.PutText (" ");       RTIO.PutString (a.exception.name);
    RTIO.PutText ("  arg=");  RTIO.PutAddr (a.arg);
    RTIO.PutText ("\n  module: ");  RTIO.PutAddr (a.module);
    IF (a.module # NIL) AND (a.module.file # NIL) THEN
      RTIO.PutText ("  ");          RTIO.PutString (a.module.file);
    END;
    RTIO.PutText ("\n  line: ");    RTIO.PutInt (a.line);
    RTIO.PutText ("   pc: ");       RTIO.PutAddr (a.pc);
    IF (a.un_except # NIL) THEN
      RTIO.PutText ("\n  unhandled: ");
      RTIO.PutString (a.un_except.name);
      RTIO.PutText ("  arg=");      RTIO.PutAddr (a.un_arg);
    END;
    RTIO.PutText ("\n");
  END PutExcept;

BEGIN
  <*ASSERT BYTESIZE (RT0.RaiseActivation) = ActWords * BYTESIZE (ADDRESS) *>
  DEBUG := RTParams.IsPresent ("debugex");
  dump_enabled := RTParams.IsPresent ("stackdump");
  m3c_faults := RTParams.IsPresent ("sehfaults");
END RTExSeh.
