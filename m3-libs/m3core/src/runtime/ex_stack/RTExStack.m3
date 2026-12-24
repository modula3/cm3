(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

UNSAFE MODULE RTExStack EXPORTS RTException, RTExceptionInternal;

IMPORT RT0, RTOS, RTIO, RTStack, RTParams, RTThread;
IMPORT RTProcedure, RTProcedureSRC, RTUnwind;
FROM RT0 IMPORT RaiseActivation;
(*
IMPORT Cstring;
*)


VAR
  DEBUG := FALSE;
  dump_enabled := FALSE;

TYPE
  CharArr = REF ARRAY OF CHAR;

(* The unwinder needs to alloc buffers for the context and the cursor.
   Called from the unwinder. *)
PROCEDURE AllocBuf(size : INTEGER) : ADDRESS =
  VAR arr : CharArr;
  BEGIN
    arr := NEW(CharArr,size);
    RETURN ADR(arr[0]);
  END AllocBuf;

(* A raise is a C++ throw of the address of a heap copy of the activation.
   The landing pad cuts the stack back to the handler's frame before the
   catch clause that M3C generates reads the address from the C++
   exception object, which the collector doesn't scan.  So the copy must
   be kept where the collector neither frees nor moves it, and the
   activation's argument, which the copy may hold the only reference to,
   kept alive; the argument word is not a traced field.  The thread's
   raising slot (RTThread.MyRaising), which the collector scans as an
   ambiguous root, does both: it holds the copy's address and the
   activation itself.

   The landing pad stores the copy's address and its argument in the
   handler's frame (Marker.CatchActivation), before any Modula-3 code runs,
   and the frame, scanned as the slot is, keeps both from then on; so the
   slot need only cover the flight from the throw to the landing pad, and a
   later raise, by a FINALLY clause say, may overwrite it.  Each raise has a
   copy of its own, so that later raise does not overwrite the activation
   the FINALLY clause will resume.  A resume throws the copy it is given
   again, as code compiled by a front end that predates CatchActivation
   (#1745) also expects: such code keeps the thrown address in its frame,
   though not the argument. *)

PROCEDURE InFlight (copy: ADDRESS): ADDRESS =
  (* Record the heap copy 'copy' in the raising slot, and return it. *)
  VAR slot := RTThread.MyRaising ();
  BEGIN
    slot.act := LOOPHOLE (copy, UNTRACED REF RaiseActivation)^;
    slot.copy := copy;
    RETURN copy;
  END InFlight;

PROCEDURE Raise (VAR act: RaiseActivation) RAISES ANY =
  VAR copy := NEW (REF RaiseActivation);
  BEGIN
    IF DEBUG THEN
      PutExcept ("RAISE", act);
      PrintStack (act.exception.uid);
    END;
    copy^ := act;
    RTStack.ThrowM3Exc (InFlight (ADR (copy^)));
    (* ThrowM3Exc never returns; this is an unreachable safety net. *)
    InvokeBackstop (act, raises := FALSE);
  END Raise;

PROCEDURE ResumeRaise (VAR a: RaiseActivation) RAISES ANY =
  BEGIN
    IF DEBUG THEN
      PutExcept ("RERAISE", a);
      PrintStack (a.exception.uid);
    END;
    (* Re-throw via native C++ so the unwinder dispatches to the correct
       enclosing TRY/EXCEPT or TRY/FINALLY handler.  'a' is the heap copy a
       landing pad caught (Raise), which its handler's frame holds. *)
    RTStack.ThrowM3Exc (InFlight (ADR (a)));
    (* ThrowM3Exc never returns; this is an unreachable safety net. *)
    InvokeBackstop (a, raises := FALSE);
  END ResumeRaise;


(*----------------------------------------------------------- diagnostics ---*)

(*
VAR NoName := ARRAY [0..15] OF CHAR {'s','t','a','t','i','c',' ',
                                     'p','r','o','c','e','d','u','r','e'};
*)

PROCEDURE DumpStack () =
  BEGIN
    (* As under ex_frame, the stack dump is a diagnostic aid, off unless
       @M3stackdump or @M3debugex is given. *)
    IF NOT DEBUG AND NOT dump_enabled THEN RETURN END;
    PrintStack(0);
  END DumpStack;

PROCEDURE PrintStack (uid : INTEGER) =
  CONST CallInstructionSize = 8; (* was 4 - should be gotten from Target *)
  VAR
    here, f: RTStack.Frame;
    config := RTStack.ResolveConfig (StackWalkConfig);
    first := TRUE;

  PROCEDURE VisitUnwind (VAR frame: RTUnwind.Frame):BOOLEAN=
  BEGIN
    RETURN PrintStackInner (frame.pc, frame. sp);
  END VisitUnwind;

  PROCEDURE PrintStackInner (pc, sp: ADDRESS):BOOLEAN=
  VAR name: RTProcedureSRC.Name := NIL;
  BEGIN
    IF first THEN
      first := FALSE;
      RETURN TRUE;
    END;

    WHILE pc # NIL DO

      IF uid # 0 THEN
      (* fixme - scan and print the dwarf eh scopes found by the unwinder
        IF f.lsda # NIL THEN
        END; *)
      END;

      (* print the procedure's frame *)
      (* This is only approximate. The pc will be the one after the call that
         results in the chain leading to crash (which prints this trace).
         And call instructions can vary in size. *)
      RTIO.PutAddr (pc - CallInstructionSize, 10);
      RTIO.PutText ("  ");
      RTIO.PutAddr (sp, 10);

      (* Unwind/RTUnwind provide no names, and RTStack does not in practise either.
      * Names come from RTProcedureSRC.
      *)
      IF config = RTStack.ConfigType.Stack THEN
        name := RTStack.ProcName (f);
      END;

      RTIO.PutText ("  [");
      IF (name # NIL)
        (* not sure why they were checking for "static procedure" probably
           an artifact of an old architecture/os *)
        (* AND Cstring.memcmp (name, ADR(NoName), NUMBER(NoName)) # 0 *) THEN
        RTIO.PutString (name);
      ELSE
        (* The walker has no name for it (unwind_walker/ never does). *)
        PutProcName (pc);
      END;
      RTIO.PutText ("]\n");

      IF config = RTStack.ConfigType.Stack THEN
        (* try the previous frame *)
        RTStack.PreviousFrame (f, f);
        pc := f.pc;
        sp := f.sp;
      ELSE (* Yield to unwinder, which will call us back again. *)
        RETURN TRUE;
      END;
    END;
    RETURN FALSE;
  END PrintStackInner;

  BEGIN
    IF config = RTStack.ConfigType.None THEN
      (* Raising needs no stack walker (a raise is a C++ throw); only this
         dump does, and this target has none. *)
      RTIO.PutText ("(no stack dump: this target has no stack walker)\n");
      RTIO.Flush ();
      RETURN;
    END;

    RTOS.LockHeap (); (* disable thread switching... (you wish!) *)

    RTIO.PutText ("------------------------- STACK DUMP ---------------------------\n");
    RTIO.PutText ("----PC----      ----SP----      --------Procedure--------\n");

    IF config = RTStack.ConfigType.Stack THEN
      first := FALSE;
      RTStack.CurrentFrame (here);
      RTStack.PreviousFrame (here, f); (* skip self *)
      EVAL PrintStackInner (f.pc, f.sp);
    ELSE
      RTUnwind.Backtrace (VisitUnwind);
    END;

    RTIO.PutText ("----------------------------------------------------------------\n");
    RTIO.Flush ();

    RTOS.UnlockHeap (); (* re-enable thread switching *)

  END PrintStack;

PROCEDURE PutProcName (pc: ADDRESS) =
  (* Print the Modula-3 procedure "pc" lies in, from the runtime's procedure
     tables, as RTAllocStats and RTHeapStats name theirs; nothing if it lies
     in none.  "pc" is a return address, so look a byte before it: a call
     that does not return may be its procedure's last instruction.  FromPC
     gives the nearest procedure below "pc", however far, so a pc further
     than MaxProcSize beyond it (RTProcedure's own bound), such as one in a
     C library, gets no name.  C code just after a Modula-3 procedure may
     still get its name; the offset shows how far. *)
  CONST MaxProcSize = 20000;
  VAR proc: RTProcedure.Proc;  file, name, cp: RTProcedureSRC.Name;
  BEGIN
    RTProcedureSRC.FromPC (pc - 1, proc, file, name);
    IF (proc = NIL) OR (name = NIL) OR (pc - proc > MaxProcSize) THEN
      RETURN;
    END;
    RTIO.PutString (name);
    RTIO.PutText (" + ");
    RTIO.PutHex (pc - proc);
    IF (file # NIL) THEN
      (* only the file's name, without its directories *)
      cp := file;
      WHILE LOOPHOLE (cp, UNTRACED REF CHAR)^ # '\000' DO
        WITH c = LOOPHOLE (cp, UNTRACED REF CHAR)^ DO
          IF (c = '/') OR (c = '\\') THEN file := cp + 1 END;
        END;
        INC (cp);
      END;
      RTIO.PutText (" in ");
      RTIO.PutString (file);
    END;
  END PutProcName;

PROCEDURE PutExcept (tag: TEXT;  READONLY a: RaiseActivation) =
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
    RTIO.PutText ("   info0: ");    RTIO.PutAddr (a.info0);
    RTIO.PutText ("   info1: ");    RTIO.PutAddr (a.info1);
    IF (a.un_except # NIL) THEN
      RTIO.PutText ("\n  unhandled: ");
      RTIO.PutText (" ");             RTIO.PutString (a.un_except.name);
      RTIO.PutText ("  arg=");        RTIO.PutAddr (a.un_arg);
    END;
    RTIO.PutText ("\n");
  END PutExcept;

BEGIN
  DEBUG := RTParams.IsPresent ("debugex");
  dump_enabled := RTParams.IsPresent ("stackdump");
  RTStack.InstallTerminateHandler ();
END RTExStack.
