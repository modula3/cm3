(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

UNSAFE MODULE RTExStack_PrintStack;

(* code moved from RTExStack for testability (it works with ex_frame also). *)

IMPORT RTOS, RTIO, RTStack;
IMPORT RTProcedure, RTProcedureSRC;
(*
IMPORT Cstring;
*)

(*----------------------------------------------------------- diagnostics ---*)

(*
VAR NoName := ARRAY [0..15] OF CHAR {'s','t','a','t','i','c',' ',
                                     'p','r','o','c','e','d','u','r','e'};
*)

PROCEDURE PrintStack (uid : INTEGER) =
  CONST CallInstructionSize = 8; (* was 4 - should be gotten from Target *)
  VAR
    here, f: RTStack.Frame;
    name: RTProcedureSRC.Name;
  BEGIN
    IF NOT RTStack.Has_walker () THEN
      (* Raising needs no stack walker (a raise is a C++ throw); only this
         dump does, and this target has none. *)
      RTIO.PutText ("(no stack dump: this target has no stack walker)\n");
      RTIO.Flush ();
      RETURN;
    END;
    RTOS.LockHeap (); (* disable thread switching... (you wish!) *)

    RTIO.PutText ("------------------------- STACK DUMP ---------------------------\n");
    RTIO.PutText ("----PC----      ----SP----      --------Procedure--------\n");

    RTStack.CurrentFrame (here);
    RTStack.PreviousFrame (here, f); (* skip self *)

    WHILE (f.pc # NIL) DO

      IF uid # 0 THEN
      (* fixme - scan and print the dwarf eh scopes found by the unwinder
        IF f.lsda # NIL THEN
        END; *)
      END;

      (* print the procedure's frame *)
      (* This is only approximate. The pc will be the one after the call that
         results in the chain leading to crash (which prints this trace).
         And call instructions can vary in size. *)
      RTIO.PutAddr (f.pc - CallInstructionSize, 10);
      RTIO.PutText ("  ");
      RTIO.PutAddr (f.sp, 10);

      name := RTStack.ProcName (f);
      RTIO.PutText ("  [");
      IF (name # NIL)
        (* not sure why they were checking for "static procedure" probably
           an artifact of an old architecture/os *)
        (* AND Cstring.memcmp (name, ADR(NoName), NUMBER(NoName)) # 0 *) THEN
        RTIO.PutString (name);
      ELSE
        (* The walker has no name for it (unwind_walker/ never does). *)
        PutProcName (f.pc);
      END;
      RTIO.PutText ("]\n");

      (* try the previous frame *)
      RTStack.PreviousFrame (f, f);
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

BEGIN
END RTExStack_PrintStack.
