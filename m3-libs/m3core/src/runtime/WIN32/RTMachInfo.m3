(* Copyright 1996-2000, Critical Mass, Inc.   All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

UNSAFE MODULE RTMachInfo;

IMPORT RTIO, RTLinker, RTProcedure, RTProcedureSRC;
IMPORT RTStack, WinBase, WinDef;

TYPE
  PrintLine = RECORD
    pc   : ADDRESS             := NIL;
    fp   : ADDRESS             := NIL;
    proc : RTProcedure.Proc    := NIL;
    file : RTProcedureSRC.Name := NIL;
    name : RTProcedureSRC.Name := NIL;
    startIP : ADDRESS := NIL;
    endIP : ADDRESS := NIL;
  END;

VAR dumping := FALSE;

PROCEDURE DumpStack (context: ADDRESS) =
  VAR
    cur: RTStack.Frame;
    pc: ADDRESS := NIL;
    fp: ADDRESS := NIL;
    n_found   : CARDINAL := 0;
    z: PrintLine;
    arbitrary_limit := 99;
    first := TRUE;
  BEGIN
    IF dumping OR NOT RTStack.Has_walker () THEN RETURN; END;
    dumping := TRUE;

    (* scan and print frames *)

    RTStack.FrameFromContext (cur, context);
    IF context = NIL AND cur.pc # NIL THEN RTStack.PreviousFrame (cur, cur) END;

    WHILE n_found < arbitrary_limit DO
      pc := cur.pc;
      fp := cur.sp;
      z.pc := pc;
      z.fp := fp;
      z.startIP := cur.startIP;
      z.endIP := cur.endIP;

      RTProcedureSRC.FromPC (pc - 1, z.proc, z.file, z.name);

      IF first THEN
        first := FALSE;
        RTIO.PutText ("Stack trace:\r\n");
        RTIO.PutText ("   FP         PC      Procedure\r\n");
        RTIO.PutText ("---------  ---------  -------------------------------\r\n");
        RTIO.Flush ();
      END;

      DumpFrame (z);
      RTIO.Flush ();

      IF WinBase.IsBadCodePtr (LOOPHOLE (pc - 1, WinDef.FARPROC)) # 0 THEN
        (* ouch.  Bail out *)
        EXIT;
      END;

      IF WinBase.IsBadReadPtr (cur.sp, 2 * BYTESIZE (INTEGER)) # 0 THEN EXIT; END;
      RTStack.PreviousFrame (cur, cur);
      IF cur.sp = NIL OR cur.pc = NIL OR cur.sp < fp THEN EXIT; END;
      INC (n_found);

      IF (z.proc = LOOPHOLE (RTLinker.RunMainBody, ADDRESS)) OR
         (z.proc = LOOPHOLE (RTLinker.InitRuntime, ADDRESS)) THEN
        EXIT; (* exit after reporting this frame *)
      END;
    END;

    IF n_found = arbitrary_limit THEN
      RTIO.PutText (".........  .........  ... more frames ...\r\n");
      RTIO.Flush ();
    END;

    dumping := FALSE;
  END DumpStack;

PROCEDURE DumpFrame (z: PrintLine) =
  VAR offset := 0;
  BEGIN
    (* We usually have start of non-leaf from Windows pdata, see if Modula-3 start matches.
    * If not, Modula-3 is some other adjacent function, reject it.
    * startIP = NIL for leaf functions and on 32bit x86. *)
    IF z.startIP # NIL AND z.proc # z.startIP THEN
      z.name := NIL;
      z.file := NIL;
    END;
    IF z.startIP # NIL THEN
      offset := LOOPHOLE (z.pc, INTEGER) - LOOPHOLE (z.startIP, INTEGER);
    ELSIF z.proc # NIL THEN
      offset := LOOPHOLE (z.pc, INTEGER) - LOOPHOLE (z.proc, INTEGER);
    END;
    RTIO.PutAddr (z.fp, 9);  RTIO.PutText ("  ");
    RTIO.PutAddr (z.pc, 9);  RTIO.PutText ("  ");
    IF (0 <= offset) AND (offset < 8192) THEN
      IF (z.name # NIL) THEN
        RTIO.PutString (z.name);
        IF (offset # 0) THEN
          RTIO.PutText (" + ");
          RTIO.PutHex  (offset);
          IF (offset > 4096) THEN RTIO.PutText ("(!)"); END;
        END;
      (* TODO: module + offset *)
      ELSIF z.startIP # NIL THEN
        RTIO.PutAddr (z.startIP, 9);
        IF (offset # 0) THEN
          RTIO.PutText (" + ");
          RTIO.PutHex  (offset);
          IF z.pc >= z.endIP AND offset > 4096 THEN RTIO.PutText ("(!)"); END;
        END;
      END;
      IF z.name # NIL AND z.file # NIL THEN
        RTIO.PutText (" in ");
        RTIO.PutString (z.file);
      END;
    ELSE
      RTIO.PutText ("<???>");
    END;
    RTIO.PutText ("\r\n");
  END DumpFrame;

(**********
PROCEDURE DumpStack (pc, xfp: ADDRESS) =
  VAR fp: Frame := xfp;  cnt := 0;
  BEGIN
    IF dumping THEN RETURN; END;
    dumping := TRUE;
    RTIO.PutText ("Stack trace:\r\n");
    RTIO.PutText ("   FP         PC      Procedure\r\n");
    RTIO.PutText ("---------  ---------\r\n");
    WHILE DumpFrame (pc, fp) DO
      INC (cnt);
      IF (cnt >= 25) THEN
        RTIO.PutText ("... and then some more ...\r\n");
        EXIT;
      END;
      pc := fp.saved_pc;
      IF WinBase.IsBadReadPtr (fp.saved_fp, BYTESIZE (fp^)) # 0 THEN EXIT; END;
      IF (fp.saved_fp <= fp) OR (fp + 2000 < fp.saved_fp) THEN EXIT; END;
      fp := fp.saved_fp;
    END;
    RTIO.Flush ();
    dumping := FALSE;
  END DumpStack;

PROCEDURE DumpFrame (pc, fp: ADDRESS): BOOLEAN =
  VAR
    proc: RTProcedure.Proc;
    file, name: RTProcedureSRC.Name;
    offset: INTEGER;
  BEGIN
    RTIO.PutAddr (fp, 9);  RTIO.PutText ("  ");
    RTIO.PutAddr (pc, 9);  RTIO.PutText ("  ");
    RTProcedureSRC.FromPC (pc, proc, file, name);
    offset := LOOPHOLE (pc, INTEGER) - LOOPHOLE (proc, INTEGER);
    IF (0 <= offset) AND (offset < 2048) THEN
      IF (name # NIL) THEN
        RTIO.PutString (name);
        IF (offset # 0) THEN
          RTIO.PutText (" + ");
          RTIO.PutHex  (offset);
        END;
      END;
      IF (file # NIL) THEN
        RTIO.PutText (" in ");
        RTIO.PutString (file);
      END;
    ELSE
      RTIO.PutText ("<???>");
    END;
    RTIO.PutText ("\r\n");
    RTIO.Flush ();
    RETURN (proc # LOOPHOLE (RTLinker.RunProgram, ADDRESS));
  END DumpFrame;
*********)

BEGIN
END RTMachInfo.
