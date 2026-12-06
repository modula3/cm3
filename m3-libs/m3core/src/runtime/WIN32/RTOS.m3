(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(* Last modified on Tue Nov 29 14:41:33 PST 1994 by kalsow     *)
(*      modified on Mon Feb 15 16:17:00 PST 1993 by mjordan    *)

UNSAFE MODULE RTOS;

IMPORT RTMachInfo, RTSignal, RTThread;
IMPORT WinBase, WinCon, WinDef, Cstdlib;

(*--------------------------------------------------- process termination ---*)

PROCEDURE Exit (n: INTEGER) =
  BEGIN
    (* ExitProcess is buggy under Cygwin.
     * https://cygwin.com/pipermail/cygwin/2022-January/250489.html
     *
     * ExitProcess also does not flush stdout, at least with static C runtime.
     * https://github.com/modula3/cm3/pull/1583
     *)
    Cstdlib.exit (n);
  END Exit;

PROCEDURE Crash () =
  CONST Magic = 1 * ADRSIZE (INTEGER);  (* == offset of "fp" in this frame *)
  VAR fp: ADDRESS := ADR (fp) + Magic;  (* == my frame pointer *)
  BEGIN
    IF WinBase.IsDebuggerPresent () # 0 THEN
      WinBase.DebugBreak ();
    END;
    (* Dump the stack before suspending the other threads: DumpStack's
       first call allocates RTProcedure's tables, and a thread that has
       stopped the others must not call malloc (RTHeapRep.worldStoppedBy;
       a stopped thread may hold the C heap's lock), so the dump after
       SuspendOthers aborted with a second runtime error.  The dump walks
       only this thread's frames, so it needs nothing stopped. *)
    RTMachInfo.DumpStack (LOOPHOLE (Crash, ADDRESS), fp);
    RTThread.SuspendOthers ();
    RTSignal.RestoreHandlers (); (* so we really do crash... *)
    Exit (-1);
  END Crash;

(*********************
PROCEDURE Crash () =
  VAR ptr := LOOPHOLE(-99, UNTRACED REF INTEGER);
  BEGIN
    RTThread.SuspendOthers ();
    ptr^ := 99; (* try to get to the debugger... *)
    Exit (-1);
  END Crash;
*********************)

(*------------------------------------------------------------- allocator ---*)

(******
PROCEDURE GetMemory (size: INTEGER): ADDRESS =
  (* Return the address of "size" bytes of unused storage *)
  BEGIN
    RETURN WinBase.VirtualAlloc (NIL, size, WinNT.MEM_COMMIT,
                                 WinNT.PAGE_READWRITE);
  END GetMemory;
******)

(******
PROCEDURE GetMemory (size: INTEGER): ADDRESS =
  (* Return the address of "size" bytes of unused storage *)
  BEGIN
    RETURN LOOPHOLE(WinBase.LocalAlloc(WinBase.LMEM_FIXED, size), ADDRESS);
  END GetMemory;
******)

(******
VAR
  reserved_mem  : BOOLEAN := FALSE;
  next_reserved : ADDRESS := NIL;
  page_size     : INTEGER := 8192;
  page_mask     : INTEGER := 8191;
******)

(******
PROCEDURE GetMemory (size: INTEGER): ADDRESS =
  (* Return the address of "size" bytes of unused storage *)
  VAR mem: ADDRESS;
  BEGIN
    IF NOT reserved_mem THEN InitMemory (); END;

    size := Word.And (size + page_size - 1, page_mask);

    IF next_reserved # NIL THEN
      (* try getting some memory from our reserved chunk *)
      mem := WinBase.VirtualAlloc (next_reserved, size, WinNT.MEM_COMMIT,
                                   WinNT.PAGE_READWRITE);
      IF (mem # NIL) THEN
        next_reserved := mem + size;
        RETURN mem;
      END;
      next_reserved := NIL; (* give up on the reserved space *)
    END;

    (* our reserved address space is broken or all used up... *)
    RETURN WinBase.VirtualAlloc (NIL, size, WinNT.MEM_COMMIT,
                                 WinNT.PAGE_READWRITE);
  END GetMemory;
******)

(******
PROCEDURE InitMemory () =
  CONST Reserve = 64 * 1024 * 1024; (* 64MByte *)
  VAR info: WinBase.SYSTEM_INFO;
  BEGIN
    reserved_mem := TRUE;

    (* try to reserve a large contiguous chunk of memory *)
    next_reserved := WinBase.VirtualAlloc (NIL, Reserve,
                       WinNT.MEM_RESERVE, WinNT.PAGE_NOACCESS);

    (* grab the system's page size *)
    WinBase.GetSystemInfo (ADR (info));
    page_size := info.dwPageSize;
    page_mask := Word.Not (page_size - 1);
    (* ASSERT page_size = 2^k for some k *)
  END InitMemory;
******)

(*------------------------------------------------------------------- I/O ---*)

VAR
  stderr : WinDef.HANDLE;
  (* Perhaps we should explicitly open CONERR$ et al,
     in case of redirection by parent? *)

PROCEDURE Write (a: ADDRESS;  n: INTEGER) =
  VAR nWritten: INTEGER;
  BEGIN
    IF stderr = NIL THEN
      EVAL WinCon.AllocConsole(); (* make sure we've got one! *)
      stderr := WinBase.GetStdHandle(WinBase.STD_ERROR_HANDLE);
    END;
    EVAL WinBase.WriteFile(stderr, a, n, ADR(nWritten), NIL);
  END Write;

BEGIN
END RTOS.
