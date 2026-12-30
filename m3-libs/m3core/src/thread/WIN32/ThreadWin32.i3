(* Copyright (C) 1994, Digital Equipment Corporation               *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT for a full description.                  *)
(*                                                                 *)
(* Portions Copyright 1996-2000, Critical Mass, Inc.               *)
(* See file COPYRIGHT-CMASS for details.                           *)

UNSAFE INTERFACE ThreadWin32;

FROM ThreadF IMPORT State;
FROM ThreadContext IMPORT PCONTEXT;
FROM WinBase IMPORT PCRITICAL_SECTION, CRITICAL_SECTION;
FROM WinNT IMPORT BOOL, HANDLE, UINT32;
FROM WinBaseTypes IMPORT const_UINT32;

(*---------------------------------------------------------------------------*)

(* locks (aka critical section aka mutex) *)

(* static locks *)
(* implementing variables in C greatly increase debuggability (symbols work) *)

<*EXTERNAL ThreadWin32__activeLock*> VAR activeLock: CRITICAL_SECTION;
    (* Global lock for list of active threads *)
    (* It is illegal to touch *any* traced references while
       holding activeLock because it is needed by SuspendOthers
       which is called by the collector's page fault handler. *)

<*EXTERNAL ThreadWin32__slotLock*> VAR slotLock: CRITICAL_SECTION;
    (* Global lock for thread slot table that maps untraced to traced *)

<*EXTERNAL ThreadWin32__initLock*> VAR initLock: CRITICAL_SECTION;
    (* Global lock for initializing locks *)

<*EXTERNAL ThreadWin32__joinLock*> VAR joinLock: CRITICAL_SECTION;
    (* The lock of every T's join Condition, which therefore needs
       no lock of its own, and no cleanup *)

(*------------------------------------------------------ ShowThread hooks ---*)

<*EXTERNAL ThreadWin32__perfLock*> VAR perfLock: CRITICAL_SECTION;

(*------------------------------------------------------------- collector ---*)
(* synchronization for the allocator and collector *)

<*EXTERNAL ThreadWin32__heapLock*> VAR heapLock: CRITICAL_SECTION;

<*EXTERNAL ThreadWin32__heapWaitMutexLock*> VAR heapWaitMutexLock: CRITICAL_SECTION;
<*EXTERNAL ThreadWin32__heapWaitConditionLock*> VAR heapWaitConditionLock: CRITICAL_SECTION;
    (* The locks of HeapWaitMutex and HeapWaitCondition, which WaitHeap
       uses with the heap lock held, so they are never initialised lazily *)

(*---------------------------------------------------------------------------*)

<*EXTERNAL "ThreadWin32__ProcessLive"*>
PROCEDURE ProcessLive(top: ADDRESS; p: PROCEDURE(start, limit: ADDRESS));

<*EXTERNAL "ThreadWin32__ProcessStopped"*>
PROCEDURE ProcessStopped(stackStart, stackEnd: ADDRESS; context: PCONTEXT;
                         p: PROCEDURE(start, limit: ADDRESS));

<*EXTERNAL ThreadWin32__StackPointerFromContext*>
PROCEDURE StackPointerFromContext(context: PCONTEXT): ADDRESS;

<*EXTERNAL ThreadWin32__NewContext*>
PROCEDURE NewContext(): ADDRESS;

<*EXTERNAL ThreadWin32__GetContext*>
PROCEDURE GetContext(thread: HANDLE; context: PCONTEXT): BOOL;
(* GetThreadContext of a suspended thread, for the collector: its integer
   registers and stack pointer.  Returns 0 on failure. *)

<*EXTERNAL ThreadWin32__ContextIsCurrent*>
PROCEDURE ContextIsCurrent(context: PCONTEXT): BOOL;
(* Whether the registers that GetContext returned are the thread's current
   ones.  A 32-bit thread under WOW64 stopped in WOW64's 64-bit code gets
   registers saved earlier: resume it and try again (#1742). *)

<*EXTERNAL ThreadWin32__DeleteContext*>
PROCEDURE DeleteContext(VAR a: PCONTEXT);

(*---------------------------------------------------------------------------*)

<*EXTERNAL ThreadWin32__GetStackBounds*>
PROCEDURE GetStackBounds(VAR start: ADDRESS; VAR end: ADDRESS);

<*EXTERNAL ThreadWin32__GdiFlushIfGUI*>
PROCEDURE GdiFlushIfGUI();
(* Flush the calling thread's GDI batch if it is a GUI thread (one that has
   used GDI or USER).  GdiFlush itself would make any thread a GUI thread,
   and a GUI thread is much slower to exit. *)

<*EXTERNAL ThreadWin32__NewCriticalSection*>
PROCEDURE NewCriticalSection(): PCRITICAL_SECTION;

<*EXTERNAL ThreadWin32__DelCriticalSection*>
PROCEDURE DelCriticalSection(VAR a:PCRITICAL_SECTION);

<*EXTERNAL ThreadWin32__TLS_OUT_OF_INDEXES*> VAR TLS_OUT_OF_INDEXES: const_UINT32;
<*EXTERNAL ThreadWin32__WAIT_OBJECT_0*> VAR WAIT_OBJECT_0: const_UINT32;
<*EXTERNAL ThreadWin32__WAIT_TIMEOUT*> VAR WAIT_TIMEOUT: const_UINT32;
<*EXTERNAL ThreadWin32__CREATE_SUSPENDED*> VAR CREATE_SUSPENDED: const_UINT32;
<*EXTERNAL ThreadWin32__DUPLICATE_SAME_ACCESS*> VAR DUPLICATE_SAME_ACCESS: const_UINT32;
<*EXTERNAL ThreadWin32__INFINITE*> VAR INFINITE: const_UINT32;

TYPE Activation <: ADDRESS; (* untraced thread stated stored in thread local *)

<*EXTERNAL ThreadWin32__SetActivation*> PROCEDURE SetActivation(act: Activation);
<*EXTERNAL ThreadWin32__GetActivation*> PROCEDURE GetActivation():Activation;
<*EXTERNAL ThreadWin32__threadIndex*> VAR threadIndex: UINT32;
<*EXTERNAL ThreadWin32__HasThreadLocal*>VAR HasThreadLocal: BOOLEAN;

(*----------------------------------------------------- for SchedulerPosix --*)

PROCEDURE PerfChanged (s: State);
PROCEDURE PerfRunning ();
VAR perfOn: BOOLEAN := FALSE;		 (* LL = perfLock *)

PROCEDURE XTestAlert (self: Activation): BOOLEAN;

END ThreadWin32.
