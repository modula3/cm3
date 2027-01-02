(* Copyright (C) 1994, Digital Equipment Corporation               *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT for a full description.                  *)
(*                                                                 *)
(* Portions Copyright 1996-2000, Critical Mass, Inc.               *)
(* See file COPYRIGHT-CMASS for details.                           *)

UNSAFE MODULE ThreadWin32 EXPORTS
Thread, ThreadF, Scheduler, RTThread, RTOS, RTHooks, ThreadWin32;

IMPORT AtomicWindowsCriticalSectionPointer, AtomicInteger, AtomicOrder, Cstdlib, RTError, RTParams, FloatMode, RuntimeError;
IMPORT MutexRep, RTHeapRep, RTCollectorSRC, RTIO, WinBase, WinBaseTypes;
IMPORT ThreadEvent, RTPerfTool, RTProcess, ThreadDebug;
FROM Compiler IMPORT ThisFile, ThisLine;
FROM WinNT IMPORT DWORD, HANDLE, SIZE_T;
FROM WinBase IMPORT CRITICAL_SECTION, PCRITICAL_SECTION;
FROM WinBase IMPORT CloseHandle, CreateEvent, CreateThread,
    DeleteCriticalSection, DuplicateHandle, EnterCriticalSection, GetCurrentProcess, GetCurrentThread,
    GetCurrentThreadId, GetLastError, InitializeCriticalSection,
    LeaveCriticalSection, ResumeThread, SetEvent, SetThreadStackGuarantee,
    Sleep, SuspendThread, TlsAlloc, TlsGetValue, TlsSetValue,
    WaitForMultipleObjects, WaitForSingleObject;
FROM ThreadContext IMPORT PCONTEXT;

(*----------------------------------------- Exceptions, types and globals ---*)

VAR default_stack: DWORD := 8192;

(* Stack kept for reporting a stack overflow, as in RTSignal. *)
CONST OverflowStack = 64 * 1024;

PROCEDURE CriticalSectionInit(r: REFANY;
                              VAR cs: CriticalSection;
                              cleanup:PROCEDURE(r: REFANY)):PCRITICAL_SECTION=
VAR lock: PCRITICAL_SECTION := AtomicWindowsCriticalSectionPointer.Load(cs.p, AtomicOrder.Acquire);
    lock2: PCRITICAL_SECTION;
BEGIN
  IF lock # NIL THEN RETURN lock; END;
  lock := LOOPHOLE(Cstdlib.calloc(1, BYTESIZE(CRITICAL_SECTION)), PCRITICAL_SECTION);
  IF lock = NIL THEN
    lock2 := AtomicWindowsCriticalSectionPointer.Load(cs.p, AtomicOrder.Acquire);
    IF lock2 # NIL THEN (* Another thread won the race. *)
      RETURN lock2;
    END;
  RuntimeError.Raise (RuntimeError.T.OutOfMemory);
  END;
  InitializeCriticalSection(lock);
  EnterCriticalSection(ADR(initLock));
  lock2 := AtomicWindowsCriticalSectionPointer.Load(cs.p, AtomicOrder.Acquire);
  IF lock2 # NIL THEN (* Another thread won the race. *)
    (* Another thread won the race. *)
    LeaveCriticalSection(ADR(initLock));
    DeleteCriticalSection(lock);
    Cstdlib.free(lock);
    RETURN lock2;
  END;
  (* This thread won the race. *)
  TRY
    RTHeapRep.RegisterFinalCleanup (r, cleanup);
    AtomicWindowsCriticalSectionPointer.Store(cs.p, lock, AtomicOrder.Release);
    lock := NIL;
  FINALLY
    LeaveCriticalSection(ADR(initLock));
    IF lock # NIL THEN DeleteCriticalSection(lock) END;
    Cstdlib.free(lock);
  END;
  RETURN lock;
END CriticalSectionInit;

PROCEDURE CriticalSectionEnter(r: REFANY; VAR cs: CriticalSection; cleanup:PROCEDURE(r: REFANY)):PCRITICAL_SECTION=
VAR threadId := GetCurrentThreadId();
    lock := CriticalSectionInit(r, cs, cleanup);
BEGIN
  IF AtomicInteger.Load(cs.holder, AtomicOrder.Relaxed) = threadId THEN
    Die(ThisLine(), "attempt to lock mutex already locked by self");
  END;
  EnterCriticalSection(lock);
  AtomicInteger.Store(cs.holder, threadId, AtomicOrder.Relaxed);
  RETURN lock;
END CriticalSectionEnter;

PROCEDURE CriticalSectionLeave(VAR cs: CriticalSection)=
VAR threadId := GetCurrentThreadId();
    holder := AtomicInteger.Load(cs.holder, AtomicOrder.Relaxed);
BEGIN
  IF holder # threadId THEN
    IF holder = 0 THEN Die(ThisLine(), "attempt to release an unlocked mutex");
    ELSE Die(ThisLine(), "attempt to release a mutex held by another thread"); END;
  END;
  AtomicInteger.Store(cs.holder, 0, AtomicOrder.Relaxed);
  LeaveCriticalSection(AtomicWindowsCriticalSectionPointer.Load(cs.p, AtomicOrder.Release));
END CriticalSectionLeave;

PROCEDURE CriticalSectionDel(VAR cs: CriticalSection)=
VAR p := AtomicWindowsCriticalSectionPointer.Load(cs.p, AtomicOrder.Acquire);
BEGIN
  AtomicWindowsCriticalSectionPointer.Store(cs.p, NIL, AtomicOrder.Release);
  IF p # NIL THEN
    DeleteCriticalSection(p);
    Cstdlib.free(p);
  END;
END CriticalSectionDel;

(* Mutex can be moved, therefore contains no interior pointers. *)
REVEAL
  Mutex = MutexRep.Public BRANDED "MUTEX Win32-1.0" OBJECT
      lock: CriticalSection;
    OVERRIDES
      acquire := LockMutex;
      release := UnlockMutex;
    END;

  Condition = BRANDED "Thread.Condition Win32-2.0" OBJECT
  (* The threads waiting on the condition, in FIFO order, each parked on
   * its own wait event, as in ThreadPThread.  Signal dequeues the first
   * and sets its event; Broadcast dequeues them all. *)
      lock: CriticalSection;
      waiters: Activation := NIL; (* LL = condition.lock; tail of the queue *)
    END;

  T = MUTEX BRANDED "Thread.T Win32-1.0" OBJECT
      act: Activation := NIL;       (* LL = slotLock; live (untraced) thread data,
                                       NIL once the thread is unslotted (see
                                       FreeActivation) *)
      closure: Closure := NIL;      (* our work and its result *)
      result: REFANY := NIL;        (* our work and its result *)
      join: Condition := NIL;       (* LL = joinMu; wait here to join; NIL when done *)
      joined := FALSE;              (* LL = joinMu; is anyone waiting yet? *)
    END;

  TYPE ActState = { Starting, Started, Stopping, Stopped };
REVEAL Activation = UNTRACED BRANDED REF RECORD
      frame: ADDRESS := NIL;            (* exception handling support; this field is accessed MANY times
                                         * so perhaps therefore should be first *)
      next, prev: Activation := NIL;    (* LL = activeLock; global doubly-linked, circular list of all active threads *)
      handle: HANDLE := NIL;            (* thread handle in Windows, for SuspendThread,
                                         * GetThreadContext and ResumeThread; closed by
                                         * FreeActivation *)
      stackStart: ADDRESS := NIL;       (* stack bounds for use by GC; the lowest address in a growing-down stack *)
      stackEnd: ADDRESS := NIL;         (* stack bounds for use by GC; just past the highest address in a growing-down stack *)
      slot := 0;                        (* LL = slotLock;  index into global array of active, slotted threads *)
      suspendCount := 0;                (* LL = activeLock *)
      context: PCONTEXT := NIL;         (* registers of suspended thread *)
      stackPointer: ADDRESS := NIL;     (* context->Esp etc. (processor dependent) *)
      alertEvent: HANDLE := NIL;        (* event for blocking during "Wait", "AlertWait", "AlertPause", etc. *)
      waitEvent: HANDLE := NIL;         (* auto-reset; set once each time a Signal or Broadcast
                                         * takes this thread off a condition's queue *)
      waitingOn: PCRITICAL_SECTION := NIL; (* LL = waitingOn; the lock of the condition
                                         * whose queue holds this thread, else NIL *)
      nextWaiter: Activation := NIL;    (* LL = waitingOn; link of the condition's queue,
                                         * a circular list whose origin is its tail
                                         * (the most recently added), as in ThreadPThread *)
      state := ActState.Started;        (* LL = activeMu *)
      heapState: RTHeapRep.ThreadState; (* thread state *)
      floatState: FloatMode.ThreadState; (* thread state *)
      raising: RaisingSlot;             (* RTThread.MyRaising *)
    END;

PROCEDURE SetState (act: Activation;  state: ActState) =
  CONST text = ARRAY ActState OF TEXT
    { "Starting", "Started", "Stopping", "Stopped" };
  BEGIN
    act.state := state;
    IF DEBUG THEN
      RTIO.PutText(text[state]);
      RTIO.PutText(" act=");
      RTIO.PutAddr(act);
      RTIO.PutText("\n");
      RTIO.Flush();
    END;
  END SetState;    

(*----------------------------------------------------------------- Mutex ---*)
(* Note: {Unlock,Lock}Mutex are the routines called directly by
   the compiler.  Acquire and Release are the routines exported through
   the Thread interface *)
         
PROCEDURE Acquire (m: Mutex) =
  BEGIN
    m.acquire ();
  END Acquire;

PROCEDURE Release (m: Mutex) =
  BEGIN
    m.release ();
  END Release;

PROCEDURE CleanMutex (r: REFANY) =
  BEGIN
    CriticalSectionDel(NARROW(r, Mutex).lock);
  END CleanMutex;

PROCEDURE DelHandle(VAR a: HANDLE; line: INTEGER) =
  BEGIN
    IF a # NIL THEN
      IF CloseHandle(a) = 0 THEN Choke(line) END;
      a := NIL;
    END;
  END DelHandle;

PROCEDURE CleanCondition (r: REFANY) =
  BEGIN
    CriticalSectionDel(NARROW(r, Condition).lock);
  END CleanCondition;

PROCEDURE LockMutex (m: Mutex) =
  BEGIN
    IF perfOn THEN PerfChanged(State.locking) END;
    EVAL CriticalSectionEnter(m, m.lock, CleanMutex);
    IF perfOn THEN PerfRunning() END;
  END LockMutex;

PROCEDURE UnlockMutex(m: Mutex) =
  BEGIN
    CriticalSectionLeave(m.lock);
  END UnlockMutex;

(**********
PROCEDURE DumpSlots () =
  VAR me := GetActivation();
  BEGIN
    RTIO.PutText ("me = ");
    RTIO.PutAddr (me);
    RTIO.PutText ("  slot = ");
    RTIO.PutInt  (me.slot);
    RTIO.PutText ("  self = ");
    RTIO.PutAddr (LOOPHOLE (slots[me.slot], ADDRESS));
    RTIO.PutText ("\r\n");
    FOR i := 1 TO n_slotted DO
      RTIO.PutText (" slot = ");
      RTIO.PutInt  (i);
      RTIO.PutText ("  thr = ");
      RTIO.PutAddr (LOOPHOLE (slots[i], ADDRESS));
      RTIO.PutText ("  act = ");
      RTIO.PutAddr (slots[i].act);
      RTIO.PutText ("\r\n");
    END;
  END DumpSlots;
**********)

(*---------------------------------------- Condition variables and Alerts ---*)

PROCEDURE XWait (m: Mutex; c: Condition; self: Activation;
                 alertable: BOOLEAN) RAISES {Alerted} =
  (* LL = m on entry and exit, but not for the duration.
   * The thread joins c's queue and parks on its own wait event (and on
   * its alert event if alertable).  A Signal or Broadcast takes it off the
   * queue and then sets its wait event, once.  So the wait event is never
   * set while the thread is not being woken, and there are no spurious
   * wakeups and no retries.
   * If alertable and the thread is alerted when it wakes, however it was
   * woken, it consumes the alert and raises Alerted (Thread.i3: "if the
   * thread is marked alerted at the time of call or sometime during the
   * wait, lock m and raise Alerted"), as ThreadPThread and SRC's
   * ThreadPosix do.  A signal it was given at the same time is used up.
   *)
  VAR (* If both events are set, WaitForMultipleObjects returns the
       * smaller index, the wait event; the alert is then found by testing
       * the alert event, so either order raises Alerted. *)
      handles := ARRAY [0..1] OF HANDLE {self.waitEvent, self.alertEvent};
      wait: DWORD;
      next, prev, tail: Activation;
      alerted := FALSE;
      lock: PCRITICAL_SECTION := NIL;
  BEGIN
    IF DEBUG THEN ThreadDebug.XWait(m, c, self); END;

    <* ASSERT self.waitEvent # NIL *>
    <* ASSERT self.alertEvent # NIL *>

    lock := CriticalSectionEnter(c, c.lock, CleanCondition);
      <* ASSERT self.waitingOn = NIL *>
      <* ASSERT self.nextWaiter = NIL *>
      self.waitingOn := lock;
      IF c.waiters = NIL THEN
        self.nextWaiter := self;
      ELSE
        tail := c.waiters;
        self.nextWaiter := tail.nextWaiter;
        tail.nextWaiter := self;
      END;
      c.waiters := self;
    LeaveCriticalSection(lock);

    m.release();

    IF perfOn THEN PerfChanged(State.waiting) END;
    wait := WaitForMultipleObjects(1 + ORD(alertable), ADR(handles[0]), 0, INFINITE);
    IF perfOn THEN PerfRunning() END;

    IF wait = WAIT_OBJECT_0 THEN
      (* Signal or Broadcast took us off the queue before setting the event. *)
      <* ASSERT self.waitingOn = NIL *>
      <* ASSERT self.nextWaiter = NIL *>
      IF alertable THEN
        (* Alerted as well?  Consume the alert and raise Alerted. *)
        wait := WaitForSingleObject(self.alertEvent, 0);
        <* ASSERT wait = WAIT_OBJECT_0 OR wait = WAIT_TIMEOUT *>
        alerted := (wait = WAIT_OBJECT_0);
      END;
    ELSE
      <* ASSERT alertable AND wait = (WAIT_OBJECT_0 + 1) *>
      EnterCriticalSection(lock);
      IF self.waitingOn # NIL THEN
        (* Still queued: remove ourselves and raise Alerted. *)
        <* ASSERT self.waitingOn = lock *>
        prev := c.waiters; (* prev # NIL *)
        next := prev.nextWaiter;
        IF next = prev THEN (* Singleton list.  Make it empty. *)
          <* ASSERT next = self *>
          c.waiters := NIL;
        ELSE
          WHILE next # self DO
            prev := next; next := next.nextWaiter;
          END;
          prev.nextWaiter := self.nextWaiter;
          IF c.waiters = self THEN
            c.waiters := prev;
          END;
        END;
        self.nextWaiter := NIL;
        self.waitingOn := NIL;
        LeaveCriticalSection(lock);
      ELSE
        (* A Signal or Broadcast took us off the queue as the alert came.
         * The alert wins: the signal is used up.  Consume the wait event,
         * which the signaller set before it released c.lock, so that it
         * is not left set for our next wait. *)
        <* ASSERT self.nextWaiter = NIL *>
        LeaveCriticalSection(lock);
        wait := WaitForSingleObject(self.waitEvent, 0);
        <* ASSERT wait = WAIT_OBJECT_0 *>
      END;
      alerted := TRUE;
    END;

    m.acquire();

    IF alerted THEN
      RAISE Alerted;
    END;
  END XWait;

PROCEDURE AlertWait (m: Mutex; c: Condition) RAISES {Alerted} =
  (* LL = m *)
  VAR self := GetActivation();
  BEGIN
    IF DEBUG THEN ThreadDebug.AlertWait(m, c); END;
    IF self = NIL THEN Die(ThisLine(), "AlertWait called from non-Modula-3 thread") END;
    XWait(m, c, self, alertable := TRUE);
  END AlertWait;

PROCEDURE Wait (m: Mutex; c: Condition) =
  <* FATAL Alerted *>
  (* LL = m *)
  VAR self := GetActivation();
  BEGIN
    IF DEBUG THEN ThreadDebug.Wait(m, c); END;
    IF self = NIL THEN Die(ThisLine(), "Wait called from non-Modula-3 thread") END;
    XWait(m, c, self, alertable := FALSE);
  END Wait;

PROCEDURE WakeWaiter (t: Activation) =
  (* LL = t.waitingOn; t has just been taken off the queue. *)
  BEGIN
    t.nextWaiter := NIL;
    t.waitingOn := NIL;
    IF SetEvent(t.waitEvent) = 0 THEN Choke(ThisLine()) END;
  END WakeWaiter;

PROCEDURE Signal (c: Condition) =
  VAR t: Activation;
      lock: PCRITICAL_SECTION := NIL;
  BEGIN
    IF DEBUG THEN ThreadDebug.Signal(c); END;

    lock := CriticalSectionEnter(c, c.lock, CleanCondition);
      t := c.waiters;
      IF t # NIL THEN (* There is a waiting thread to wake up. *)
        t := t.nextWaiter; (* Head (first out) of queue. *)
        IF t = c.waiters THEN (* singleton queue, now going empty. *)
          c.waiters := NIL;
        ELSE
          c.waiters.nextWaiter := t.nextWaiter;
        END;
        WakeWaiter(t);
      END;
    LeaveCriticalSection(lock);
  END Signal;

PROCEDURE Broadcast (c: Condition) =
  VAR start, t, next: Activation;
      lock: PCRITICAL_SECTION := NIL;
  BEGIN
    IF DEBUG THEN ThreadDebug.Broadcast(c); END;

    lock := CriticalSectionEnter(c, c.lock, CleanCondition);
      start := c.waiters;
      c.waiters := NIL;
      IF start # NIL THEN
        t := start;
        REPEAT
          next := t.nextWaiter;
          WakeWaiter(t);
          t := next;
        UNTIL t = start;
      END;
    LeaveCriticalSection(lock);
  END Broadcast;

PROCEDURE Alert(t: T) =
  VAR act: Activation;
  BEGIN
    IF DEBUG THEN ThreadDebug.Alert(t); END;
    IF t = NIL THEN Die(ThisLine(), "Alert called from non-Modula-3 thread") END;
    (* slotLock keeps the thread from finishing and freeing its Activation
       while we use it; a finished thread has no Activation to alert. *)
    EnterCriticalSection(ADR(slotLock));
      act := t.act;
      IF act # NIL THEN
        IF SetEvent(act.alertEvent) = 0 THEN Choke(ThisLine()) END;
      END;
    LeaveCriticalSection(ADR(slotLock));
  END Alert;

PROCEDURE XTestAlert(self: Activation): BOOLEAN =
  VAR wait: DWORD := 0;
  BEGIN
    IF self = NIL THEN
      (* Not created by Fork; not alertable *)
      RETURN FALSE
    ELSE
      <* ASSERT self.alertEvent # NIL *>
      wait := WaitForSingleObject(self.alertEvent, 0);
      <* ASSERT wait = WAIT_TIMEOUT OR wait = WAIT_OBJECT_0 *>
      RETURN (wait = WAIT_OBJECT_0);
    END;
  END XTestAlert;

PROCEDURE TestAlert(): BOOLEAN =
  BEGIN
    IF DEBUG THEN ThreadDebug.TestAlert(); END;
    RETURN XTestAlert(GetActivation());
  END TestAlert;

(*------------------------------------------------------------------ Self ---*)

VAR (* LL = slotLock *)
  n_slotted := 0;
  next_slot := 1;
  slots     : REF ARRAY OF T;  (* NOTE: we don't use slots[0]. *)

PROCEDURE Self (): T =
  (* If not the initial thread and not created by Fork, returns NIL *)
  (* LL = 0 *)
  VAR me := GetActivation();
      t: T;
  BEGIN
    IF me = NIL THEN RETURN NIL; END;
    EnterCriticalSection(ADR(slotLock));
      t := slots[me.slot];
      IF t.act # me THEN Die (ThisLine(), "thread with bad slot!"); END;
    LeaveCriticalSection(ADR(slotLock));
    RETURN t;
  END Self;

PROCEDURE AssignSlot (t: T) =
  (* LL = 0, cause we allocate stuff with NEW! *)
  VAR n: CARDINAL := 0;  old_slots, new_slots: REF ARRAY OF T := NIL;
      retry := TRUE;
  BEGIN
    EnterCriticalSection(ADR(slotLock));
      WHILE retry DO
        retry := FALSE;

        (* make sure we have room to register this guy *)
        IF slots = NIL THEN
          LeaveCriticalSection(ADR(slotLock));
            slots := NEW (REF ARRAY OF T, 20);
          EnterCriticalSection(ADR(slotLock));
        END;
        IF n_slotted >= LAST (slots^) THEN
          old_slots := slots;
          n := NUMBER (old_slots^);
          LeaveCriticalSection(ADR(slotLock));
            new_slots := NEW (REF ARRAY OF T, n+n);
          EnterCriticalSection(ADR(slotLock));
          IF old_slots = slots THEN
            (* we won any races that may have occurred. *)
            SUBARRAY (new_slots^, 0, n) := slots^;
            slots := new_slots;
          ELSIF n_slotted < LAST (slots^) THEN
            (* we lost a race while allocating a new slot table,
               and the new table has room for us. *)
          ELSE
            (* ouch, the new table is full too!   Bail out and retry *)
            retry := TRUE;
          END;
        END;
      END;
     
      (* look for an empty slot *)
      WHILE (slots [next_slot] # NIL) DO
        INC (next_slot);
        IF next_slot >= NUMBER (slots^) THEN next_slot := 1; END;
      END;

      INC (n_slotted);
      t.act.slot := next_slot;
      slots [next_slot] := t;

    LeaveCriticalSection(ADR(slotLock));
  END AssignSlot;

PROCEDURE FreeSlot (self: T) =
  (* LL = 0 *)
  BEGIN
    EnterCriticalSection(ADR(slotLock));
      <* ASSERT self.act.slot > 0 *>
      <* ASSERT n_slotted > 0 *>
      DEC(n_slotted);
      WITH z = slots [self.act.slot] DO
        IF z # self THEN Die (ThisLine(), "unslotted thread!"); END;
        z := NIL;
      END;
      self.act.slot := 0;
      self.act := NIL;  (* the T no longer reaches the Activation *)
    LeaveCriticalSection(ADR(slotLock));
  END FreeSlot;

(*------------------------------------------------------------ Fork, Join ---*)

VAR (* LL=activeLock *)
  allThreads: Activation := NIL;  (* global list of active threads *)

PROCEDURE CreateT (act: Activation): T =
  (* LL = 0, because allocating a traced reference may cause
     the allocator to start a collection which will call "SuspendOthers"
     which will try to acquire "activeLock".
     Gives act its context and events, and a slotted T.  If it fails,
     act.slot = 0 and the caller still owns act. *)
  VAR t: T;
  BEGIN
    act.context := NewContext();
    act.alertEvent := CreateEvent(NIL, 0, 0, NIL);
    act.waitEvent := CreateEvent(NIL, 0, 0, NIL);
    IF act.context = NIL OR act.alertEvent = NIL OR act.waitEvent = NIL THEN
      RuntimeError.Raise(RuntimeError.T.SystemError);
    END;
    t := NEW(T, act := act);
    AssignSlot (t);
    RETURN t;
  END CreateT;

(* Ownership of a forked thread's Activation: it has one owner at a time,
   and the collector is never one of them.
   - Fork owns it until the thread is resumed, and frees it if Fork fails.
   - Then the thread owns it.  Other threads reach it only through
     allThreads (LL = activeLock) and, while the thread is slotted, through
     its T (LL = slotLock).  FreeSlot sets the T's act to NIL, and ThreadBase
     unlinks the Activation from allThreads under activeLock; after that
     nothing else can reach it, and ThreadBase frees it, closing its
     events and its thread handle along with it.
   So an Activation on allThreads is alive, and a T, which may outlive its
   thread, never frees the Activation (as a cleanup on the T once did,
   while the thread was still using it: issue #1736).  The T holds no OS
   resource and has no cleanup.  Join waits on the T's join Condition,
   which ThreadBase broadcasts once the closure has returned and the T has
   its result, as in ThreadPThread; so Join can return while the thread is
   still finishing in ThreadBase, which is safe because nothing that the
   thread still uses is reached through the T. *)

PROCEDURE FreeActivation (act: Activation) =
  BEGIN
    <* ASSERT act.slot = 0 *>
    <* ASSERT act.waitingOn = NIL AND act.nextWaiter = NIL *>
    IF act.context # NIL THEN DeleteContext(act.context) END;
    DelHandle(act.alertEvent, ThisLine());
    DelHandle(act.waitEvent, ThisLine());
    DelHandle(act.handle, ThisLine());
    DISPOSE(act);
  END FreeActivation;

<* WINAPI *>
PROCEDURE ThreadBase (param: ADDRESS): DWORD =
  VAR me: Activation := param;
      self: T := NIL;
  BEGIN
    SetActivation (me);
    (* We need to establish this binding before this thread touches any
       traced references.  Otherwise, it may trigger a heap page fault,
       which would call SuspendOthers, which requires an Activation. *)

    IF DEBUG THEN
      RTIO.PutText("threadbase act="); RTIO.PutAddr(me.handle); RTIO.PutText("\n"); RTIO.Flush();
    END;

    GetStackBounds(me.stackStart, me.stackEnd); (* enable GC scanning of this stack *)

    (* Keep stack for the report of a stack overflow (RTSignal). *)
    VAR size: WinBaseTypes.UINT32 := OverflowStack;
    BEGIN
      EVAL SetThreadStackGuarantee (ADR (size));
    END;

    (* add to the list of active threads *)
    <* ASSERT allThreads # NIL *>
    EnterCriticalSection(ADR(activeLock));
      me.next := allThreads;
      me.prev := allThreads.prev;
      allThreads.prev.next := me;
      allThreads.prev := me;
    LeaveCriticalSection(ADR(activeLock));

    (* begin "RunThread" *)

        IF DEBUG THEN ThreadDebug.RunThread(); END;
        IF perfOn THEN PerfChanged(State.alive) END;

        self := slots [me.slot]; (* produce traced references (slots briefly and self) *)

        IF perfOn THEN PerfRunning() END;

        (*** Run the user-level code. ***)
        self.result := self.closure.apply();

        IF perfOn THEN PerfChanged(State.dying) END;

        (* Join: the result is set; wake the joiner, if any. *)
        LOCK joinMu DO
          Broadcast(self.join);
          self.join := NIL;  (* mark me done *)
        END;

        IF perfOn THEN PerfChanged(State.dead) END;

        (* we're dying *)
        RTHeapRep.FlushThreadState(me.heapState);

        IF perfOn THEN PerfDeleted() END;
        FreeSlot(self);  (* note: needs self.act ! *)
        (* Since we're no longer slotted, we cannot touch traced refs. *)

        self := NIL; (* drop traced reference *)

    (* end "RunThread" *)

    (* remove from the list of active threads *)
    <* ASSERT allThreads # NIL *>
    <* ASSERT allThreads # me *>
    EnterCriticalSection(ADR(activeLock));
      me.stackStart := NIL; (* disable GC scanning of my stack *)
      me.stackEnd := NIL;
      me.next.prev := me.prev;
      me.prev.next := me.next;
    LeaveCriticalSection(ADR(activeLock));

    GdiFlushIfGUI();  (* help out Trestle *)

    FreeActivation(me);  (* unreachable now; see FreeActivation *)
    SetActivation(NIL);
    RETURN 0;
  END ThreadBase;

PROCEDURE Fork(closure: Closure): T =
  VAR act := NEW(Activation);
      t: T := NIL;
      stack_size := default_stack;
      id: DWORD;
  BEGIN
    IF DEBUG THEN ThreadDebug.Fork(); END;

    <* ASSERT allThreads # NIL *>
    <* ASSERT allThreads.next # NIL *>
    <* ASSERT allThreads.prev # NIL *>

    (* determine the initial size of the stack for this thread *)
    TYPECASE closure OF
    | SizedClosure (scl) => IF scl.stackSize # 0 THEN 
                              stack_size := scl.stackSize * BYTESIZE(INTEGER);
                            END;
    ELSE (*skip*)
    END;

    TRY
      t := CreateT(act);
      t.closure := closure;
      (* The join Condition uses the static joinLock, so it holds nothing
         to free, and neither does the T: neither needs a cleanup. *)
      t.join := NEW(Condition, lock := joinLock);

      (* create suspended just so we can store act.handle before it runs;
       * act.handle := CreateThread() is not good enough. *)

      act.handle := CreateThread(NIL, stack_size, ThreadBase, act, CREATE_SUSPENDED, ADR(id));
      IF act.handle = NIL THEN
        RuntimeError.Raise(RuntimeError.T.SystemError);
      END;
    FINALLY
      IF act.handle = NIL THEN
        (* we failed, cleanup; t, if any, is unreachable *)
        IF act.slot # 0 THEN FreeSlot(t) END;
        FreeActivation(act);
      END;
    END;
    IF ResumeThread(act.handle) = -1 THEN Choke(ThisLine()) END;
    (* act cannot be used from here: the thread owns it, and frees it on exit *)
    RETURN t;
  END Fork;

VAR joinMu: MUTEX;  (* protects every T's join and joined *)

PROCEDURE XJoin (t: T; self: Activation; alertable: BOOLEAN): REFANY RAISES {Alerted} =
  (* Waits until t's closure has returned and t.result is set; t may
     still be finishing in ThreadBase.
     t.joined is TRUE while a join waits and once one has returned t's
     result.  An AlertJoin that raises Alerted has not joined t, and the
     result stays in t.result, so t.joined goes back to FALSE and t can be
     joined again.  That holds even if t finished as the alert came: XWait
     then raises Alerted with t.join already NIL (the alert wins, as in
     AlertWait), and the result must not be lost.  (Thread.lm3: AlertJoin
     either returns the result, setting t.joined, or raises Alerted,
     leaving t.joined UNCHANGED.) *)
  VAR result: REFANY;
  BEGIN
    <* ASSERT self # NIL *>
    LOCK joinMu DO
      IF t.joined THEN Die(ThisLine(), "attempt to join with thread twice") END;
      t.joined := TRUE;
      TRY
        WHILE t.join # NIL DO XWait(joinMu, t.join, self, alertable) END;
      EXCEPT
      | Alerted => t.joined := FALSE; RAISE Alerted;
      END;
      result := t.result;
    END;
    RETURN result;
  END XJoin;

PROCEDURE Join(t: T): REFANY =
  <* FATAL Alerted *>
  VAR self := GetActivation();
  BEGIN
    IF DEBUG THEN ThreadDebug.Join(t); END;
    IF self = NIL THEN Die(ThisLine(), "Join called from a non-Modula-3 thread") END;
    RETURN XJoin(t, self, alertable := FALSE);
  END Join;

PROCEDURE AlertJoin(t: T): REFANY RAISES {Alerted} =
  VAR self := GetActivation();
  BEGIN
    IF DEBUG THEN ThreadDebug.AlertJoin(t); END;
    IF self = NIL THEN Die(ThisLine(), "AlertJoin called from a non-Modula-3 thread") END;
    RETURN XJoin(t, self, alertable := TRUE);
  END AlertJoin;

(*---------------------------------------------------- Scheduling support ---*)

PROCEDURE Pause(n: LONGREAL) =
  <* FATAL Alerted *>
  BEGIN
    XPause(NIL, n, alertable := FALSE);
  END Pause;

PROCEDURE AlertPause(n: LONGREAL) RAISES {Alerted} =
  VAR self := GetActivation();
  BEGIN
    IF self = NIL THEN Die(ThisLine(), "AlertPause called from a non-Modula-3 thread") END;
    XPause(self, n, alertable := TRUE);
  END AlertPause;

PROCEDURE XPause(self: Activation; n: LONGREAL; alertable: BOOLEAN) RAISES {Alerted} =
  VAR amount := n;
      thisTime: LONGREAL := 0.0d0;
      wait: DWORD := 0;
      alerted := FALSE;
  CONST LAST_CARDINAL32 = 16_7FFFFFFF;
        Limit = FLOAT(LAST_CARDINAL32, LONGREAL) / 1000.0D0 - 1.0D0;
  BEGIN

    IF DEBUG THEN ThreadDebug.XPause(self, n, alertable); END;

    IF alertable THEN
      <* ASSERT self # NIL *>
      <* ASSERT self.alertEvent # NIL *>
    END;

    IF amount <= 0.0d0 THEN
      IF alertable THEN
        IF XTestAlert(self) THEN
          RAISE Alerted;
        END;
      END;
      RETURN;
    END;

    IF perfOn THEN PerfChanged(State.pausing) END;

    (* Loop to handle waiting more than 4 billion milliseconds.

       Windows waits in whole milliseconds.  Round up, so that at least
       n seconds elapse (Thread.i3).  Rounded to the nearest, a pause of
       less than half a millisecond was a wait of 0, which returns at
       once: a thread that paused briefly between calls of VisitAllRefs
       (p461) then held the heap lock almost all the time, and a thread
       waiting for the lock to allocate could wait for minutes. *)

    WHILE (NOT alerted) AND (amount > 0.0D0) DO
      thisTime := MIN (Limit, amount);
      amount := amount - thisTime;
      IF alertable THEN
        wait := WaitForSingleObject(self.alertEvent, CEILING(thisTime*1000.0D0));
        <* ASSERT wait = WAIT_TIMEOUT OR wait = WAIT_OBJECT_0 *>
        alerted := (wait = WAIT_OBJECT_0);
      ELSE
        Sleep(CEILING(thisTime*1000.0D0));
      END;
    END;
    IF perfOn THEN PerfRunning() END;
    IF alerted THEN
      RAISE Alerted;
    END;
  END XPause;

PROCEDURE Yield() =
  BEGIN
    Sleep(0);
  END Yield;

(*--------------------------------------------------- Stack size controls ---*)

PROCEDURE GetDefaultStackSize(): CARDINAL=
  BEGIN
    RETURN default_stack DIV BYTESIZE (INTEGER);
  END GetDefaultStackSize;

PROCEDURE MinDefaultStackSize(new_min: CARDINAL)=
  BEGIN
    default_stack := MAX (default_stack, new_min * BYTESIZE (INTEGER));
  END MinDefaultStackSize;

PROCEDURE IncDefaultStackSize(inc: CARDINAL)=
  BEGIN
    INC (default_stack, inc * BYTESIZE (INTEGER));
  END IncDefaultStackSize;

(*--------------------------------------------- Garbage collector support ---*)
(* NOTE: These routines are called indirectly by the low-level page fault
   handler of the garbage collector.  So, if they touched traced references,
   they could trigger indefinite invocations of the fault handler. *)

VAR suspend_cnt: CARDINAL := 0; (* LL = activeLock *)

PROCEDURE SuspendOthers () =
  (* LL=0. Always bracketed with ResumeOthers which releases "activeLock". *)
  VAR me: Activation := NIL;
      act: Activation := NIL;
      retry: BOOLEAN := FALSE;
  BEGIN
    EnterCriticalSection(ADR(activeLock));

    <* ASSERT suspend_cnt = 0 *>
    INC (suspend_cnt);
    IF suspend_cnt # 1 THEN
      RETURN
    END;
    me := GetActivation();
    LOOP
      act := me.next;
      retry := FALSE;
      WHILE act # me DO
        <* ASSERT act.suspendCount = 0 OR act.suspendCount = 1 *>
        IF act.suspendCount = 0 THEN
          SetState(act, ActState.Stopping);
          IF act.stackStart # NIL AND act.stackEnd # NIL THEN
            IF SuspendThread(act.handle) = -1 THEN Choke(ThisLine()) END;
            (* NOTE: A thread is NOT fully suspended by SuspendThread.
             * Calling GetThreadContext DOES ensure it is. This is NOT documented.
             * It can be seen experimentally and matches what SSCLI does.
             * The experiment to show it. The assert will fail sometimes:
             * atomic<uint64_t> global; // std::memory_order_relaxed suffices
             * thread1: while (true) ++global;
             * thread2:
             *   while (true) {
             *     SuspendThread(thread1)   // mutation should cease/pause but does not right away
             *     assert(global == global) // two reads should be identical, but are not always
             *     ResumeThread(thread1)
             *   }
             *)
            IF GetContext(act.handle, act.context) = 0 THEN Choke(ThisLine()) END;
            act.stackPointer := StackPointerFromContext(act.context);
            (* Not while it is allocating, nor where Windows cannot give
               its current registers (ContextIsCurrent): let it go on, and
               try again. *)
            IF act.heapState.inCritical # 0
              OR ContextIsCurrent(act.context) = 0 THEN
              IF ResumeThread(act.handle) = -1 THEN Choke(ThisLine()) END;
              retry := TRUE;
              SetState(act, ActState.Started);
            ELSE
              INC(act.suspendCount);
              <* ASSERT act.suspendCount = 1 *>
              SetState(act, ActState.Stopped);
            END;
          END;
        END;
        act := act.next;
      END;
      IF NOT retry THEN
        RTHeapRep.worldStoppedBy := ADR(me.heapState);
        RETURN;
      END;
      Sleep(1);
    END;
  END SuspendOthers;

PROCEDURE ResumeOthers () =
  (* LL=activeLock.  Always preceded by SuspendOthers. *)
  VAR act: Activation := NIL;
      me: Activation := NIL;
  BEGIN
    <* ASSERT suspend_cnt = 1 *>
    DEC (suspend_cnt);
    IF suspend_cnt = 0 THEN
      RTHeapRep.worldStoppedBy := NIL;
      me := GetActivation();
      act := me.next;
      WHILE act # me DO
        IF DEBUG THEN
          RTIO.PutText("resuming act="); RTIO.PutAddr(act.handle); RTIO.PutText("\n"); RTIO.Flush();
        END;
        <* ASSERT (act.suspendCount > 0 AND act.stackPointer # NIL) OR (act.stackStart = NIL AND act.stackEnd = NIL) *>
        <* ASSERT act.suspendCount = 0 OR act.suspendCount = 1 *>
        act.stackPointer := NIL;
        IF act.suspendCount > 0 THEN
          SetState(act, ActState.Starting);
          IF ResumeThread(act.handle) = -1 THEN Choke(ThisLine()) END;
          DEC(act.suspendCount);
          <* ASSERT act.suspendCount = 0 *>
          SetState(act, ActState.Started);
        END;
        act := act.next;
      END;
    END;

    LeaveCriticalSection(ADR(activeLock));
  END ResumeOthers;

PROCEDURE ProcessStacks (p: PROCEDURE (start, limit: ADDRESS)) =
  (* LL=activeLock.  Only called within {SuspendOthers, ResumeOthers} *)
  VAR me := GetActivation();
      act := me.next;
  BEGIN
    ProcessMe(me, p);
    WHILE act # me DO
      ProcessOther(act, p);
      act := act.next;
    END;
  END ProcessStacks;

PROCEDURE ProcessMe (me: Activation;  p: PROCEDURE (start, limit: ADDRESS)) =
  (* LL=activeLock *)
  BEGIN
    IF DEBUG THEN
      RTIO.PutText("Processing me="); RTIO.PutAddr(me.handle); RTIO.PutText("\n"); RTIO.Flush();
    END;
    RTHeapRep.FlushThreadState(me.heapState);
    ProcessLive(me.stackEnd, p);
    ProcessRaising(me, p);
  END ProcessMe;

PROCEDURE ProcessOther (act: Activation;  p: PROCEDURE (start, stop: ADDRESS)) =
  BEGIN
    IF DEBUG THEN
      RTIO.PutText("Processing act="); RTIO.PutAddr(act.handle); RTIO.PutText("\n"); RTIO.Flush();
    END;
    RTHeapRep.FlushThreadState(act.heapState);
    ProcessStopped(act.stackStart, act.stackEnd, act.context, p);
    ProcessRaising(act, p);
  END ProcessOther;

PROCEDURE ProcessRaising (act: Activation;  p: PROCEDURE (start, stop: ADDRESS)) =
  (* LL=activeLock.  act's raising slot may hold the only references to
     the exception it is raising and to its argument (RTExStack.Raise). *)
  BEGIN
    p(ADR(act.raising), ADR(act.raising) + ADRSIZE(act.raising));
  END ProcessRaising;

PROCEDURE ProcessEachStack (<* UNUSED *>p: PROCEDURE (start, limit: ADDRESS)) =
  BEGIN
    (* experimental, unimplemented here *)
    <* ASSERT FALSE *>
  END ProcessEachStack;

(*------------------------------------------------------------ misc. stuff ---*)

PROCEDURE MyId(): Id RAISES {}=
  BEGIN
    RETURN GetCurrentThreadId();
  END MyId;

PROCEDURE MyHeapState(): UNTRACED REF RTHeapRep.ThreadState =
  BEGIN
    RETURN ADR(GetActivation().heapState);
  END MyHeapState;

PROCEDURE MyFPState(): UNTRACED REF FloatMode.ThreadState =
  BEGIN
    RETURN ADR(GetActivation().floatState);
  END MyFPState;

PROCEDURE DisableSwitching () =
  BEGIN
    (* no user-level thread switching *)
  END DisableSwitching;

PROCEDURE EnableSwitching () =
  BEGIN
    (* no user-level thread switching *)
  END EnableSwitching;

(*---------------------------------------------------------------- errors ---*)

PROCEDURE Die (lineno: INTEGER; msg: TEXT) =
  BEGIN
    RTError.Msg (ThisFile(), lineno, "Thread client error: ", msg);
  END Die;

PROCEDURE Choke (lineno: INTEGER) =
  BEGIN
    RTError.MsgI (ThisFile(), lineno, "Windows OS failure, GetLastError = ", GetLastError ());
  END Choke;

(*------------------------------------------------------ ShowThread hooks ---*)

VAR perfW : RTPerfTool.Handle;
    (* perfOn: BOOLEAN := FALSE;    (* LL = perfLock *) *)

PROCEDURE PerfStart () =
  BEGIN
    IF RTPerfTool.Start ("showthread", perfW) THEN
      perfOn := TRUE;
      RTProcess.RegisterExitor (PerfStop);
    END;
  END PerfStart;

PROCEDURE PerfStop () =
  BEGIN
    (* UNSAFE, but needed to prevent deadlock if we're crashing! *)
    RTPerfTool.Close (perfW);
  END PerfStop;

CONST
  EventSize = (BITSIZE(ThreadEvent.T) + BITSIZE(CHAR) - 1) DIV BITSIZE(CHAR);

TYPE
  TE = ThreadEvent.Kind;

PROCEDURE PerfChanged (s: State) =
  VAR e := ThreadEvent.T {kind := TE.Changed, id := GetCurrentThreadId(), state := s};
  BEGIN
    EnterCriticalSection(ADR(perfLock));
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    LeaveCriticalSection(ADR(perfLock));
  END PerfChanged;

PROCEDURE PerfDeleted () =
  VAR e := ThreadEvent.T {kind := TE.Deleted, id := GetCurrentThreadId()};
  BEGIN
    EnterCriticalSection(ADR(perfLock));
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    LeaveCriticalSection(ADR(perfLock));
  END PerfDeleted;

PROCEDURE PerfRunning () =
  VAR e := ThreadEvent.T {kind := TE.Running, id := GetCurrentThreadId()};
  BEGIN
    EnterCriticalSection(ADR(perfLock));
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    LeaveCriticalSection(ADR(perfLock));
  END PerfRunning;

(*-------------------------------------------------------- Initialization ---*)

PROCEDURE SetActivation(act: Activation) =
  (* LL = 0 *)
  VAR success := (threadIndex # TLS_OUT_OF_INDEXES);
  BEGIN
    <* ASSERT success *>
    success := (0 # TlsSetValue(threadIndex, LOOPHOLE(act, SIZE_T))); (* NOTE: This CAN fail. *)
    <* ASSERT success *>
  END SetActivation;

PROCEDURE GetActivation(): Activation =
  (* If not the initial thread and not created by Fork, returns NIL *)
  (* LL = 0 *)
  (* This function is called VERY frequently. *)
  BEGIN
    <* ASSERT threadIndex # TLS_OUT_OF_INDEXES *>
    RETURN LOOPHOLE(TlsGetValue(threadIndex), Activation);
  END GetActivation;

PROCEDURE Init() =
(* NOTE: We never cleanup; this would be a job for DllMain(DLL_PROCESS_DETACH)
 *        if we implemented it.
 * NOTE: Be careful not use <* ASSERT *> too early.
 *       Assertion failures depend on some of Init having run. (e.g. SetActivation)
 *       Test by making the ASSERT fail.
 *)
  VAR self: T := NIL;
      me := NEW(Activation);
  BEGIN
    WinBase.InitializeCriticalSection(ADR(activeLock));
    WinBase.InitializeCriticalSection(ADR(heapLock));
    WinBase.InitializeCriticalSection(ADR(perfLock));
    WinBase.InitializeCriticalSection(ADR(slotLock));
    WinBase.InitializeCriticalSection(ADR(initLock));
    WinBase.InitializeCriticalSection(AtomicWindowsCriticalSectionPointer.Load(joinLock.p, AtomicOrder.Relaxed));
    WinBase.InitializeCriticalSection(AtomicWindowsCriticalSectionPointer.Load(heapWaitConditionLock.p, AtomicOrder.Relaxed));

    (* This CAN fail under low resources. *)
    threadIndex := TlsAlloc();
    IF threadIndex = TLS_OUT_OF_INDEXES THEN Choke(ThisLine()) END;

    (* This CAN fail under very low resources? *)
    IF DuplicateHandle(GetCurrentProcess(), GetCurrentThread(),
            GetCurrentProcess(), ADR(me.handle), 0, 0, DUPLICATE_SAME_ACCESS) = 0 THEN
      Choke(ThisLine());
    END;

    me.next := me;
    me.prev := me;
    SetActivation(me);
    <* ASSERT allThreads = NIL *>
    allThreads := me;
    IF me.handle = NIL THEN
      Choke(ThisLine());
    END;

    self := CreateT(me);
    (* The initial thread's T and Activation last as long as the process.
       Its T has no join Condition (join = NIL), so joining the initial
       thread returns NIL at once, as in ThreadPThread. *)

    joinMu := NEW(MUTEX);

    (* HeapWaitMutex and HeapWaitCondition have static locks, as the join
       Condition has, so that they are never initialised lazily.  WaitHeap
       locks HeapWaitMutex with the heap lock held, and CriticalSectionEnter
       hold initLock while RegisterFinalCleanup takes the heap
       lock: lazy initialisation there takes the two in the opposite order,
       and deadlocks with any other thread initialising a mutex or a
       condition.  They last as long as the process, so need no cleanup. *)
    HeapWaitMutex := NEW(MUTEX, lock := heapWaitMutexLock);
    HeapWaitCondition := NEW(Condition, lock := heapWaitConditionLock);

    GetStackBounds(me.stackStart, me.stackEnd);
    IF me.stackStart = NIL OR me.stackEnd = NIL THEN Choke(ThisLine()); END;

    IF DEBUG THEN
      RTIO.PutText("created initial act="); RTIO.PutAddr(me.handle); RTIO.PutText("\n"); RTIO.Flush();
    END;

    <* ASSERT HeapInCritical = 1 *>
    HeapInCritical := 0;

    PerfStart();
    IF perfOn THEN PerfChanged(State.alive) END;

    IF RTParams.IsPresent("backgroundgc") THEN
      RTCollectorSRC.StartBackgroundCollection();
    END;
    IF RTParams.IsPresent("foregroundgc") THEN
      RTCollectorSRC.StartForegroundCollection();
    END;
  END Init;

(*------------------------------------------------------------- collector ---*)
(* These procedures provide synchronization primitives for the allocator
   and collector. *)

VAR HeapInCritical := 1;   (* LL = heap *)
    HeapDoSignal: BOOLEAN; (* LL = heap *)
    HeapWaitMutex: MUTEX;
    HeapWaitCondition: Condition;

PROCEDURE LockHeap () =
  BEGIN
    IF DEBUG THEN ThreadDebug.LockHeap(); END;
    EnterCriticalSection(ADR(heapLock));
    INC(HeapInCritical);
  END LockHeap;

PROCEDURE UnlockHeap () =
  VAR sig := FALSE;
  BEGIN   
    IF DEBUG THEN ThreadDebug.UnlockHeap(); END;
    DEC(HeapInCritical);
    IF HeapInCritical = 0 AND HeapDoSignal THEN
      HeapDoSignal := FALSE;
      sig := TRUE;
    END;
    LeaveCriticalSection(ADR(heapLock));
    IF sig THEN Broadcast(HeapWaitCondition); END;
  END UnlockHeap;

PROCEDURE WaitHeap () =
  BEGIN
    IF DEBUG THEN ThreadDebug.WaitHeap(); END;
    LOCK HeapWaitMutex DO
      DEC(HeapInCritical);
      <* ASSERT HeapInCritical = 0 *>
      LeaveCriticalSection(ADR(heapLock));
      Wait(HeapWaitMutex, HeapWaitCondition);
      EnterCriticalSection(ADR(heapLock));
      <* ASSERT HeapInCritical = 0 *>
      INC(HeapInCritical);
    END;
  END WaitHeap;

PROCEDURE BroadcastHeap () =
  (* LL >= RTOS.LockHeap *)
  BEGIN
    IF DEBUG THEN ThreadDebug.BroadcastHeap(); END;
    <* ASSERT HeapInCritical # 0 *>
    HeapDoSignal := TRUE;
  END BroadcastHeap;

(*--------------------------------------------- exception handling support --*)

PROCEDURE GetCurrentHandlers (): ADDRESS =
  BEGIN
    RETURN GetActivation().frame;
  END GetCurrentHandlers;

PROCEDURE SetCurrentHandlers (h: ADDRESS) =
  BEGIN
    GetActivation().frame := h;
  END SetCurrentHandlers;

PROCEDURE MyRaising (): UNTRACED REF RaisingSlot =
  BEGIN
    RETURN ADR(GetActivation().raising);
  END MyRaising;

(*RTHooks.PushEFrame*)
PROCEDURE PushEFrame (frame: ADDRESS) =
  VAR me := GetActivation();
      f: UNTRACED REF RECORD next: ADDRESS END := frame;
  BEGIN
    f.next := me.frame;
    me.frame := f;
  END PushEFrame;

(* RTHooks.PopEFrame *)
PROCEDURE PopEFrame (frame: ADDRESS) =
  BEGIN
    GetActivation().frame := frame;
  END PopEFrame;

VAR DEBUG := RTParams.IsPresent("debugthreads");

BEGIN
END ThreadWin32.
