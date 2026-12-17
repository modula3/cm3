(* Copyright (C) 2005, Purdue Research Foundation                  *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT-PURDUE for a full description.           *)

UNSAFE MODULE ThreadPThread EXPORTS Thread, ThreadF, RTThread, Scheduler,
SchedulerPosix, SchedulerPThread, RTOS, RTHooks, ThreadPThreadRT, ThreadPThread;

IMPORT Cerrno, FloatMode, MutexRep, RTCollectorSRC, RTError, RTHeapRep, RTIO,
       RTParams, RTPerfTool, RTProcess, ThreadEvent, Time,
       Word, Usched, Uerror, Uexec;
FROM Compiler IMPORT ThisFile, ThisLine;
FROM Ctypes IMPORT int;
IMPORT RuntimeError AS RTE;
FROM ThreadInternal IMPORT Poll;

(*----------------------------------------------------- types and globals ---*)

CONST
  MILLION = 1000 * 1000;
  WAIT_UNIT = MILLION; (* one million nanoseconds, one thousandth of a second *)
  RETRY_INTERVAL = 10 * MILLION; (* 10 million nanoseconds, one hundredth of a second *)

REVEAL
  Mutex = MutexRep.Public BRANDED "Mutex Pthread-1.0" OBJECT
    mutex: pthread_mutex_t := NIL;
    holder: Activation := NIL;
    waiters: Activation := NIL;
  OVERRIDES
    acquire := LockMutex;
    release := UnlockMutex;
  END;

  Condition = BRANDED "Thread.Condition Pthread-1.0" OBJECT
    mutex: pthread_mutex_t := NIL;  (* set on first use, or joinCondMu for a
                                       T's join Condition (see Fork) *)
    waiters: Activation := NIL;     (* LL = mutex *)
  END;

  T = BRANDED "Thread.T Pthread-1.6" OBJECT
    act: Activation := NIL;         (* LL = slotsMu; live untraced thread data,
                                       NIL once the thread is unslotted (see
                                       FreeActivation) *)
    closure: Closure := NIL;        (* our work and its result *)
    result: REFANY := NIL;          (* our work and its result *)
    join: Condition;                (* LL = joinMu; wait here to join; NIL
                                       when done *)
    joined: BOOLEAN := FALSE;       (* LL = joinMu; Is anyone waiting yet? *)
  END;

(* A theory, inferred from reading:
   There is a dynamic rule about what mutex protects waitingOn and nextWaiter
   fields of Activation.  An Activation can be on either zero or one wait
   list (rooted either in a Mutex or a Conditon, field waiters.)  When an
   Activation is on a list, these fields are protected by the mutex field
   of the Mutex or Condition.  Otherwise, these fields are protected by
   the mutex field of the containing Activation.
*)

TYPE
  ActState = { Starting, Started, Stopping, Stopped };

REVEAL
  Activation = UNTRACED BRANDED REF RECORD
    frame: ADDRESS := NIL;              (* exception handling support *)
    mutex: pthread_mutex_t := NIL;      (* write-once in CreateT *)
    cond: pthread_cond_t := NIL;        (* write-once in CreateT; a place to park while waiting *)
    alerted : BOOLEAN := FALSE;         (* LL = mutex; the alert flag *)
    waitingOn: pthread_mutex_t := NIL;  (* LL = mutex; The CV's mutex *)
    nextWaiter: Activation := NIL;      (* LL = mutex; waiting thread queue *)
    (* ^Link field of linear circularly-linked list, whose origin pointer
       points to its tail, which is most recently added, i.e., last out). *)
    next, prev: Activation := NIL;      (* LL = activeMu; global doubly-linked, circular list of all active threads *)
    handle: pthread_t := NIL;           (* LL = activeMu; thread handle *)

    stack  : Stack;                     (* non-coroutine stack state not heap allocated *)
    stacks : StackState := NIL;         (* multiple stack states if using coroutines *)
    state := ActState.Started;          (* LL = activeMu *)
    slot: CARDINAL := 0;                (* LL = slotMu; index in slots *)
    floatState : FloatMode.ThreadState; (* per-thread floating point state *)
    heapState : RTHeapRep.ThreadState;  (* per-thread heap state *)
    raising : RaisingSlot;              (* RTThread.MyRaising *)
  END;

TYPE

  Stack = RECORD
    stackbase: ADDRESS := NIL;          (* LL = activeMu; stack base for GC *)
    regbottom: ADDRESS := NIL;          (* IA64 register stack bottom *)
    context: ADDRESS := NIL;            (* LL = activeMu *)
    bsp:     ADDRESS := NIL;            (* IA64 register stack current for suspended thread (backing store pointer) *)
    next:    ADDRESS := NIL;
  END;

  StackState = UNTRACED BRANDED REF RECORD
    stackbase: ADDRESS := NIL;          (* LL = activeMu; stack base for GC *)
    regbottom: ADDRESS := NIL;          (* IA64 register stack bottom *)
    context: ADDRESS := NIL;            (* LL = activeMu *)
    bsp:     ADDRESS := NIL;            (* IA64 register stack current for suspended thread (backing store pointer) *)
    next : StackState := NIL;
  END;
  (* older versions of CM3 had stackbase and context within the Activation.
     we add it as a separate structure (alloc and dealloc with Activation,
     or interior pointer back to stack) to allow having multiple contexts
     per thread (coroutines).

     Since there is always at least one context, we can use efficient list
     routines without allocating a sentinel.  (It is an invariant that the
     list of stacks is non-empty.)

     Design idea is to keep the active StackState at the head of the list
     at all times.  When swapping coroutines, update the head to be the
     active coroutine.
  *)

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

PROCEDURE Acquire (m: Mutex) =
  BEGIN
    m.acquire ();
  END Acquire;

PROCEDURE Release (m: Mutex) =
  BEGIN
    m.release ();
  END Release;

PROCEDURE CleanMutex (r: REFANY) =
  VAR m := NARROW(r, Mutex);
  BEGIN
    pthread_mutex_delete(m.mutex);
    m.mutex := NIL;
  END CleanMutex;

PROCEDURE InitMutex (VAR m: pthread_mutex_t; root: REFANY;
                     Clean: PROCEDURE(root: REFANY)) =
  VAR mutex : pthread_mutex_t;
      protocol : INTEGER := 0;
  BEGIN
    TYPECASE root OF
    | MutexRT (mu) => protocol := ORD(mu.protocol);
    ELSE (*skip*)
    END;
    IF protocol > 0 THEN
      mutex := pthread_mutex_rt(protocol);
    ELSE
      mutex := pthread_mutex_new();      
    END;    
    TRY
      WITH r = pthread_mutex_lock(initMu) DO <*ASSERT r=0*> END;
      (* Did someone else win the race? *)
      IF m # NIL THEN RETURN END;
      (* We won the race, but we might have failed to allocate. *)
      IF mutex = NIL THEN RTE.Raise (RTE.T.OutOfMemory) END;
      RTHeapRep.RegisterFinalCleanup (root, Clean);
      m := mutex;
      mutex := NIL;
    FINALLY
      WITH r = pthread_mutex_unlock(initMu) DO <*ASSERT r=0*> END;
      pthread_mutex_delete(mutex);
    END;
  END InitMutex;

PROCEDURE LockMutex (m: Mutex) =
  VAR self := GetActivation();
    tail: Activation;
  BEGIN
    IF perfOn THEN PerfChanged(State.locking) END;
    IF m.mutex = NIL THEN InitMutex(m.mutex, m, CleanMutex) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_lock(m.mutex) DO <*ASSERT r=0*> END;
    IF m.holder = NIL THEN
      m.holder := self;
      WITH r = pthread_mutex_unlock(m.mutex) DO <*ASSERT r=0*> END;
      WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
      IF perfOn THEN PerfRunning() END;
      RETURN;
    END;
    <*ASSERT self.waitingOn = NIL*>
    <*ASSERT self.nextWaiter = NIL*>
    self.waitingOn := m.mutex;
    IF m.waiters = NIL THEN
      self.nextWaiter := self;
      m.waiters := self;
    ELSE
      tail := m.waiters;
      self.nextWaiter := tail.nextWaiter;
      tail.nextWaiter := self;
      m.waiters := self;
    END;
    IF m.holder = self THEN Die(ThisLine(), "impossible acquire") END;
    WITH r = pthread_mutex_unlock(m.mutex) DO <*ASSERT r=0*> END;
    REPEAT
      WITH r = pthread_cond_wait(self.cond, self.mutex) DO <*ASSERT r=0*> END;
    UNTIL self.waitingOn = NIL; (* m.holder = self *)
    <*ASSERT m.holder = self*>
    <*ASSERT self.nextWaiter = NIL*>
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
    IF perfOn THEN PerfRunning() END;
  END LockMutex;

PROCEDURE UnlockMutex (m: Mutex) =
  VAR
    self := GetActivation();
    t: Activation;
  BEGIN
    IF m.mutex = NIL THEN InitMutex(m.mutex, m, CleanMutex) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_lock(m.mutex) DO <*ASSERT r=0*> END;
    IF m.holder # self THEN Die(ThisLine(), "illegal release") END;
    t := m.waiters; (* Tail of queue. *) (* Was head of queue. *)
    IF t = NIL THEN (* Empty waiters queue. *)
      m.holder := NIL;
      WITH r = pthread_mutex_unlock(m.mutex) DO <*ASSERT r=0*> END;
      WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
      RETURN;
    END;
    t := t.nextWaiter; (* Head (first out) of queue. *)
    IF t = m.waiters THEN (* singleton queue, now going empty. *)
      m.waiters := NIL;
    ELSE m.waiters.nextWaiter := t.nextWaiter;
    END;
    m.holder := t;
    WITH r = pthread_mutex_unlock(m.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_lock(t.mutex) DO <*ASSERT r=0*> END;
    <*ASSERT t.waitingOn = m.mutex*>
    t.nextWaiter := NIL;
    t.waitingOn := NIL;
    WITH r = pthread_cond_signal(t.cond) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(t.mutex) DO <*ASSERT r=0*> END;
  END UnlockMutex;

(*---------------------------------------- Condition variables and Alerts ---*)

PROCEDURE CleanCondition (r: REFANY) =
  VAR c := NARROW(r, Condition);
  BEGIN
    pthread_mutex_delete(c.mutex);
    c.mutex := NIL;
  END CleanCondition;

PROCEDURE XWait (self: Activation; m: Mutex; c: Condition; alertable: BOOLEAN)
  RAISES {Alerted} =
  (* LL = m *)
  VAR next, prev, tail: Activation;
      found: BOOLEAN;
  BEGIN
    IF perfOn THEN PerfChanged(State.waiting) END;
    IF c.mutex = NIL THEN InitMutex(c.mutex, c, CleanCondition) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    <*ASSERT self.waitingOn = NIL*>
    <*ASSERT self.nextWaiter = NIL*>

    WITH r = pthread_mutex_lock(c.mutex) DO <*ASSERT r=0*> END;
    self.waitingOn := c.mutex;
    IF c.waiters = NIL THEN
      self.nextWaiter := self;
      c.waiters := self;
    ELSE
      tail := c.waiters;
      self.nextWaiter := tail.nextWaiter;
      tail.nextWaiter := self;
      c.waiters := self;
    END;
    WITH r = pthread_mutex_unlock(c.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;

    m.release();

    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    LOOP
      IF alertable AND self.alerted THEN
        self.alerted := FALSE;
        IF self.waitingOn # NIL THEN
          <*ASSERT self.waitingOn = c.mutex*>
          WITH r = pthread_mutex_lock(c.mutex) DO <*ASSERT r=0*> END;
          (* When alerted, we have no choice but to search the condition's
             waiters for this thread.  It may not be there: Signal and
             Broadcast take a thread off the queue under c.mutex but clear
             its waitingOn only later, under its own mutex, which we hold. *)
          found := FALSE;
          prev := c.waiters;
          IF prev # NIL THEN
            LOOP
              next := prev.nextWaiter;
              IF next = self THEN found := TRUE; EXIT END;
              prev := next;
              IF prev = c.waiters THEN EXIT END;
            END;
          END;
          IF found THEN
            IF prev = self THEN (* Singleton list.  Make it empty. *)
              c.waiters := NIL;
            ELSE
              prev.nextWaiter := self.nextWaiter;
              IF c.waiters = self THEN
                c.waiters := prev
              END;
            END;
          END;
          WITH r = pthread_mutex_unlock(c.mutex) DO <*ASSERT r=0*> END;
          IF found THEN
            self.nextWaiter := NIL;
            self.waitingOn := NIL;
          ELSE
            (* Both an Alert and a (Signal or Broadcast) have happened, and
               the signaller has yet to clear waitingOn.  Let it, so that it
               cannot clear them after this thread has waited again. *)
            REPEAT
              WITH r = pthread_cond_wait(self.cond, self.mutex) DO <*ASSERT r=0*> END;
            UNTIL self.waitingOn = NIL;
            <*ASSERT self.nextWaiter = NIL*>
          END;
        ELSE (* Both an Alert and a (Signal or Broadcast) have happened. *)
          <*ASSERT self.nextWaiter = NIL*>
        END;
        WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
        m.acquire();
        RAISE Alerted;
      ELSIF self.waitingOn = NIL THEN (* Signal/broadcast happened w/o alert. *)
        <*ASSERT self.nextWaiter = NIL*>
        WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
        m.acquire();
        RETURN;
   (* ELSE none of alert, signal, or broadcast has happened.  Wait some more. *)
      END;
      WITH r = pthread_cond_wait(self.cond, self.mutex) DO <*ASSERT r=0*> END;
    END;
  END XWait;

PROCEDURE AlertWait (m: Mutex; c: Condition) RAISES {Alerted} =
  (* LL = m *)
  VAR self := GetActivation();
  BEGIN
    XWait(self, m, c, alertable := TRUE);
  END AlertWait;

PROCEDURE Wait (m: Mutex; c: Condition) =
  <*FATAL Alerted*>
  (* LL = m *)
  VAR self := GetActivation();
  BEGIN
    XWait(self, m, c, alertable := FALSE);
  END Wait;

PROCEDURE Signal (c: Condition) =
  VAR
    self := GetActivation();
    t: Activation;
  BEGIN
    IF c.mutex = NIL THEN InitMutex(c.mutex, c, CleanCondition) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_lock(c.mutex) DO <*ASSERT r=0*> END;
    t := c.waiters;
    IF t # NIL THEN (* There is a waiting thread to wake up. *)
      t := t.nextWaiter; (* Head (first out) of queue. *)
      IF t = c.waiters THEN (* singleton queue, now going empty. *)
        c.waiters := NIL;
      ELSE c.waiters.nextWaiter := t.nextWaiter;
      END;
    END;
    WITH r = pthread_mutex_unlock(c.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
    IF t # NIL THEN
      WITH r = pthread_mutex_lock(t.mutex) DO <*ASSERT r=0*> END;
      t.nextWaiter := NIL;
      t.waitingOn := NIL;
      WITH r = pthread_cond_signal(t.cond) DO <*ASSERT r=0*> END;
      WITH r = pthread_mutex_unlock(t.mutex) DO <*ASSERT r=0*> END;
    END;
  END Signal;

PROCEDURE Broadcast (c: Condition) =
  VAR
    self := GetActivation();
    start, t, next: Activation;
  BEGIN
    IF c.mutex = NIL THEN InitMutex(c.mutex, c, CleanCondition) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_lock(c.mutex) DO <*ASSERT r=0*> END;
    start := c.waiters;
    c.waiters := NIL;
    WITH r = pthread_mutex_unlock(c.mutex) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
    IF start # NIL THEN
      t := start;
      REPEAT
        WITH r = pthread_mutex_lock(t.mutex) DO <*ASSERT r=0*> END;
        next := t.nextWaiter;
        t.nextWaiter := NIL;
        t.waitingOn := NIL;
        WITH r = pthread_cond_signal(t.cond) DO <*ASSERT r=0*> END;
        WITH r = pthread_mutex_unlock(t.mutex) DO <*ASSERT r=0*> END;
        t := next;
      UNTIL t = start;
    END;
  END Broadcast;

PROCEDURE Alert (thread: T) =
  VAR t: Activation;
  BEGIN
    (* slotsMu keeps the thread from finishing and freeing its Activation
       while we use it; a finished thread has no Activation to alert. *)
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    t := thread.act;
    IF t # NIL THEN
      WITH r = pthread_mutex_lock(t.mutex) DO <*ASSERT r=0*> END;
      t.alerted := TRUE;
      WITH r = pthread_cond_signal(t.cond) DO <*ASSERT r=0*> END;
      WITH r = pthread_mutex_unlock(t.mutex) DO <*ASSERT r=0*> END;
    END;
    WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
  END Alert;

PROCEDURE XTestAlert (self: Activation): BOOLEAN =
  VAR result: BOOLEAN;
  BEGIN
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    result := self.alerted;
    self.alerted := FALSE;
    WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
    RETURN result;
  END XTestAlert;

PROCEDURE TestAlert (): BOOLEAN =
  VAR self := GetActivation();
  BEGIN
    RETURN XTestAlert(self);
  END TestAlert;

(*------------------------------------------------------------------ Self ---*)

VAR (* LL = slotMu *)
  n_slotted: CARDINAL;
  next_slot: CARDINAL;      (* NOTE: we don't use slots[0] *)
  slots: REF ARRAY OF T;    (* NOTE: we don't use slots[0] *)

PROCEDURE InitActivations (me: Activation) =
  BEGIN
    me.handle := pthread_self();
    me.next := me;
    me.prev := me;
    SetActivation(me);
    (* Explicitly (re)initialize to handle fork(). *)
    next_slot := 1;     (* no threads created yet *)
    slots := NIL;       (* no threads created yet *)
    n_slotted := 0;     (* no threads created yet *)
    allThreads := me;
    FloatMode.InitThread(me.floatState);
  END InitActivations;

PROCEDURE Self (): T =
  (* If not the initial thread and not created by Fork, returns NIL *)
  VAR
    me := GetActivation();
    t: T;
  BEGIN
    IF me = NIL THEN Die(ThisLine(), "Thread primitive called from non-Modula-3 thread") END;
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
      t := slots[me.slot];
    WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    IF (t.act # me) THEN Die(ThisLine(), "thread with bad slot!") END;
    RETURN t;
  END Self;

PROCEDURE AssignSlot (t: T): INTEGER =
  (* LL = 0, cause we allocate stuff with NEW! *)
  VAR n: CARDINAL;  new_slots: REF ARRAY OF T;  slot: CARDINAL;
  BEGIN
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;

      (* make sure we have room to register this guy *)

      IF (slots = NIL) THEN

        (* Do allocation outside critical section. *)

        WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
          new_slots := NEW (REF ARRAY OF T, 20);

        (* Reenter critical section and double check that
           another thread hasn't handled this in the mean time. *)

        WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
        IF slots = NIL THEN
          slots := new_slots;
        END;
        new_slots := NIL; (* help garbage collector *)
      END;

      IF (n_slotted >= LAST (slots^)) THEN
        n := NUMBER (slots^);
        WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
          new_slots := NEW (REF ARRAY OF T, n + n);
        WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
        IF (n = NUMBER (slots^)) THEN
          (* we won any races that may have occurred. *)
          SUBARRAY (new_slots^, 0, n) := slots^;
          slots := new_slots;
        ELSIF (n_slotted < LAST (slots^)) THEN
          (* we lost a race while allocating a new slot table,
             and the new table has room for us. *)
        ELSE
          (* ouch, the new table is full too!   Bail out and retry *)
          WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
          RETURN AssignSlot (t);
        END;
      END;

      (* look for an empty slot *)
      WHILE (slots [next_slot] # NIL) DO
        INC (next_slot);
        IF (next_slot >= NUMBER (slots^)) THEN next_slot := 1; END;
      END;

      INC (n_slotted);
      slot := next_slot;
      slots [slot] := t;

    WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    RETURN slot;
  END AssignSlot;

PROCEDURE FreeSlot (self: T) =
  (* LL = 0 *)
  BEGIN
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;

      DEC (n_slotted);
      WITH z = slots [self.act.slot] DO
        IF z # self THEN Die (ThisLine(), "unslotted thread!"); END;
        z := NIL;
      END;
      self.act.slot := 0;
      self.act := NIL;  (* the T no longer reaches the Activation *)
    WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
  END FreeSlot;

PROCEDURE DumpThread (t: Activation) =
  BEGIN
    RTIO.PutText("Activation:   "); RTIO.PutAddr(t);             RTIO.PutChar('\n');
    RTIO.PutText("  slot:       "); RTIO.PutInt(t.slot);         RTIO.PutChar('\n');
    RTIO.PutText("  mutex:      "); RTIO.PutAddr(t.mutex);       RTIO.PutChar('\n');
    RTIO.PutText("  cond:       "); RTIO.PutAddr(t.cond);        RTIO.PutChar('\n');
    RTIO.PutText("  alerted:    "); RTIO.PutInt(ORD(t.alerted)); RTIO.PutChar('\n');
    RTIO.PutText("  waitingOn:  "); RTIO.PutAddr(t.waitingOn);   RTIO.PutChar('\n');
    RTIO.PutText("  nextWaiter: "); RTIO.PutAddr(t.nextWaiter);  RTIO.PutChar('\n');
    RTIO.PutText("  frame:      "); RTIO.PutAddr(t.frame);       RTIO.PutChar('\n');
    RTIO.PutText("  next:       "); RTIO.PutAddr(t.next);        RTIO.PutChar('\n');
    RTIO.PutText("  prev:       "); RTIO.PutAddr(t.prev);        RTIO.PutChar('\n');
    RTIO.PutText("  handle:     "); RTIO.PutAddr(t.handle);      RTIO.PutChar('\n');
    RTIO.PutText("  stackbase0: "); RTIO.PutAddr(t.stack.stackbase); RTIO.PutChar('\n');
    RTIO.PutText("  context0:   "); RTIO.PutAddr(t.stack.context);   RTIO.PutChar('\n');
    VAR
      q := t.stacks;
      first := TRUE;
    BEGIN
      WHILE q # NIL DO
        RTIO.PutText("  stackbase:  "); RTIO.PutAddr(q.stackbase);
        IF first THEN RTIO.PutText(" (active)") END;
        RTIO.PutChar('\n');
        RTIO.PutText("  context:    "); RTIO.PutAddr(q.context);
        IF first THEN RTIO.PutText(" (active)") END;
        RTIO.PutChar('\n');
        q := q.next;
        first := FALSE;
      END
    END;
    RTIO.PutText("  state:      ");
    CASE t.state OF
    | ActState.Started => RTIO.PutText("Started\n");
    | ActState.Stopped => RTIO.PutText("Stopped\n");
    | ActState.Starting => RTIO.PutText("Starting\n");
    | ActState.Stopping => RTIO.PutText("Stopping\n");
    END;
    RTIO.Flush();
  END DumpThread;

PROCEDURE DumpThreads () =
  VAR t := allThreads;
  BEGIN
    REPEAT
      DumpThread(t);
      t := t.next
    UNTIL t = allThreads;
  END DumpThreads;

(*------------------------------------------------------------ Fork, Join ---*)

VAR (* LL=activeMu *)
  allThreads: Activation := NIL;            (* global list of active threads *)

PROCEDURE DisposeStacks(act : Activation) =
  VAR
    p := act.stacks;
    nxt : StackState;
  BEGIN
    IF NOT CoroutineSupported () THEN RETURN END;
    WHILE p # NIL DO
      nxt := p.next;
      DISPOSE(p);
      p := nxt
    END
  END DisposeStacks;
  
(* Ownership of a forked thread's Activation: it has one owner at a time,
   and the collector is never one of them.
   - Fork owns it until thread_create succeeds, and frees it if Fork fails.
   - Then the thread owns it.  Other threads reach it only through
     allThreads (LL = activeMu) and, while the thread is slotted, through
     its T (LL = slotsMu).  FreeSlot sets the T's act to NIL, and ThreadBase
     unlinks the Activation from allThreads under activeMu; after that
     nothing else can reach it, and ThreadBase frees it.
   So an Activation on allThreads is alive, and a T, which may outlive its
   thread, never frees the Activation (as a cleanup on the T once did,
   while the thread was still using it: issue #1736). *)

PROCEDURE FreeActivation (act: Activation) =
  BEGIN
    pthread_mutex_delete(act.mutex);
    pthread_cond_delete(act.cond);
    DisposeStacks(act);
    DISPOSE(act);
  END FreeActivation;

(* ThreadBase calls RunThread after finding (approximately) where
   its stack begins.  This dance ensures that all of ThreadMain's
   traced references are within the stack scanned by the collector. *)

PROCEDURE ThreadBase (param: ADDRESS): ADDRESS =
  VAR
    me: Activation := param;
  BEGIN
    SetActivation(me);

    <* ASSERT NOT IA64 () OR me.stacks.regbottom # NIL *>
    me.stacks.stackbase := ADR(me); (* enable GC scanning of this stack *)
    me.handle := pthread_self();

    (* add to the list of active threads *)
    WITH r = pthread_mutex_lock(activeMu) DO <*ASSERT r=0*> END;
      me.next := allThreads;
      me.prev := allThreads.prev;
      allThreads.prev.next := me;
      allThreads.prev := me;
    WITH r = pthread_mutex_unlock(activeMu) DO <*ASSERT r=0*> END;
    FloatMode.InitThread (me.floatState);

    RunThread(me);

    (* remove from the list of active threads *)
    WITH r = pthread_mutex_lock(activeMu) DO <*ASSERT r=0*> END;
      <*ASSERT allThreads # me*>
      me.stacks.stackbase := NIL; (* disable GC scanning of my stack *)
      me.stacks.regbottom := NIL; (* disable GC scanning of my stack *)
      me.next.prev := me.prev;
      me.prev.next := me.next;
      WITH r = pthread_detach_self(me.handle) DO <*ASSERT r=0*> END;
    WITH r = pthread_mutex_unlock(activeMu) DO <*ASSERT r=0*> END;
    FreeActivation(me);  (* unreachable now; see FreeActivation *)
    RETURN NIL;
  END ThreadBase;

PROCEDURE RunThread (me: Activation) =
  VAR self: T;
  BEGIN
    IF perfOn THEN PerfChanged(State.alive) END;

    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
      self := slots [me.slot];
    WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;

    IF perfOn THEN PerfRunning() END;

    (*** Run the user-level code. ***)
    self.result := self.closure.apply();

    IF perfOn THEN PerfChanged(State.dying) END;

    (* Join *)
    LOCK joinMu DO
      Broadcast(self.join);
      self.join := NIL;     (* mark me done *)
    END;

    IF perfOn THEN PerfChanged(State.dead) END;

    (* we're dying *)
    RTHeapRep.FlushThreadState(me.heapState);

    IF perfOn THEN PerfDeleted() END;
    FreeSlot(self);  (* note: needs self.act ! *)
    (* Since we're no longer slotted, we cannot touch traced refs. *)
  END RunThread;

VAR joinMu: MUTEX;

(* Every T's join Condition has the same mutex, joinCondMu: a static pthread
   mutex, never freed, set when Fork creates the Condition.  So InitMutex is
   never reached for a join Condition, no CleanCondition is registered for
   one, and forking a thread costs the collector no cleanup.  (A Condition
   has no pthread condition variable of its own: its waiters park on their
   Activations' cond.)

   Sharing one mutex is sound because a Condition's mutex is a leaf lock.
   It protects only that Condition's waiters queue; XWait, Signal and
   Broadcast hold it briefly, each while holding the calling thread's own
   act.mutex, and lock nothing while they hold it.  The lock order for
   joining is therefore

     joinMu < act.mutex < joinCondMu

   (XWait's alert path takes act.mutex then joinCondMu without joinMu), and
   joinCondMu can be in no deadlock, whatever else (activeMu, slotsMu,
   initMu, perfMu, heapMu) its caller holds.  As joinCondMu is held only
   under the holder's act.mutex, AtForkPrepare, which locks every
   act.mutex, also keeps it from being held across fork().  A thread waiting
   on a join Condition has waitingOn = joinCondMu, which is used only as a
   flag and in XWait's assertion against the Condition it waits on. *)

PROCEDURE Fork (closure: Closure): T =
  VAR
    act := NEW(Activation,
               mutex := pthread_mutex_new(),
               cond := pthread_cond_new());
    size := defaultStackSize;
    t: T := NIL;
  BEGIN
    IF CoroutineSupported () THEN
      act.stacks := NEW (StackState);
    ELSE
      act.stacks := ADR (act.stack); (* avoid checking CoroutineSupported repeatedly *)
    END;
    TRY
      IF act.mutex = NIL OR act.cond = NIL OR act.stacks = NIL THEN
        RTE.Raise(RTE.T.OutOfMemory);
      END;
      t := NEW(T, act := act, closure := closure,
               join := NEW(Condition, mutex := joinCondMu));
      act.slot := AssignSlot(t);
    FINALLY
      IF act.slot = 0 THEN
        (* we failed, cleanup; t, if any, is unreachable *)
        FreeActivation(act);
      END;
    END;
    (* determine the initial size of the stack for this thread *)
    TYPECASE closure OF
    | SizedClosure (scl) => size := scl.stackSize;
    ELSE (*skip*)
    END;
    WITH r = thread_create(size * ADRSIZE(Word.T), ThreadBase, act, act.stacks.regbottom) DO
      IF r # 0 THEN DieI(ThisLine(), r) END;
    END;
    (* regbottom cannot be asserted here as the thread can already exit;
       nor can act be used: the thread now owns it, and frees it on exit *)
    RETURN t;
  END Fork;

PROCEDURE XJoin (self: Activation; t: T; alertable: BOOLEAN):
  REFANY RAISES {Alerted} =
  (* t.joined is TRUE while a join waits and once one has returned t's
     result.  An AlertJoin that raises Alerted has not joined t, and the
     result stays in t.result, so t.joined goes back to FALSE and t can be
     joined again.  That holds even if t finished as the alert came: XWait
     then raises Alerted with t.join already NIL (the alert wins, as in
     AlertWait), and the result must not be lost.  (Thread.lm3: AlertJoin
     either returns the result, setting t.joined, or raises Alerted,
     leaving t.joined UNCHANGED.) *)
  BEGIN
    LOCK joinMu DO
      IF t.joined THEN Die(ThisLine(), "attempt to join with thread twice") END;
      t.joined := TRUE;
      TRY
        WHILE t.join # NIL DO XWait(self, joinMu, t.join, alertable) END;
      EXCEPT
      | Alerted => t.joined := FALSE; RAISE Alerted;
      END;
    END;
    RETURN t.result;
  END XJoin;

PROCEDURE Join (t: T): REFANY =
  <*FATAL Alerted*>
  VAR self := GetActivation();
  BEGIN
    RETURN XJoin(self, t, alertable := FALSE);
  END Join;

PROCEDURE AlertJoin (t: T): REFANY RAISES {Alerted} =
  VAR self := GetActivation();
  BEGIN
    RETURN XJoin(self, t, alertable := TRUE);
  END AlertJoin;

(*---------------------------------------------------- Scheduling support ---*)

PROCEDURE XPause (self: Activation; n: LONGREAL; alertable: BOOLEAN)
  RAISES {Alerted} =
  VAR until := Time.Now() + n;
  BEGIN
    IF perfOn THEN PerfChanged(State.pausing) END;
    WITH r = pthread_mutex_lock(self.mutex) DO <*ASSERT r=0*> END;
    <*ASSERT self.waitingOn = NIL*>
    <*ASSERT self.nextWaiter = NIL*>

    LOOP
      IF alertable AND self.alerted THEN
        self.alerted := FALSE;
        WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
        IF perfOn THEN PerfRunning() END;
        RAISE Alerted;
      END;
      WITH r = pthread_cond_timedwait(self.cond, self.mutex, until) DO
        IF r = Uerror.ETIMEDOUT THEN
          WITH r = pthread_mutex_unlock(self.mutex) DO <*ASSERT r=0*> END;
          IF perfOn THEN PerfRunning() END;
          RETURN;
        END;
        <*ASSERT r=0*>
      END;
    END;
  END XPause;

PROCEDURE Pause (n: LONGREAL) =
  <*FATAL Alerted*>
  VAR self := GetActivation();
  BEGIN
    XPause(self, n, alertable := FALSE);
  END Pause;

PROCEDURE AlertPause (n: LONGREAL) RAISES {Alerted} =
  VAR self := GetActivation();
  BEGIN
    XPause(self, n, alertable := TRUE);
  END AlertPause;

PROCEDURE Yield () =
  BEGIN
    WITH r = Usched.yield() DO
      IF r # 0 THEN DieI(ThisLine(), Cerrno.GetErrno()) END;
    END;
  END Yield;

PROCEDURE IOWait (fd: CARDINAL; read: BOOLEAN;
                  timeoutInterval: LONGREAL := -1.0D0): WaitResult =
  <*FATAL Alerted*>
  VAR self := GetActivation();
  BEGIN
    TRY
      IF perfOn THEN PerfChanged(State.blocking) END;
      RETURN XIOWait(self, fd, read, timeoutInterval, alertable := FALSE);
    FINALLY
      IF perfOn THEN PerfRunning() END;
    END;
  END IOWait;

PROCEDURE IOAlertWait (fd: CARDINAL; read: BOOLEAN;
                       timeoutInterval: LONGREAL := -1.0D0): WaitResult
  RAISES {Alerted} =
  VAR self := GetActivation();
  BEGIN
    TRY
      IF perfOn THEN PerfChanged(State.blocking) END;
      RETURN XIOWait(self, fd, read, timeoutInterval, alertable := TRUE);
    FINALLY
      IF perfOn THEN PerfRunning() END;
    END;
  END IOAlertWait;

PROCEDURE XIOWait (self: Activation; fd: CARDINAL; read: BOOLEAN;
                   interval: LONGREAL; alertable: BOOLEAN): WaitResult
  RAISES {Alerted} =
  VAR res: WaitResult;
      subInterval: LONGREAL := 1.0d0;
      err: int := 0;
      again := FALSE;
  BEGIN
    IF NOT alertable THEN
      subInterval := interval;
    ELSIF interval < 0.0d0 THEN
      interval := LAST(LONGREAL);
    ELSIF interval < subInterval THEN
      subInterval := interval;
    END;

    IF alertable AND XTestAlert(self) THEN RAISE Alerted END;
    LOOP
      res := VAL(Poll(fd, ORD(read), subInterval), WaitResult);

      IF alertable AND XTestAlert(self) THEN RAISE Alerted END;

      CASE res OF
        | WaitResult.FDError, WaitResult.Ready =>
          RETURN res;
        | WaitResult.Error =>
          err := Cerrno.GetErrno();
          IF err = Uerror.EINTR THEN
            (* spurious wakeups are OK *)
          ELSIF err = Uerror.EAGAIN AND NOT again THEN
            again := TRUE; (* try just once more *)
          ELSE
            RETURN WaitResult.Error;
          END;
        | WaitResult.Timeout =>
          interval := interval - subInterval;
          IF interval <= 0.0d0 THEN RETURN WaitResult.Timeout END;
          IF interval < subInterval THEN
            subInterval := interval;
          END;
      END;
    END;
  END XIOWait;

PROCEDURE WaitProcess (pid: int; VAR status: int): int =
  (* ThreadPThread.m3 and ThreadPosix.m3 are very similar. *)
  BEGIN
    LOOP
      WITH r = Uexec.waitpid(pid, ADR(status), 0) DO
        <*ASSERT r # 0*>
        IF r > 0 THEN RETURN r END;
        IF Cerrno.GetErrno() # Uerror.EINTR THEN RETURN r END;
      END;
    END;
  END WaitProcess;

(*--------------------------------------------------- Stack size controls ---*)

VAR defaultStackSize := 4096;

PROCEDURE GetDefaultStackSize (): CARDINAL =
  BEGIN
    RETURN defaultStackSize;
  END GetDefaultStackSize;

PROCEDURE MinDefaultStackSize (size: CARDINAL) =
  BEGIN
    defaultStackSize := MAX(defaultStackSize, size);
  END MinDefaultStackSize;

PROCEDURE IncDefaultStackSize (inc: CARDINAL) =
  BEGIN
    INC(defaultStackSize, inc);
  END IncDefaultStackSize;

(*--------------------------------------------- Garbage collector support ---*)
(* NOTE: These routines are called indirectly by the low-level page fault
   handler of the garbage collector.  So, if they touched traced references,
   they could trigger indefinite invocations of the fault handler. *)

(* In versions of SuspendOthers prior to the addition of the incremental
   collector, it acquired 'cm' to guarantee that no suspended thread held it.
   That way when the collector tried to acquire a mutex or signal a
   condition, it wouldn't deadlock with the suspended thread that held cm.

   With the VM-synchronized, incremental collector this design is inadequate.
   Here's a deadlock that occurred:
      Thread.Broadcast held cm,
      then it touched its condition argument,
      the page containing the condition was protected by the collector,
      another thread started running the page fault handler,
      the handler called SuspendOthers,
      SuspendOthers tried to acquire cm.

   So, SuspendOthers does not grab "cm" before shutting down the other
   threads.  If the collector tries to use any of the thread functions
   that acquire "cm", it'll be deadlocked.
*)

VAR suspended: BOOLEAN := FALSE;        (* LL=activeMu *)

PROCEDURE SuspendOthers () =
  (* LL=0. Always bracketed with ResumeOthers which releases "activeMu" *)
  BEGIN
    WITH r = pthread_mutex_lock(activeMu) DO <*ASSERT r=0*> END;
    StopWorld();
    <*ASSERT NOT suspended*>
    suspended := TRUE;
    RTHeapRep.worldStoppedBy := MyHeapState();
  END SuspendOthers;

PROCEDURE ResumeOthers () =
  (* LL=activeMu.  Always preceded by SuspendOthers. *)
  BEGIN
    <*ASSERT suspended*>
    suspended := FALSE;
    RTHeapRep.worldStoppedBy := NIL;
    StartWorld();
    WITH r = pthread_mutex_unlock(activeMu) DO <*ASSERT r=0*> END;
  END ResumeOthers;

PROCEDURE ProcessStacks (p: PROCEDURE (start, limit: ADDRESS)) =
  (* LL=activeMu.  Only called within {SuspendOthers, ResumeOthers} *)
  VAR
    me := GetActivation();
    act: Activation;
  BEGIN
    ProcessMe(me, p);
    act := me.next;
    WHILE act # me DO
      ProcessOther(act, p);
      act := act.next;
    END;
  END ProcessStacks;

PROCEDURE ProcessEachStack (p: PROCEDURE (start, limit: ADDRESS)) =
  (* LL=0 *)
  VAR
    me := GetActivation();
    act: Activation;
    acks: int;
    nLive, nDead, newlySent: INTEGER := 0;
    wait_nsecs := RETRY_INTERVAL;
  BEGIN
    WITH r = pthread_mutex_lock(activeMu) DO <*ASSERT r=0*> END;

    ProcessMe(me, p);

    act := me.next;
    WHILE act # me DO
      (* stop *)
      LOOP
        <*ASSERT act.state = ActState.Started*>
        SetState(act, ActState.Stopping);
        IF SIG_SUSPEND = 0 THEN
          IF StopThread(act) THEN
            SetState(act, ActState.Stopped);
            EXIT;
          ELSE
            SetState(act, ActState.Started);
          END;
        ELSE
          SignalThread(act);
          INC(nLive);
          EXIT;
        END;
        Nanosleep(WAIT_UNIT);
      END;
      WHILE nLive > 0 DO
        <*ASSERT SIG_SUSPEND # 0*>
        WITH r = sem_getvalue(acks) DO <*ASSERT r=0*> END;
        IF acks = nLive THEN EXIT END;
        <*ASSERT acks < nLive*>
        IF wait_nsecs <= 0 THEN
          newlySent := 0;
          <*ASSERT act.state # ActState.Starting*>
          IF act.state # ActState.Stopped THEN
            SetState(act, ActState.Stopping);
            SignalThread(act);
            INC(newlySent);
          END;
          wait_nsecs := RETRY_INTERVAL;
        ELSE
          Nanosleep(WAIT_UNIT);
          DEC(wait_nsecs, WAIT_UNIT);
        END;
      END;
      FOR i := 0 TO nLive - 1 DO
        WHILE sem_wait() # 0 DO
          WITH r = Cerrno.GetErrno() DO
            IF r # Uerror.EINTR THEN DieI(ThisLine(), r) END;
          END;
          (*retry*)
        END;
      END;

      (* process *)
      ProcessOther(act, p);

      (* start *)
      nDead := 0;
      LOOP
        <*ASSERT act.state = ActState.Stopped*>
        SetState(act, ActState.Starting);
        IF SIG_SUSPEND = 0 THEN
          IF StartThread(act) THEN
            SetState(act, ActState.Started);
            EXIT;
          ELSE
            SetState(act, ActState.Stopped);
          END;
        ELSE
          SignalThread(act);
          INC(nDead);
          EXIT;
        END;
        Nanosleep(WAIT_UNIT);
      END;
      WHILE nDead > 0 DO
        <*ASSERT SIG_SUSPEND # 0*>
        WITH r = sem_getvalue(acks) DO <*ASSERT r=0*> END;
        IF acks = nDead THEN EXIT END;
        <*ASSERT acks < nDead*>
        IF wait_nsecs <= 0 THEN
          newlySent := 0;
          <*ASSERT act.state # ActState.Stopping*>
          IF act.state # ActState.Started THEN
            SignalThread(act);
            INC(newlySent);
          END;
          wait_nsecs := RETRY_INTERVAL;
        ELSE
          Nanosleep(WAIT_UNIT);
          DEC(wait_nsecs, WAIT_UNIT);
        END;
      END;
      FOR i := 0 TO nDead - 1 DO
        WHILE sem_wait() # 0 DO
          WITH r = Cerrno.GetErrno() DO
            IF r # Uerror.EINTR THEN DieI(ThisLine(), r) END;
          END;
          (*retry*)
        END;
      END;
    END;

    WITH r = pthread_mutex_unlock(activeMu) DO <*ASSERT r=0*> END;
  END ProcessEachStack;

PROCEDURE ProcessMe (me: Activation;  p: PROCEDURE (start, limit: ADDRESS)) =
  (* LL=activeMu *)
  BEGIN
    <*ASSERT me.state # ActState.Stopped*>
    IF DEBUG THEN
      RTIO.PutText("Processing act="); RTIO.PutAddr(me); RTIO.PutText("\n"); RTIO.Flush();
    END;
    RTHeapRep.FlushThreadState(me.heapState);

    VAR
      q := me.stacks;
    BEGIN
      IF MSDEBUG THEN
        RTIO.PutText("ProcessMe: ADR(q)="); RTIO.PutAddr(ADR(q)); RTIO.PutText("\n");
        RTIO.PutText("q.stackbase="); RTIO.PutAddr(q.stackbase); RTIO.PutText("\n");
        RTIO.Flush();
      END;
      ProcessLive(q.stackbase, q.regbottom, p);
      q := q.next;
      WHILE q # NIL DO
        ProcessStopped(me.handle, q.stackbase, q.context, q.regbottom, q.bsp, p);
        q := q.next
      END
    END;
    ProcessRaising(me, p);
  END ProcessMe;

PROCEDURE ProcessOther (act: Activation;  p: PROCEDURE (start, stop: ADDRESS)) =
  (* LL=activeMu *)
  BEGIN
    <*ASSERT act.state = ActState.Stopped*>
    IF DEBUG THEN
      RTIO.PutText("Processing act="); RTIO.PutAddr(act); RTIO.PutText("\n"); RTIO.Flush();
    END;
    RTHeapRep.FlushThreadState(act.heapState);
    VAR
      q := act.stacks;
    BEGIN
      WHILE q # NIL DO
        IF q.stackbase # NIL THEN
          ProcessStopped(act.handle, q.stackbase, q.context, q.regbottom, q.bsp, p);
        END;
        q := q.next;
      END;
    END;
    ProcessRaising(act, p);
  END ProcessOther;

PROCEDURE ProcessRaising (act: Activation;  p: PROCEDURE (start, stop: ADDRESS)) =
  (* LL=activeMu.  act's raising slot may hold the only references to the
     exception it is raising and to its argument (RTExStack.Raise). *)
  BEGIN
    p(ADR(act.raising), ADR(act.raising) + ADRSIZE(act.raising));
  END ProcessRaising;

(* Signal based suspend/resume *)

PROCEDURE SignalThread(act: Activation) =
  (* LL=activeMu *)
  BEGIN
    <*ASSERT SIG_SUSPEND # 0*>
    LOOP
      WITH z = pthread_kill(act.handle, SIG_SUSPEND) DO
        IF z = 0 THEN EXIT END;
        IF z # Uerror.EAGAIN THEN DieI(ThisLine(), z) END;
        (* try it again... *)
      END;
    END;
  END SignalThread;

PROCEDURE StopThread (act: Activation): BOOLEAN =
  (* LL=activeMu *)
  BEGIN
    <*ASSERT act.state = ActState.Stopping*>
    <*ASSERT SIG_SUSPEND = 0*>
    IF NOT SuspendThread(act.handle) THEN RETURN FALSE END;
    IF act.heapState.inCritical # 0 THEN
      IF NOT RestartThread(act.handle) THEN <*ASSERT FALSE*> END;
      RETURN FALSE;
    END;
    RETURN TRUE;
  END StopThread;

PROCEDURE StartThread (act: Activation): BOOLEAN =
  (* LL=activeMu *)
  BEGIN
    <*ASSERT act.state = ActState.Starting*>
    <*ASSERT SIG_SUSPEND = 0*>
    RETURN RestartThread(act.handle);
  END StartThread;

PROCEDURE StopWorld () =
  (* LL=activeMu *)
  VAR
    me := GetActivation();
    act: Activation;
    acks: int;
    nLive, newlySent: INTEGER;
    retry: BOOLEAN;
    wait_nsecs := RETRY_INTERVAL;
  BEGIN
    IF DEBUG THEN
      RTIO.PutText("Stopping from act="); RTIO.PutAddr(me); RTIO.PutText("\n"); RTIO.Flush();
    END;

    nLive := 0;
    LOOP
      retry := FALSE;
      act := me.next;
      WHILE act # me DO
        <*ASSERT act.state # ActState.Starting*>
        IF act.state = ActState.Started THEN
          SetState(act, ActState.Stopping);
          IF SIG_SUSPEND = 0 THEN
            IF StopThread(act) THEN
              SetState(act, ActState.Stopped);
            ELSE
              SetState(act, ActState.Started);
              retry := TRUE;
            END;
          ELSE
            SignalThread(act);
            INC(nLive);
          END;
        END;
        act := act.next;
      END;
      IF NOT retry THEN EXIT END;
      Nanosleep(WAIT_UNIT);
    END;
    WHILE nLive > 0 DO
      <*ASSERT SIG_SUSPEND # 0*>
      WITH r = sem_getvalue(acks) DO <*ASSERT r=0*> END;
      IF acks = nLive THEN EXIT END;
      <*ASSERT acks < nLive*>
      IF wait_nsecs <= 0 THEN
        newlySent := 0;
        act := me.next;
        WHILE act # me DO
          <*ASSERT act.state # ActState.Starting*>
          IF act.state # ActState.Stopped THEN
            SetState(act, ActState.Stopping);
            SignalThread(act);
            INC(newlySent);
          END;
          act := act.next;
        END;
        wait_nsecs := RETRY_INTERVAL;
      ELSE
        Nanosleep(WAIT_UNIT);
        DEC(wait_nsecs, WAIT_UNIT);
      END;
    END;
    (* drain semaphore *)
    FOR i := 0 TO nLive-1 DO
      WHILE sem_wait() # 0 DO
        WITH r = Cerrno.GetErrno() DO
          IF r # Uerror.EINTR THEN DieI(ThisLine(), r) END;
        END;
        (*retry*)
      END;
    END;

    IF DEBUG THEN
      RTIO.PutText("Stopped from act="); RTIO.PutAddr(me); RTIO.PutText("\n"); RTIO.Flush();
      DumpThreads();
    END;
  END StopWorld;

PROCEDURE StartWorld () =
  (* LL=activeMu *)
  VAR
    me := GetActivation();
    act: Activation;
    acks: int;
    nDead, newlySent: INTEGER;
    retry: BOOLEAN;
    wait_nsecs := RETRY_INTERVAL;
  BEGIN
    IF DEBUG THEN
      RTIO.PutText("Starting from act="); RTIO.PutAddr(me); RTIO.PutText("\n"); RTIO.Flush();
    END;

    nDead := 0;
    LOOP
      retry := FALSE;
      act := me.next;
      WHILE act # me DO
        <*ASSERT act.state # ActState.Stopping*>
        IF act.state # ActState.Started THEN
          SetState(act, ActState.Starting);
          IF SIG_SUSPEND = 0 THEN
            IF StartThread(act) THEN
              SetState(act, ActState.Started);
            ELSE
              SetState(act, ActState.Stopped);
              retry := TRUE;
            END;
          ELSE
            SignalThread(act);
            INC(nDead);
          END;
        END;
        act := act.next;
      END;
      IF NOT retry THEN EXIT END;
      Nanosleep(WAIT_UNIT);
    END;
    WHILE nDead > 0 DO
      <*ASSERT SIG_SUSPEND # 0*>
      WITH r = sem_getvalue(acks) DO <*ASSERT r=0*> END;
      IF acks = nDead THEN EXIT END;
      <*ASSERT acks < nDead*>
      IF wait_nsecs <= 0 THEN
        newlySent := 0;
        act := me.next;
        WHILE act # me DO
          <*ASSERT act.state # ActState.Stopping*>
          IF act.state # ActState.Started THEN
            SignalThread(act);
            INC(newlySent);
          END;
          act := act.next;
        END;
        wait_nsecs := RETRY_INTERVAL;
      ELSE
        Nanosleep(WAIT_UNIT);
        DEC(wait_nsecs, WAIT_UNIT);
      END;
    END;
    (* drain semaphore *)
    FOR i := 0 TO nDead-1 DO
      WHILE sem_wait() # 0 DO
        WITH r = Cerrno.GetErrno() DO
          IF r # Uerror.EINTR THEN DieI(ThisLine(), r) END;
        END;
        (*retry*)
      END;
    END;

    IF DEBUG THEN
      RTIO.PutText("Started from act="); RTIO.PutAddr(me); RTIO.PutText("\n"); RTIO.Flush();
      DumpThreads();
    END;
  END StartWorld;

PROCEDURE SignalHandler (sig: int; context: ADDRESS) =
  VAR
    errno := Cerrno.GetErrno();
    me := GetActivation();
  BEGIN
    <*ASSERT sig = SIG_SUSPEND*>
    IF me.state = ActState.Stopping THEN
      IF me.heapState.inCritical # 0 THEN
        me.state := ActState.Started;
        RETURN;
      END;
      me.state := ActState.Stopped;
      <*ASSERT me.stacks.context = NIL*>
      me.stacks.context := context;
      me.stacks.bsp := FlushRegisterWindows0 ();
      WITH r = sem_post() DO <*ASSERT r=0*> END;
      REPEAT sigsuspend() UNTIL me.state = ActState.Starting;
      me.stacks.context := NIL;
      me.state := ActState.Started;
      WITH r = sem_post() DO <*ASSERT r=0*> END;
    END;
    Cerrno.SetErrno(errno);
  END SignalHandler;

PROCEDURE GetStackState() : ADDRESS =
  VAR
    me := GetActivation();
  BEGIN
    RETURN me.stacks
  END GetStackState;

PROCEDURE GetCurStackBase() : ADDRESS =
  VAR
    stack := LOOPHOLE(GetStackState(),StackState);
  BEGIN
    RETURN stack.stackbase
  END GetCurStackBase;

PROCEDURE DisposeStack(stack : ADDRESS) =
  VAR
    me := GetActivation();
    p : StackState := me.stacks;
    q : StackState;
  BEGIN
    IF NOT CoroutineSupported () THEN RETURN END;
    (* cannot delete the active stack so no need to check the head *)
    q := p;
    p := p.next;
    WHILE p # NIL DO
      IF p = stack THEN
        INC(me.heapState.inCritical);
        q.next := p.next;
        p.next := NIL;
        DEC(me.heapState.inCritical);
        DISPOSE(p);
        RETURN
      END;
      p := p.next
    END;
    <*ASSERT FALSE*>
  END DisposeStack;

PROCEDURE CreateStackState(base : ADDRESS; context : ADDRESS) : ADDRESS =
  (* create a new stack record and place it as the first after the
     active stack record *)
  VAR
    s := NEW(StackState, stackbase := base, context := context);
    me := GetActivation();
  BEGIN
    <* ASSERT CoroutineSupported () *>
    <* ASSERT NOT IA64 () *> (* regbottom not initialized *)
    INC(me.heapState.inCritical);
    s.next := me.stacks.next;
    me.stacks.next := s;
    DEC(me.heapState.inCritical);
    RETURN s
  END CreateStackState;

PROCEDURE SetCoStack(toStackP    : ADDRESS;
                     topOfStack  : ADDRESS
  ) =
  (* called on a coroutine switch to record stack state:
     set context of calling coroutine, then swap out stack to the
     target stack *)
  VAR
    me := GetActivation();
    p : StackState := me.stacks;
    q : StackState := NIL;
    toStack := LOOPHOLE(toStackP,StackState);
  BEGIN

    <* ASSERT CoroutineSupported () *>

    IF MSDEBUG THEN
      RTIO.PutText("SetCoStack toStack="); RTIO.PutAddr(toStack);
      RTIO.PutText(" me="); RTIO.PutAddr(me.stacks);
      RTIO.PutText(" equal="); RTIO.PutInt(ORD(me.stacks=toStack));
      RTIO.PutText("\n");
      
      RTIO.PutText("SetCoStack stackbase="); RTIO.PutAddr(me.stacks.stackbase);
      RTIO.PutText(" update="); RTIO.PutAddr(toStack.stackbase);
      RTIO.PutText(" equal="); RTIO.PutInt(ORD(me.stacks.stackbase=toStack.stackbase));
      RTIO.PutText(" topOfStack="); RTIO.PutAddr(topOfStack);

      RTIO.PutText("\n"); RTIO.Flush()
    END;

    (* assert that this is an effective stack swap *)
    <*ASSERT me.stacks # toStack*>

    me.stacks.context := topOfStack;

    (* find to in stacks, remove it from list, put it first *)
    IF p = toStack THEN RETURN END; (* already in right place *)
    q := p;
    p := p.next;
    WHILE p # NIL DO
      IF p = toStack THEN
        (* delete it from list *)
        q.next := p.next;

        (* move it to the front of list *)
        p.next := me.stacks;
        me.stacks := p;
        RETURN (* and we're done *)
      END;
      q := p;
      p := p.next
    END;
    <*ASSERT FALSE*> (* couldnt find stack *)
  END SetCoStack;

(*----------------------------------------------------------- misc. stuff ---*)

PROCEDURE MyId (): Id RAISES {} =
  VAR me := GetActivation();
  BEGIN
    IF me = NIL
      THEN RETURN 0
      ELSE RETURN me.slot;
    END;
  END MyId;

PROCEDURE MyFPState (): UNTRACED REF FloatMode.ThreadState =
  VAR me := GetActivation();
  BEGIN
    RETURN ADR(me.floatState);
  END MyFPState;

PROCEDURE MyHeapState (): UNTRACED REF RTHeapRep.ThreadState =
  VAR me := GetActivation();
  BEGIN
    RETURN ADR(me.heapState);
  END MyHeapState;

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

PROCEDURE DieI (lineno: INTEGER; i: INTEGER) =
  BEGIN
    RTError.MsgI (ThisFile(), lineno, "Thread client error: ", i);
  END DieI;

(*------------------------------------------------------ ShowThread hooks ---*)

VAR
  perfW : RTPerfTool.Handle;
  perfOn: BOOLEAN := FALSE;     (* LL = perfMu *)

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
  VAR
    e := ThreadEvent.T {kind := TE.Changed, id := MyId(), state := s};
  BEGIN
    WITH r = pthread_mutex_lock(perfMu) DO <*ASSERT r=0*> END;
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    WITH r = pthread_mutex_unlock(perfMu) DO <*ASSERT r=0*> END;
  END PerfChanged;

PROCEDURE PerfDeleted () =
  VAR
    e := ThreadEvent.T {kind := TE.Deleted, id := MyId()};
  BEGIN
    WITH r = pthread_mutex_lock(perfMu) DO <*ASSERT r=0*> END;
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    WITH r = pthread_mutex_unlock(perfMu) DO <*ASSERT r=0*> END;
  END PerfDeleted;

PROCEDURE PerfRunning () =
  VAR
    e := ThreadEvent.T {kind := TE.Running, id := MyId()};
  BEGIN
    WITH r = pthread_mutex_lock(perfMu) DO <*ASSERT r=0*> END;
      perfOn := RTPerfTool.Send (perfW, ADR (e), EventSize);
    WITH r = pthread_mutex_unlock(perfMu) DO <*ASSERT r=0*> END;
  END PerfRunning;

(*-------------------------------------------------------- Initialization ---*)

PROCEDURE InitWithStackBase (stackbase: ADDRESS) =
(* Initialize the first thread, that is not created by ThreadPThread.Fork
 * Other threads are initialized otherwise.
 *)
  VAR
    self: T;
    me: Activation;
  BEGIN
    InitC();

    me := NEW(Activation,
              mutex := pthread_mutex_new(),
              cond := pthread_cond_new());
    IF CoroutineSupported () THEN
      me.stacks := NEW (StackState);
    ELSE
      me.stacks := ADR (me.stack);
    END;
    InitActivations(me);
    me.stacks.regbottom := FlushRegisterWindows0 (); (* bottom of IA64 register growup stack *)
    me.stacks.stackbase := stackbase;
    IF me.mutex = NIL OR me.cond = NIL THEN
      Die(ThisLine(), "Thread initialization failed.");
    END;
    self := NEW(T, act := me, closure := NIL, join := NIL);
    me.slot := AssignSlot(self);

    joinMu := NEW(MUTEX);

    PerfStart();
    IF perfOn THEN PerfRunning() END;
    IF RTParams.IsPresent("backgroundgc") THEN
      RTCollectorSRC.StartBackgroundCollection();
    END;
    IF RTParams.IsPresent("foregroundgc") THEN
      RTCollectorSRC.StartForegroundCollection();
    END;
  END InitWithStackBase;

PROCEDURE Init ()=
  VAR r: INTEGER;
  BEGIN
    r := RTProcess.RegisterForkHandlers(AtForkPrepareInFork,
                                        AtForkParent,
                                        AtForkChild);
    IF r # 0 THEN DieI(ThisLine(), r) END;
    InitWithStackBase(ADR(r)); (* not quite accurate but hopefully ok *)
  END Init;

PROCEDURE PThreadLockMutex(mutex: pthread_mutex_t; line: INTEGER) =
  BEGIN
    IF mutex # NIL THEN
      WITH r = pthread_mutex_lock(mutex) DO
        IF r # 0 THEN DieI(line, r) END;
      END;
    END;
  END PThreadLockMutex;

PROCEDURE PThreadUnlockMutex(mutex: pthread_mutex_t;  line: INTEGER) =
  BEGIN
    IF mutex # NIL THEN
      WITH r = pthread_mutex_unlock(mutex) DO
        IF r # 0 THEN DieI(line, r) END;
      END;
    END;
  END PThreadUnlockMutex;

PROCEDURE AtForkPrepare() =
  VAR me := GetActivation();
      act: Activation;
  BEGIN
    PThreadLockMutex(slotsMu, ThisLine());
    PThreadLockMutex(perfMu, ThisLine());
    PThreadLockMutex(initMu, ThisLine()); (* InitMutex => RegisterFinalCleanup => LockHeap *)
    LockHeap();
    PThreadLockMutex(activeMu, ThisLine()); (* LockHeap => SuspendOthers => activeMu *)
    (* Walk activations and lock all threads.
     * NOTE: We have initMu, activeMu, so slots won't change, conditions and
     * mutexes won't be initialized on-demand.
     *)
    act := me;
    REPEAT
      PThreadLockMutex(act.mutex, ThisLine());
      act := act.next;
    UNTIL act = me;
  END AtForkPrepare;

(* Solaris suspends/defers signals during fork handlers.
 * This leads to deadlock if fork and collection happen
 * at about the same time. The collector has the heap lock
 * and the forker blocks getting it, and will not suspend.
 * To solve this, on Solaris, run AtForkPrepare outside of
 * fork. This is ok as long as fork is called within
 * m3core (RTProcess.Fork). It is not ok if fork is called
 * in external code, unless followed by exec; that leads
 * to corrupt locks and state.
 * See https://github.com/illumos/illumos-gate/blob/b89fc615f42c703d6100c78de04791708d190e5e/usr/src/lib/libc/port/threads/scalls.c#L194
 * The deadlock is AtForkPrepare blocking in LockHeap while collector
 * blocks holding LockHeap waiting for forker to suspend.
 * Solution: Cooperative suspend instead of preemptive suspend, does not solve
 * it on its own, as blocking in LockHeap will not poll
 * Solution: spawn instead of fork+exec, does not solve it on its own, because
 * the fork the handlers are for fork without exec. If there is no fork
 * exec, just fork with exec, then the handlers are not needed as the exec
 * child will not inherit the corrupt locks and state.
 *)
PROCEDURE AtForkPrepareInFork() =
  BEGIN
   IF NOT Solaris() THEN
     AtForkPrepare();
   END;
 END AtForkPrepareInFork;

PROCEDURE AtForkPrepareOutsideFork() =
  BEGIN
   IF Solaris() THEN
     AtForkPrepare();
   END;
 END AtForkPrepareOutsideFork;

PROCEDURE AtForkParent() =
  VAR me := GetActivation();
      act: Activation;
  BEGIN
    act := me;
    REPEAT
      PThreadUnlockMutex(act.mutex, ThisLine());
      act := act.next;
    UNTIL act = me;
    PThreadUnlockMutex(activeMu, ThisLine());
    UnlockHeap();
    PThreadUnlockMutex(initMu, ThisLine());
    PThreadUnlockMutex(perfMu, ThisLine());
    PThreadUnlockMutex(slotsMu, ThisLine());
  END AtForkParent;

PROCEDURE AtForkChild() =
  VAR me := GetActivation();
      act: Activation;
  BEGIN
    act := me;
    LOOP
      PThreadUnlockMutex(act.mutex, ThisLine());
      act := act.next;
      IF act = me THEN EXIT END;
      slots [act.slot] := NIL;
      act.slot := 0;
    END;
    PThreadUnlockMutex(activeMu, ThisLine());
    UnlockHeap();
    PThreadUnlockMutex(initMu, ThisLine());
    PThreadUnlockMutex(perfMu, ThisLine());
    PThreadUnlockMutex(slotsMu, ThisLine());
  END AtForkChild;

(*------------------------------------------------------------- collector ---*)
(* These procedures provide synchronization primitives for the allocator
   and collector. *)

VAR
  holder: Activation;
  inCritical := 0;

PROCEDURE LockHeap () =
  VAR me := GetActivation();
  BEGIN
    IF holder # me THEN
      WITH r = pthread_mutex_lock(heapMu) DO <*ASSERT r=0*> END;
      holder := me;
    END;
    INC(inCritical);
  END LockHeap;

PROCEDURE UnlockHeap () =
  VAR me := GetActivation();
  BEGIN
    <*ASSERT holder=me*>
    DEC(inCritical);
    IF inCritical = 0 THEN
      holder := NIL;
      WITH r = pthread_mutex_unlock(heapMu) DO <*ASSERT r=0*> END;
    END;
  END UnlockHeap;

PROCEDURE WaitHeap () =
  VAR me := GetActivation();
  BEGIN
    <*ASSERT holder=me*>
    DEC(inCritical);
    <*ASSERT inCritical = 0*>
    holder := NIL;
    WITH r = pthread_cond_wait(heapCond, heapMu) DO <*ASSERT r=0*> END;
    holder := me;
    <*ASSERT inCritical = 0*>
    INC(inCritical);
  END WaitHeap;

PROCEDURE BroadcastHeap () =
  BEGIN
    WITH r = pthread_cond_broadcast(heapCond) DO <*ASSERT r=0*> END;
  END BroadcastHeap;

(*--------------------------------------------- exception handling support --*)

PROCEDURE GetCurrentHandlers (): ADDRESS =
  VAR me := GetActivation();
  BEGIN
    RETURN me.frame;
  END GetCurrentHandlers;

PROCEDURE SetCurrentHandlers (h: ADDRESS) =
  VAR me := GetActivation();
  BEGIN
    me.frame := h;
  END SetCurrentHandlers;

PROCEDURE MyRaising (): UNTRACED REF RaisingSlot =
  VAR me := GetActivation();
  BEGIN
    RETURN ADR(me.raising);
  END MyRaising;

(*RTHooks.PushEFrame*)
PROCEDURE PushEFrame (frame: ADDRESS) =
  TYPE Frame = UNTRACED REF RECORD next: ADDRESS END;
  VAR
    me := GetActivation();
    f: Frame := frame;
  BEGIN
    f.next := me.frame;
    me.frame := f;
  END PushEFrame;

(*RTHooks.PopEFrame*)
PROCEDURE PopEFrame (frame: ADDRESS) =
  VAR me := GetActivation();
  BEGIN
    me.frame := frame;
  END PopEFrame;

PROCEDURE IncInCritical() =
  VAR
    me := GetActivation();
  BEGIN
    INC(me.heapState.inCritical)
  END IncInCritical;

PROCEDURE DecInCritical() =
  VAR
    me := GetActivation();
  BEGIN
    DEC(me.heapState.inCritical)
  END DecInCritical;
  
VAR DEBUG := RTParams.IsPresent("debugthreads");
VAR MSDEBUG := RTParams.IsPresent("debugmultistackgc");
  
(* SchedulerPThread support *)

PROCEDURE Handle (thread: T): pthread_t RAISES {SchedE} =
  (* LL = slotsMu, which keeps the thread from finishing, and its handle
     valid, while the caller uses the handle *)
  BEGIN
    IF thread.act = NIL THEN RAISE SchedE(Uerror.ESRCH) END;
    RETURN thread.act.handle;
  END Handle;

PROCEDURE SetSchedParams(thread : T; policy : PolicyT; priority : PriorityT) RAISES {SchedE} =
  VAR  
    param : sched_param_t;
    ret : INTEGER;
  BEGIN
    param.sched_priority := priority;
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    TRY
      ret := pthread_setschedparam(Handle(thread), ORD(policy), param);
    FINALLY
      WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    END;
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;
  END SetSchedParams;

PROCEDURE GetSchedParams(thread : T; VAR policy : PolicyT; VAR priority : PriorityT) RAISES{SchedE} =
  VAR
   apolicy,ret : int;
   param : sched_param_t; 
  BEGIN
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    TRY
      ret := pthread_getschedparam(Handle(thread), apolicy, param);
    FINALLY
      WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    END;
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;  
    policy := VAL(apolicy,PolicyT);
    priority := param.sched_priority;  
  END GetSchedParams;

PROCEDURE SetSchedPriority(thread : T; priority : PriorityT) RAISES {SchedE} =
  VAR ret : INTEGER;
  BEGIN
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    TRY
      ret := pthread_setschedprio(Handle(thread), priority);
    FINALLY
      WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    END;
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;  
  END SetSchedPriority;

PROCEDURE SetPriorityCeiling(mu : Mutex; prioCeiling : PriorityT; VAR oldCeiling : PriorityT) RAISES {SchedE} =
  VAR
    oldCeil : int;
    ret : INTEGER;  
  BEGIN
    IF mu.mutex = NIL THEN InitMutex(mu.mutex, mu, CleanMutex) END;
    ret := pthread_mutex_setprioceiling(mu.mutex, prioCeiling, oldCeil);
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;
    oldCeiling := oldCeil;
  END SetPriorityCeiling;

PROCEDURE GetPriorityCeiling(mu : Mutex) : PriorityT RAISES {SchedE} =
  VAR 
    ret : INTEGER;  
    prioC : int;
    prioCeiling : PriorityT;  
  BEGIN
    IF mu.mutex = NIL THEN InitMutex(mu.mutex, mu, CleanMutex) END;
    ret := pthread_mutex_getprioceiling(mu.mutex, prioC);
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;  
    prioCeiling := prioC;
    RETURN prioCeiling;
  END GetPriorityCeiling;

PROCEDURE SetAffinity(thread : T; cpuSet : CpuSetT) RAISES {SchedE} =
  VAR
    allocSize,ret : int;
    cpus : cpu_set_t;
    numCores : CARDINAL;
  BEGIN
    numCores := GetConfiguredCores();
    cpus := alloc_cpuset(numCores, allocSize);
    zero_cpuset(allocSize, cpus);
   
    FOR i := 0 TO numCores - 1 DO
      IF i IN cpuSet THEN
        add_core_to_cpuset(i, allocSize, cpus);
      END;
    END;
    
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    TRY
      ret := pthread_setaffinity_np(Handle(thread), allocSize, cpus);
    FINALLY
      WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    END;
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;  
    free_cpuset(cpus);
  END SetAffinity;

PROCEDURE GetAffinity(thread : T) : CpuSetT RAISES{SchedE} =
  VAR
    allocSize,ret : int;
    cpus : cpu_set_t;
    numCores : CARDINAL;
    cpuSet : CpuSetT;  
  BEGIN
    numCores := GetConfiguredCores();
    cpus := alloc_cpuset(numCores, allocSize);
    zero_cpuset(allocSize, cpus);
 
    WITH r = pthread_mutex_lock(slotsMu) DO <*ASSERT r=0*> END;
    TRY
      ret := pthread_getaffinity_np(Handle(thread), allocSize, cpus);
    FINALLY
      WITH r = pthread_mutex_unlock(slotsMu) DO <*ASSERT r=0*> END;
    END;
    IF ret # 0 THEN
      RAISE SchedE(ret);
    END;
  
    cpuSet := CpuSetT{};  
    FOR i := 0 TO numCores - 1 DO
      IF in_cpuset(i,allocSize,cpus) > 0 THEN
        cpuSet := cpuSet + CpuSetT{i};
      END;
    END;
    free_cpuset(cpus);  
    RETURN cpuSet;
  END GetAffinity;

PROCEDURE GetSchedMaxPriority(policy : PolicyT) : PriorityT =
  BEGIN
    RETURN max_priority(ORD(policy));
  END GetSchedMaxPriority;

PROCEDURE GetSchedMinPriority(policy : PolicyT) : PriorityT =
  BEGIN
    RETURN min_priority(ORD(policy));
  END GetSchedMinPriority;

PROCEDURE GetConfiguredCores() : CARDINAL =
  BEGIN
    RETURN get_conf_cores();
  END GetConfiguredCores;

PROCEDURE GetOnlineCores() : CARDINAL =
  BEGIN
    RETURN get_online_cores();
  END GetOnlineCores;

BEGIN
END ThreadPThread.
