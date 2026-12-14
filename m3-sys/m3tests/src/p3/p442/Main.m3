(* Thread.Condition: Signal, Broadcast, Wait and AlertWait, with Alert
   arriving at waiting threads.  Every waiter waits in the usual loop,
   WHILE tokens = 0 ... DO Wait END, and takes one token when it ends, so
   a Signal that woke nobody leaves a waiter blocked with a token
   waiting for it: a watchdog then reports the hang and the program
   exits, rather than hanging the test run.  Alerted must be raised only
   in a thread that was alerted and is in AlertWait, and every Alert
   must be accounted for: raised as Alerted, or still pending when the
   thread finishes.

   A waiter that is alerted while it waits must raise Alerted, even if
   it was signalled too (Thread.i3: "if the thread is marked alerted at
   the time of call or sometime during the wait, lock m and raise
   Alerted"); the signal is then used up, as in SRC's ThreadPosix. *)

MODULE Main;

IMPORT IO, Fmt, Thread, Process, Scheduler;

CONST
  N = 16;            (* waiters in each part *)
  BothRounds = 200;  (* rounds of an alert and a signal together *)
  MixTokens = 3000;  (* tokens handed one at a time in the mix *)

TYPE
  Waiter = Thread.Closure OBJECT
    alertable := TRUE;
    order := -1;          (* place in the condition's queue *)
    consumed := 0;
    raised := FALSE;      (* AlertWait raised Alerted *)
    pendingAtEnd := FALSE (* TestAlert at the end *)
  OVERRIDES
    apply := WaitOnce;
  END;

  Consumer = Thread.Closure OBJECT
    id: INTEGER;
  OVERRIDES
    apply := Consume;
  END;

VAR
  m := NEW(MUTEX);
  c := NEW(Thread.Condition);        (* the condition under test *)
  changed := NEW(Thread.Condition);  (* the main thread waits here *)
  tokens := 0;
  done := FALSE;
  entered, finished: INTEGER := 0;
  failures := 0;
  phase := "start";
  allDone := FALSE;

PROCEDURE Fail (msg: TEXT) =
  (* LL = m *)
  BEGIN
    INC(failures);
    IF failures <= 10 THEN IO.Put("  FAIL: " & msg & "\n") END;
  END Fail;

(*--------------------------------------------------- one wait, then done ---*)

PROCEDURE WaitOnce (self: Waiter): REFANY =
  BEGIN
    LOCK m DO
      self.order := entered;
      INC(entered);
      Thread.Broadcast(changed);
      TRY
        WHILE tokens = 0 AND NOT done DO
          IF self.alertable THEN
            Thread.AlertWait(m, c);
          ELSE
            Thread.Wait(m, c);
          END;
        END;
        IF tokens > 0 THEN DEC(tokens); INC(self.consumed) END;
      EXCEPT Thread.Alerted =>
        self.raised := TRUE;
      END;
      self.pendingAtEnd := Thread.TestAlert();
      INC(finished);
      Thread.Broadcast(changed);
    END;
    RETURN NIL;
  END WaitOnce;

TYPE Waiters = ARRAY [0..N-1] OF RECORD w: Waiter; t: Thread.T END;

PROCEDURE Start (VAR ws: Waiters; n: CARDINAL; alertable: BOOLEAN) =
  (* Fork n waiters and return once all of them wait on c. *)
  BEGIN
    LOCK m DO
      tokens := 0; done := FALSE; entered := 0; finished := 0;
    END;
    FOR i := 0 TO n - 1 DO
      ws[i].w := NEW(Waiter, alertable := alertable);
      ws[i].t := Thread.Fork(ws[i].w);
    END;
    LOCK m DO
      WHILE entered < n DO Thread.Wait(m, changed) END;
    END;
  END Start;

PROCEDURE AwaitFinished (n: CARDINAL) =
  (* LL = m *)
  BEGIN
    WHILE finished < n DO Thread.Wait(m, changed) END;
  END AwaitFinished;

PROCEDURE JoinAll (READONLY ws: Waiters; n: CARDINAL) =
  BEGIN
    FOR i := 0 TO n - 1 DO EVAL Thread.Join(ws[i].t) END;
  END JoinAll;

PROCEDURE Report (name: TEXT; before: INTEGER) =
  BEGIN
    IF failures = before THEN IO.Put(name & ": ok\n") END;
  END Report;

PROCEDURE CheckEach (READONLY ws: Waiters; n: CARDINAL;
                     consumed: INTEGER; raised, pending: BOOLEAN) =
  BEGIN
    LOCK m DO
      FOR i := 0 TO n - 1 DO
        WITH w = ws[i].w DO
          IF w.consumed # consumed OR w.raised # raised
             OR w.pendingAtEnd # pending THEN
            Fail("waiter " & Fmt.Int(i) & ": consumed " & Fmt.Int(w.consumed)
                 & ", raised " & Fmt.Bool(w.raised)
                 & ", alert pending " & Fmt.Bool(w.pendingAtEnd));
          END;
        END;
      END;
    END;
  END CheckEach;

PROCEDURE Signals () =
  (* N signals, each to a queued waiter: each must wake one. *)
  VAR ws: Waiters; f := failures;
  BEGIN
    phase := "signals, holding the mutex";
    Start(ws, N, alertable := TRUE);
    LOCK m DO
      FOR i := 1 TO N DO INC(tokens); Thread.Signal(c) END;
      AwaitFinished(N);
    END;
    JoinAll(ws, N);
    CheckEach(ws, N, 1, FALSE, FALSE);
    Report("signal " & Fmt.Int(N) & " waiters, holding the mutex", f);

    f := failures;
    phase := "signals, one at a time";
    Start(ws, N, alertable := FALSE);
    FOR i := 1 TO N DO
      LOCK m DO INC(tokens); Thread.Signal(c) END;
      Scheduler.Yield();
    END;
    LOCK m DO AwaitFinished(N) END;
    JoinAll(ws, N);
    CheckEach(ws, N, 1, FALSE, FALSE);
    Report("signal " & Fmt.Int(N) & " waiters, one at a time", f);
  END Signals;

PROCEDURE Broadcasts () =
  VAR ws: Waiters; f := failures;
  BEGIN
    phase := "broadcast";
    Start(ws, N, alertable := TRUE);
    LOCK m DO
      tokens := N;
      Thread.Broadcast(c);
      AwaitFinished(N);
    END;
    JoinAll(ws, N);
    CheckEach(ws, N, 1, FALSE, FALSE);
    Report("broadcast to " & Fmt.Int(N) & " waiters", f);
  END Broadcasts;

PROCEDURE Alerts () =
  VAR ws: Waiters; f := failures;
  BEGIN
    phase := "alerts";
    Start(ws, N, alertable := TRUE);
    LOCK m DO
      FOR i := 0 TO N - 1 DO Thread.Alert(ws[i].t) END;
      AwaitFinished(N);
    END;
    JoinAll(ws, N);
    CheckEach(ws, N, 0, TRUE, FALSE);
    Report("alert " & Fmt.Int(N) & " waiters in AlertWait", f);

    (* An alert does not end Wait; it stays pending. *)
    f := failures;
    phase := "alerts to Wait";
    Start(ws, N, alertable := FALSE);
    LOCK m DO
      FOR i := 0 TO N - 1 DO Thread.Alert(ws[i].t) END;
    END;
    Scheduler.Yield();
    LOCK m DO
      IF finished # 0 THEN Fail("Wait ended by an alert") END;
      tokens := N;
      Thread.Broadcast(c);
      AwaitFinished(N);
    END;
    JoinAll(ws, N);
    CheckEach(ws, N, 1, FALSE, TRUE);
    Report("alert " & Fmt.Int(N) & " waiters in Wait", f);
  END Alerts;

PROCEDURE Both () =
  (* Two waiters queued; the first is alerted and one signal is sent,
     both before either runs.  The first must raise Alerted, its alert
     taken.  The signal went to it or, if its alert removed it from the
     queue first, to the other waiter; the token is taken by the other
     once all are released. *)
  VAR ws: Waiters; f := failures; head: Waiter; total: INTEGER;
  BEGIN
    phase := "alert and signal together";
    FOR r := 1 TO BothRounds DO
      Start(ws, 2, alertable := TRUE);
      LOCK m DO
        IF ws[0].w.order = 0 THEN head := ws[0].w ELSE head := ws[1].w END;
        FOR i := 0 TO 1 DO
          IF ws[i].w = head THEN Thread.Alert(ws[i].t) END;
        END;
        INC(tokens);
        Thread.Signal(c);
        WHILE tokens > 0 AND NOT head.raised DO
          Thread.Wait(m, changed);
        END;
        done := TRUE;
        Thread.Broadcast(c);
        AwaitFinished(2);
        total := ws[0].w.consumed + ws[1].w.consumed;
        IF total # 1 THEN
          Fail("round " & Fmt.Int(r) & ": " & Fmt.Int(total) & " tokens taken");
        END;
        IF NOT head.raised OR head.pendingAtEnd OR head.consumed # 0 THEN
          Fail("round " & Fmt.Int(r) & ": alerted waiter raised Alerted "
               & Fmt.Bool(head.raised) & ", alert pending after "
               & Fmt.Bool(head.pendingAtEnd) & ", tokens taken "
               & Fmt.Int(head.consumed));
        END;
        FOR i := 0 TO 1 DO
          WITH w = ws[i].w DO
            IF w # head AND (w.raised OR w.pendingAtEnd) THEN
              Fail("round " & Fmt.Int(r) & ": the other waiter saw an alert");
            END;
          END;
        END;
      END;
      JoinAll(ws, 2);
    END;
    Report("alert and signal together, " & Fmt.Int(BothRounds) & " rounds", f);
  END Both;

(*-------------------------------------------------------------- the mix ---*)

VAR (* LL = m *)
  consumed := 0;
  pending, fin: ARRAY [0..N-1] OF BOOLEAN;
  sent, raised, pendingEnd: INTEGER := 0;

PROCEDURE Consume (self: Consumer): REFANY =
  BEGIN
    LOCK m DO
      INC(entered);
      Thread.Broadcast(changed);
      LOOP
        TRY
          WHILE tokens = 0 AND NOT done DO Thread.AlertWait(m, c) END;
          IF tokens = 0 THEN EXIT END;
          DEC(tokens);
          INC(consumed);
          Thread.Broadcast(changed);
        EXCEPT Thread.Alerted =>
          IF NOT pending[self.id] THEN Fail("Alerted without an Alert") END;
          pending[self.id] := FALSE;
          INC(raised);
        END;
      END;
      IF Thread.TestAlert() THEN
        IF NOT pending[self.id] THEN Fail("an alert pending without an Alert") END;
        pending[self.id] := FALSE;
        INC(pendingEnd);
      END;
      fin[self.id] := TRUE;
      INC(finished);
      Thread.Broadcast(changed);
    END;
    RETURN NIL;
  END Consume;

TYPE Alerter = Thread.Closure OBJECT
    ts: REF ARRAY OF Thread.T;
  OVERRIDES
    apply := AlertSome;
  END;

PROCEDURE AlertSome (self: Alerter): REFANY =
  VAR i := 0;
  BEGIN
    LOOP
      LOCK m DO
        IF done THEN EXIT END;
        IF NOT pending[i] AND NOT fin[i] THEN
          pending[i] := TRUE;
          INC(sent);
          Thread.Alert(self.ts[i]);
        END;
      END;
      i := (i + 7) MOD N;
      Scheduler.Yield();
    END;
    RETURN NIL;
  END AlertSome;

PROCEDURE Mix () =
  (* N consumers in AlertWait take tokens handed out one at a time with
     Signal (every tenth with Broadcast), while another thread alerts them. *)
  VAR ts := NEW(REF ARRAY OF Thread.T, N); a: Thread.T; f := failures;
  BEGIN
    phase := "mix";
    LOCK m DO
      tokens := 0; done := FALSE; entered := 0; finished := 0;
      FOR i := 0 TO N - 1 DO pending[i] := FALSE; fin[i] := FALSE END;
    END;
    FOR i := 0 TO N - 1 DO ts[i] := Thread.Fork(NEW(Consumer, id := i)) END;
    a := Thread.Fork(NEW(Alerter, ts := ts));
    FOR k := 1 TO MixTokens DO
      LOCK m DO
        WHILE tokens > 0 DO Thread.Wait(m, changed) END;
        INC(tokens);
        IF k MOD 10 = 0 THEN Thread.Broadcast(c) ELSE Thread.Signal(c) END;
      END;
    END;
    LOCK m DO
      WHILE consumed < MixTokens DO Thread.Wait(m, changed) END;
      done := TRUE;
      Thread.Broadcast(c);
      AwaitFinished(N);
    END;
    EVAL Thread.Join(a);
    FOR i := 0 TO N - 1 DO EVAL Thread.Join(ts[i]) END;
    LOCK m DO
      IF consumed # MixTokens THEN
        Fail(Fmt.Int(consumed) & " tokens taken of " & Fmt.Int(MixTokens));
      END;
      IF sent # raised + pendingEnd THEN
        Fail(Fmt.Int(sent) & " alerts sent, " & Fmt.Int(raised) & " raised, "
             & Fmt.Int(pendingEnd) & " pending at the end");
      END;
    END;
    Report("mix of " & Fmt.Int(MixTokens) & " tokens, " & Fmt.Int(N)
           & " waiters and alerts", f);
  END Mix;

(*------------------------------------------------------------- watchdog ---*)

TYPE Watchdog = Thread.Closure OBJECT OVERRIDES apply := Watch END;

PROCEDURE Watch (<*UNUSED*> self: Watchdog): REFANY =
  BEGIN
    FOR i := 1 TO 1200 DO
      Thread.Pause(0.05D0);
      IF allDone THEN RETURN NIL END;
    END;
    IO.Put("FAIL: hung in " & phase & "\n");
    Process.Exit(1);
    RETURN NIL;
  END Watch;

BEGIN
  EVAL Thread.Fork(NEW(Watchdog));
  Signals();
  Broadcasts();
  Alerts();
  Both();
  Mix();
  allDone := TRUE;
  IF failures = 0 THEN IO.Put("ok\n") ELSE IO.Put("FAILED\n") END;
END Main.
