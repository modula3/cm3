(* Thread.AlertJoin and alerts.  An AlertJoin that raises Alerted has not
   joined the thread: the thread's result is kept, and the thread may be
   joined again (with AlertJoin or Join), which returns that result.  This
   must hold however the alert and the thread's end fall: before it, or
   at once, when the joiner's wait ends with the thread finished and
   raises Alerted all the same (the alert wins, as in AlertWait).  Until
   the fix, ThreadPThread's and ThreadWin32's XJoin then left the thread
   marked joined, so the result was lost and joining again died with
   "attempt to join with thread twice".

   Every alert is accounted for: it is raised as Alerted, or it is still
   pending when the join returns.  A watchdog turns a hang into a
   failure. *)

MODULE Main;

IMPORT IO, Fmt, Process, Random, Thread;

CONST
  ThenRounds = 50;     (* the alert comes while the thread still runs *)
  TogetherRounds = 1000;  (* the thread alerts its joiner, then ends *)
  Joiners = 8;         (* threads joining at once in the mix *)
  MixRounds = 100;
  MixAlerts = 3 * Joiners;

TYPE
  Worker = Thread.Closure OBJECT
    n: INTEGER;
    joiner: Thread.T := NIL;  (* alert this one... *)
    gated := FALSE;           (* ...and then wait for the gate *)
    waitJoining := FALSE;     (* wait until the joiner is joining first *)
  OVERRIDES
    apply := Work;
  END;

VAR
  m := NEW(MUTEX);
  changed := NEW(Thread.Condition);
  gate := FALSE;      (* LL = m *)
  joining := FALSE;   (* LL = m *)
  failures := 0;      (* LL = m *)
  phase := "start";
  allDone := FALSE;

PROCEDURE Fail (msg: TEXT) =
  BEGIN
    LOCK m DO
      INC(failures);
      IF failures <= 10 THEN IO.Put("  FAIL: " & msg & "\n") END;
    END;
  END Fail;

PROCEDURE Work (self: Worker): REFANY =
  VAR r := NEW(REF INTEGER);
  BEGIN
    r^ := self.n;
    IF self.waitJoining THEN
      LOCK m DO WHILE NOT joining DO Thread.Wait(m, changed) END END;
    END;
    IF self.joiner # NIL THEN Thread.Alert(self.joiner) END;
    IF self.gated THEN
      LOCK m DO WHILE NOT gate DO Thread.Wait(m, changed) END END;
    END;
    RETURN r;
  END Work;

PROCEDURE Check (round: INTEGER; r: REFANY; n: INTEGER) =
  BEGIN
    TYPECASE r OF
    | REF INTEGER (ri) =>
        IF ri^ # n THEN
          Fail("round " & Fmt.Int(round) & ": result " & Fmt.Int(ri^)
               & ", expected " & Fmt.Int(n));
        END;
    ELSE
      Fail("round " & Fmt.Int(round) & ": no result");
    END;
  END Check;

PROCEDURE Report (name: TEXT; before: INTEGER) =
  BEGIN
    IF failures = before THEN IO.Put(name & ": ok\n") END;
  END Report;

(*-------------------------------------------- alert, then the thread ends ---*)

PROCEDURE Then () =
  (* The worker alerts this thread and then waits for the gate, so this
     AlertJoin must raise Alerted.  Opening the gate and joining again,
     alternately with AlertJoin and Join, returns the result. *)
  VAR w: Thread.T; r: REFANY; f := failures; raised: BOOLEAN;
  BEGIN
    phase := "alert, then finish";
    FOR round := 1 TO ThenRounds DO
      LOCK m DO gate := FALSE END;
      w := Thread.Fork(NEW(Worker, n := round, joiner := Thread.Self(),
                           gated := TRUE));
      raised := FALSE;
      TRY
        r := Thread.AlertJoin(w);
        Fail("round " & Fmt.Int(round) & ": AlertJoin returned before the thread ended");
      EXCEPT Thread.Alerted => raised := TRUE;
      END;
      LOCK m DO gate := TRUE; Thread.Broadcast(changed) END;
      IF raised THEN
        IF round MOD 2 = 0 THEN
          r := Thread.Join(w);
        ELSE
          TRY
            r := Thread.AlertJoin(w);
          EXCEPT Thread.Alerted =>
            Fail("round " & Fmt.Int(round) & ": Alerted again, with no alert");
            r := Thread.Join(w);
          END;
        END;
        Check(round, r, round);
      END;
      IF Thread.TestAlert() THEN
        Fail("round " & Fmt.Int(round) & ": an alert still pending");
      END;
    END;
    Report("alert, then finish, " & Fmt.Int(ThenRounds) & " rounds", f);
  END Then;

(*-------------------------------------- the thread alerts its joiner and ends ---*)

PROCEDURE Together () =
  (* The worker alerts this thread and returns at once, so the thread ends
     as the alert reaches AlertJoin.  Either AlertJoin raises Alerted, and
     joining again returns the result, or (the thread ended before AlertJoin
     began) it returns the result with the alert still pending.  In every
     other round the worker first waits until this thread is about to
     join, so that the alert and the thread's end come during the wait. *)
  VAR w: Thread.T; r: REFANY; f := failures; raised, pending: BOOLEAN;
  BEGIN
    phase := "finish and alert together";
    FOR round := 1 TO TogetherRounds DO
      LOCK m DO joining := FALSE END;
      w := Thread.Fork(NEW(Worker, n := round, joiner := Thread.Self(),
                           waitJoining := round MOD 2 = 0));
      LOCK m DO joining := TRUE; Thread.Broadcast(changed) END;
      raised := FALSE;
      r := NIL;
      TRY
        r := Thread.AlertJoin(w);
      EXCEPT Thread.Alerted => raised := TRUE;
      END;
      IF raised THEN
        IF round MOD 4 < 2 THEN
          r := Thread.Join(w);
        ELSE
          TRY
            r := Thread.AlertJoin(w);
          EXCEPT Thread.Alerted =>
            Fail("round " & Fmt.Int(round) & ": Alerted again, with one alert");
            r := Thread.Join(w);
          END;
        END;
      END;
      Check(round, r, round);
      pending := Thread.TestAlert();
      IF raised = pending THEN
        Fail("round " & Fmt.Int(round) & ": Alerted raised " & Fmt.Bool(raised)
             & ", alert pending " & Fmt.Bool(pending));
      END;
    END;
    Report("finish and alert together, " & Fmt.Int(TogetherRounds) & " rounds", f);
  END Together;

(*----------------------------------------------------------------- mix ---*)

TYPE
  Joiner = Thread.Closure OBJECT
    n: INTEGER;
    result: REFANY := NIL;
  OVERRIDES
    apply := JoinWorker;
  END;

PROCEDURE JoinWorker (self: Joiner): REFANY =
  (* Join a worker of its own with AlertJoin, joining again after each
     Alerted, until the result comes. *)
  VAR w := Thread.Fork(NEW(Worker, n := self.n));
  BEGIN
    LOOP
      TRY
        self.result := Thread.AlertJoin(w);
        EXIT;
      EXCEPT Thread.Alerted => (* join again *)
      END;
    END;
    RETURN NIL;
  END JoinWorker;

PROCEDURE Mix () =
  (* Joiners threads each join a worker of their own while this thread
     alerts them at random, so the alerts fall before, during and after
     the workers' ends.  Every joiner must get its worker's result. *)
  VAR
    js: ARRAY [0..Joiners-1] OF Thread.T;
    cl: ARRAY [0..Joiners-1] OF Joiner;
    rnd := NEW(Random.Default).init(fixed := TRUE);
    f := failures;
  BEGIN
    phase := "mix";
    FOR round := 1 TO MixRounds DO
      FOR i := 0 TO Joiners - 1 DO
        cl[i] := NEW(Joiner, n := round * Joiners + i);
        js[i] := Thread.Fork(cl[i]);
      END;
      FOR k := 1 TO MixAlerts DO Thread.Alert(js[rnd.integer(0, Joiners - 1)]) END;
      FOR i := 0 TO Joiners - 1 DO
        EVAL Thread.Join(js[i]);
        Check(round, cl[i].result, round * Joiners + i);
      END;
    END;
    Report(Fmt.Int(Joiners) & " joiners alerted at random, "
           & Fmt.Int(MixRounds) & " rounds", f);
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
  Then();
  Together();
  Mix();
  allDone := TRUE;
  IF failures = 0 THEN IO.Put("ok\n") ELSE IO.Put("FAILED\n") END;
END Main.
