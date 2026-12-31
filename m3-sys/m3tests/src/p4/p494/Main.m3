MODULE Main;
(* The collector's read barrier holds on a machine that reorders memory
   accesses, such as an ARM.

   The program has no data race.  In each round the main thread has N objects
   built, each with a reference to a small one, and starts a collection.  That
   leaves the objects "gray": they have moved, but their fields still refer to
   the small ones' old copies.  Then two threads go through the objects
   together.  The first to load a reference to an object finds it gray, and
   updates its fields before it uses it.  The other, just after, may find that
   done, and must then see the new fields and not the old ones.

   They load the reference by itself in one round, and in the next as part of
   a record, which has a barrier of its own.  In every other pair of rounds the
   main thread finishes the collection while they are at it. *)

IMPORT AtomicInteger, IO, Fmt, RTCollectorSRC, Scheduler, Thread, Time;

CONST
  N      = 1000;
  Rounds = 400;
  Limit  = 5.0D0;  (* seconds, for a slow machine *)
  Magic  = 16_1234567;

TYPE
  Small  = REF RECORD x, y: INTEGER END;
  Object = REF RECORD before: ARRAY [0..23] OF INTEGER;  f: Small;  after: ARRAY [0..23] OF INTEGER END;
  Pair   = RECORD o: Object;  i: INTEGER END;
  Reader = Thread.Closure OBJECT second := FALSE;  wrong := 0 OVERRIDES apply := Read END;

VAR
  all   : REF ARRAY OF Pair;
  round := AtomicInteger.T {0};   (* the round the readers may start; -1: stop *)
  at    := AtomicInteger.T {-1};  (* the object the first reader is at *)
  seen  := AtomicInteger.T {-1};  (* the last one the second has done *)
  done  := AtomicInteger.T {0};   (* readers that have finished the round *)

PROCEDURE Await (READONLY v: AtomicInteger.T;  value: INTEGER) =
  VAR n := 0;
  BEGIN
    WHILE AtomicInteger.Load (v) # value DO
      INC (n);
      IF n MOD 10000 = 0 THEN Scheduler.Yield () END;
    END;
  END Await;

PROCEDURE Fill (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR a := NEW (REF ARRAY OF Pair, N);
  BEGIN
    FOR i := 0 TO N - 1 DO
      a[i].o := NEW (Object, f := NEW (Small, x := Magic, y := i));
      a[i].i := i;
    END;
    all := a;
    RETURN NIL;
  END Fill;

PROCEDURE ByRef (i: INTEGER): BOOLEAN =
  VAR o := all[i].o;  p := o.f;
  BEGIN
    RETURN p.x = Magic AND p.y = i AND all[i].o.f = p;
  END ByRef;

PROCEDURE ByRecord (i: INTEGER): BOOLEAN =
  VAR r := all[i];  p := r.o.f;
  BEGIN
    RETURN p.x = Magic AND p.y = r.i AND all[i].o.f = p;
  END ByRecord;

PROCEDURE Read (r: Reader): REFANY =
  VAR n, k := 0;  spin := AtomicInteger.T {0};  ok: BOOLEAN;
  BEGIN
    LOOP
      INC (n);
      WHILE AtomicInteger.Load (round) # n DO
        IF AtomicInteger.Load (round) = -1 THEN RETURN NIL END;
        INC (k);
        IF k MOD 10000 = 0 THEN Scheduler.Yield () END;
      END;
      FOR i := 0 TO N - 1 DO
        IF r.second THEN
          Await (at, i);
          (* start a little later each time, to meet the first at each step *)
          FOR j := 1 TO (i * 7 + n * 13) MOD 500 DO EVAL AtomicInteger.Load (spin) END;
        ELSE
          AtomicInteger.Store (at, i);
        END;
        IF n MOD 2 = 0 THEN ok := ByRef (i) ELSE ok := ByRecord (i) END;
        IF NOT ok THEN INC (r.wrong) END;
        IF r.second THEN AtomicInteger.Store (seen, i) ELSE Await (seen, i) END;
      END;
      EVAL AtomicInteger.FetchInc (done);
    END;
  END Read;

VAR
  start  := Time.Now ();
  r1     := NEW (Reader);
  r2     := NEW (Reader, second := TRUE);
  t1     := Thread.Fork (r1);
  t2     := Thread.Fork (r2);
  n      := 0;
BEGIN
  WHILE n < Rounds AND Time.Now () - start < Limit DO
    (* another thread builds them, so that none is on this one's stack: an
       object that a stack may refer to does not move *)
    EVAL Thread.Join (Thread.Fork (NEW (Thread.Closure, apply := Fill)));
    RTCollectorSRC.FinishCollection ();
    RTCollectorSRC.StartCollection ();
    AtomicInteger.Store (at, -1);
    AtomicInteger.Store (seen, -1);
    AtomicInteger.Store (done, 0);
    INC (n);
    AtomicInteger.Store (round, n);
    IF n MOD 4 >= 2 THEN RTCollectorSRC.FinishCollection () END;
    Await (done, 2);
    RTCollectorSRC.FinishCollection ();
  END;
  AtomicInteger.Store (round, -1);
  EVAL Thread.Join (t1);
  EVAL Thread.Join (t2);
  IF r1.wrong + r2.wrong = 0 THEN
    IO.Put ("OK\n");
  ELSE
    IO.Put (Fmt.Int (r1.wrong + r2.wrong) & " wrong reads in " & Fmt.Int (n) & " rounds\n");
  END;
END Main.
