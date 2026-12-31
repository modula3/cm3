(* Litmus tests of the memory orders of the Atomic interfaces.  Two
   threads race through many rounds of a small program, each round on
   fresh locations, and the outcomes that the orders forbid are counted;
   every count must be 0.  p418 checks the values the operations return;
   this checks that the orders order.

   A back end that dropped an order (made a Release store relaxed, left
   out a fence) would still pass p418.  Here it shows as a forbidden
   outcome: on ARM64, where the hardware reorders, for any of them; on
   x86, which reorders only a store with a later load, for the store
   buffering tests and for whatever the compiler itself reorders.

   With an argument (a number of rounds), the program also runs the
   same shapes with weaker orders, for which the outcome is allowed, and
   prints how often it was seen.  That shows the tests can see a
   reordering at all on the machine; those counts vary from run to run
   and are not part of the expected output. *)

MODULE Main;

IMPORT IO, Fmt, Params, Scan, Thread, Scheduler;
IMPORT AtomicInteger AS AI;
FROM AtomicInteger IMPORT Order;

<* FATAL ANY *>

TYPE
  Test = { MP, MPFence, MPSwapOr, MPIncCas, SB, SBFence, SBRmw, LB,
           (* weaker orders: the outcome is allowed *)
           MPRelaxed, SBAcqRel, SBRelaxed, LBRelaxed };

CONST
  Name = ARRAY Test OF TEXT {
    "message passing, Release store, Acquire load",
    "message passing, Relaxed with Release and Acquire fences",
    "message passing, Release Swap, Acquire FetchOr",
    "message passing, Release FetchInc, Acquire CompareSwap",
    "store buffering, Sequential",
    "store buffering, Relaxed with Sequential fences",
    "store buffering, AcquireRelease Swap and FetchOr",
    "load buffering, Acquire load, Release store",
    "message passing, Relaxed",
    "store buffering, Release store, Acquire load",
    "store buffering, Relaxed",
    "load buffering, Relaxed" };
  LastStrong = Test.LB;
  Stagger = 64;

VAR
  rounds := 200000;
  x, y: REF ARRAY OF AI.T;           (* fresh locations for each round *)
  a, b: REF ARRAY OF INTEGER;        (* what the threads read *)
  arrive: AI.T;                      (* the barrier that starts a round *)

PROCEDURE Barrier (round: INTEGER; id: [0 .. 1]) =
  (* Both threads arrive before either starts round "round".  The thread
     that arrives last leaves first, by about the time it takes the other
     to see it arrive; each then waits a little, a different amount in
     each round, so that over the rounds the two start at every offset
     within that skew, and the operations of the round overlap. *)
  VAR target := 2 * (round + 1);  spins := 0;  delay: INTEGER;
  BEGIN
    EVAL AI.FetchInc (arrive);
    WHILE AI.Load (arrive, Order.Acquire) < target DO
      INC (spins);
      IF spins > 10000 THEN Scheduler.Yield (); spins := 0; END;
    END;
    IF id = 0 THEN delay := round MOD Stagger;
    ELSE delay := (round DIV Stagger) MOD Stagger;
    END;
    FOR k := 1 TO delay DO EVAL AI.Load (arrive, Order.Relaxed) END;
  END Barrier;

TYPE
  Worker = Thread.Closure OBJECT
    test: Test;
    id: [0 .. 1];
  OVERRIDES
    apply := Run;
  END;

PROCEDURE Run (self: Worker): REFANY =
  VAR e: INTEGER;
  BEGIN
    FOR i := 0 TO rounds - 1 DO
      Barrier (i, self.id);
      WITH vx = x[i], vy = y[i] DO
        IF self.id = 0 THEN
          CASE self.test OF
          | Test.MP =>
              AI.Store (vx, 1, Order.Relaxed);
              AI.Store (vy, 1, Order.Release);
          | Test.MPFence =>
              AI.Store (vx, 1, Order.Relaxed);
              AI.Fence (Order.Release);
              AI.Store (vy, 1, Order.Relaxed);
          | Test.MPSwapOr =>
              AI.Store (vx, 1, Order.Relaxed);
              EVAL AI.Swap (vy, 1, Order.Release);
          | Test.MPIncCas =>
              AI.Store (vx, 1, Order.Relaxed);
              EVAL AI.FetchInc (vy, 1, Order.Release);
          | Test.MPRelaxed =>
              AI.Store (vx, 1, Order.Relaxed);
              AI.Store (vy, 1, Order.Relaxed);
          | Test.SB =>
              AI.Store (vx, 1, Order.Sequential);
              a[i] := AI.Load (vy, Order.Sequential);
          | Test.SBFence =>
              AI.Store (vx, 1, Order.Relaxed);
              AI.Fence (Order.Sequential);
              a[i] := AI.Load (vy, Order.Relaxed);
          | Test.SBRmw =>
              EVAL AI.Swap (vx, 1, Order.AcquireRelease);
              a[i] := AI.FetchOr (vy, 0, Order.AcquireRelease);
          | Test.SBAcqRel =>
              AI.Store (vx, 1, Order.Release);
              a[i] := AI.Load (vy, Order.Acquire);
          | Test.SBRelaxed =>
              AI.Store (vx, 1, Order.Relaxed);
              a[i] := AI.Load (vy, Order.Relaxed);
          | Test.LB =>
              a[i] := AI.Load (vx, Order.Acquire);
              AI.Store (vy, 1, Order.Release);
          | Test.LBRelaxed =>
              a[i] := AI.Load (vx, Order.Relaxed);
              AI.Store (vy, 1, Order.Relaxed);
          END;
        ELSE
          CASE self.test OF
          | Test.MP =>
              a[i] := AI.Load (vy, Order.Acquire);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.MPFence =>
              a[i] := AI.Load (vy, Order.Relaxed);
              AI.Fence (Order.Acquire);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.MPSwapOr =>
              a[i] := AI.FetchOr (vy, 0, Order.Acquire);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.MPIncCas =>
              (* Succeeds, or fails and writes back what it saw: either
                 way e is the value of y it read. *)
              e := 1;
              EVAL AI.CompareSwap (vy, e, 1, Order.Acquire, Order.Acquire);
              a[i] := e;
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.MPRelaxed =>
              a[i] := AI.Load (vy, Order.Relaxed);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.SB =>
              AI.Store (vy, 1, Order.Sequential);
              b[i] := AI.Load (vx, Order.Sequential);
          | Test.SBFence =>
              AI.Store (vy, 1, Order.Relaxed);
              AI.Fence (Order.Sequential);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.SBRmw =>
              EVAL AI.Swap (vy, 1, Order.AcquireRelease);
              b[i] := AI.FetchOr (vx, 0, Order.AcquireRelease);
          | Test.SBAcqRel =>
              AI.Store (vy, 1, Order.Release);
              b[i] := AI.Load (vx, Order.Acquire);
          | Test.SBRelaxed =>
              AI.Store (vy, 1, Order.Relaxed);
              b[i] := AI.Load (vx, Order.Relaxed);
          | Test.LB =>
              b[i] := AI.Load (vy, Order.Acquire);
              AI.Store (vx, 1, Order.Release);
          | Test.LBRelaxed =>
              b[i] := AI.Load (vy, Order.Relaxed);
              AI.Store (vx, 1, Order.Relaxed);
          END;
        END;
      END;
    END;
    RETURN NIL;
  END Run;

PROCEDURE Weak (test: Test; i: INTEGER): BOOLEAN =
  (* Is round i's outcome the one the strong orders forbid? *)
  BEGIN
    CASE test OF
    | Test.MP, Test.MPFence, Test.MPSwapOr, Test.MPIncCas, Test.MPRelaxed =>
        (* saw the flag, not the data *)
        RETURN a[i] = 1 AND b[i] = 0;
    | Test.SB, Test.SBFence, Test.SBRmw, Test.SBAcqRel, Test.SBRelaxed =>
        (* neither saw the other's store *)
        RETURN a[i] = 0 AND b[i] = 0;
    | Test.LB, Test.LBRelaxed =>
        (* each saw the store that follows the other's load *)
        RETURN a[i] = 1 AND b[i] = 1;
    END;
  END Weak;

PROCEDURE RunTest (test: Test): INTEGER =
  VAR t0, t1: Thread.T;  n := 0;
  BEGIN
    x := NEW (REF ARRAY OF AI.T, rounds);
    y := NEW (REF ARRAY OF AI.T, rounds);
    a := NEW (REF ARRAY OF INTEGER, rounds);
    b := NEW (REF ARRAY OF INTEGER, rounds);
    FOR i := 0 TO rounds - 1 DO
      AI.Store (x[i], 0, Order.Relaxed);
      AI.Store (y[i], 0, Order.Relaxed);
      a[i] := -1;  b[i] := -1;
    END;
    AI.Store (arrive, 0);
    t0 := Thread.Fork (NEW (Worker, test := test, id := 0));
    t1 := Thread.Fork (NEW (Worker, test := test, id := 1));
    EVAL Thread.Join (t0);
    EVAL Thread.Join (t1);
    FOR i := 0 TO rounds - 1 DO
      IF Weak (test, i) THEN INC (n) END;
    END;
    RETURN n;
  END RunTest;

BEGIN
  IF Params.Count > 1 THEN
    rounds := Scan.Int (Params.Get (1));
  END;
  FOR t := FIRST (Test) TO LastStrong DO
    WITH n = RunTest (t) DO
      IF n = 0 THEN
        IO.Put ("ok    " & Name[t] & "\n");
      ELSE
        IO.Put ("FAIL  " & Name[t] & ": forbidden outcome in " & Fmt.Int (n)
                  & " of " & Fmt.Int (rounds) & " rounds\n");
      END;
    END;
  END;
  IF Params.Count > 1 THEN
    FOR t := VAL (ORD (LastStrong) + 1, Test) TO LAST (Test) DO
      IO.Put ("      " & Name[t] & ": allowed outcome in "
                & Fmt.Int (RunTest (t)) & " of " & Fmt.Int (rounds) & "\n");
    END;
  END;
END Main.
