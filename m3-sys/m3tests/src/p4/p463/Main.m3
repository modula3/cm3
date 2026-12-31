(* Allocation-site tracing (RTAllocStats) on, while the program allocates
   enough to be collected several times.

   RTAllocStats records sites through RTAllocator.callback, which the
   allocator called for every new traced object, including those that the
   collector allocates for itself while it runs (its Mover, at each flip).
   The callback is the program's code: it loads traced references, and a
   load of a gray one takes the read barrier's slow path, which turns the
   collector on.  Inside the collector that failed the collector's
   assertion that it was off; the assertion's exception allocated, which
   called the callback again, until the stack overflowed.  The allocator
   no longer calls the callback for the collector's own objects.

   On a target without a stack walker, RTAllocStats records nothing, and
   the program checks only that it is not collected into a crash. *)

UNSAFE MODULE Main;
IMPORT RTAllocStats, RTCollector, RTHeapRep, IO, Fmt;

TYPE
  R = REF RECORD a, b: INTEGER END;
  O = OBJECT n: INTEGER END;
  A = REF ARRAY OF INTEGER;

  Counter = RTHeapRep.MonitorClosure OBJECT
    n := 0;
  OVERRIDES
    before := Before;
    after := After;
  END;

PROCEDURE Before (<*UNUSED*> self: Counter) =
  BEGIN
  END Before;

PROCEDURE After (self: Counter) =
  BEGIN
    INC (self.n);
  END After;

CONST
  Live = 512;           (* objects of each kind kept, in rings *)
  Wanted = 6;           (* collections, at least *)
  MaxRounds = 2000000;  (* allocations of each kind, at most *)

VAR
  counter := NEW (Counter);
  rs: ARRAY [0 .. Live - 1] OF R;
  os: ARRAY [0 .. Live - 1] OF O;
  as: ARRAY [0 .. Live - 1] OF A;
  rounds := 0;
  failed := FALSE;

PROCEDURE NewR (i: INTEGER): R =
  BEGIN
    RETURN NEW (R, a := i, b := -i);
  END NewR;

PROCEDURE NewO (i: INTEGER): O =
  BEGIN
    RETURN NEW (O, n := i);
  END NewO;

PROCEDURE NewA (i: INTEGER): A =
  VAR a := NEW (A, 64);
  BEGIN
    a[0] := i;
    RETURN a;
  END NewA;

PROCEDURE Check (tc: INTEGER;  name: TEXT) =
  VAR n := RTAllocStats.NSites (tc);
  BEGIN
    (* -1 where there is no stack walker; otherwise each kind was
       allocated at one site at least *)
    IF n = 0 OR n < -1 THEN
      IO.Put ("FAIL: " & name & " has " & Fmt.Int (n) & " sites\n");
      failed := TRUE;
    END;
  END Check;

BEGIN
  RTHeapRep.RegisterMonitor (counter);
  RTAllocStats.EnableTrace (TYPECODE (R));
  RTAllocStats.EnableTrace (TYPECODE (O));
  RTAllocStats.EnableTrace (TYPECODE (A));

  WHILE (counter.n < Wanted OR rounds < Live) AND rounds < MaxRounds DO
    WITH i = rounds MOD Live DO
      rs[i] := NewR (rounds);
      os[i] := NewO (rounds);
      as[i] := NewA (rounds);
    END;
    INC (rounds);
    IF rounds MOD 50000 = 0 THEN RTCollector.Collect () END;
  END;
  RTCollector.Collect ();

  IF counter.n < Wanted THEN
    IO.Put ("FAIL: only " & Fmt.Int (counter.n) & " collections\n");
    failed := TRUE;
  END;
  FOR i := 0 TO Live - 1 DO
    WITH k = rounds - 1 - ((rounds - 1 - i) MOD Live) DO
      IF rs[i].a # k OR rs[i].b # -k OR os[i].n # k OR as[i][0] # k THEN
        IO.Put ("FAIL: object " & Fmt.Int (i) & " changed\n");
        failed := TRUE;
      END;
    END;
  END;
  Check (TYPECODE (R), "R");
  Check (TYPECODE (O), "O");
  Check (TYPECODE (A), "A");

  IF NOT failed THEN IO.Put ("OK\n") END;
END Main.
