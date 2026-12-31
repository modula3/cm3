(* One thread visits every object in the heap (RTHeapRep.VisitAllRefs) over
   and over, while others allocate objects of up to five pages, and small
   ones, growing the heap as they go.

   VisitAllRefs stops the other threads and walks the heap's pages.  It
   used to stop them without holding the heap lock, so it could stop a
   thread part-way through the allocator's slow path: in GrowHeap after
   the old page table had been returned to the OS and before the new one
   was installed, or in AllocateFreePagesFromBlock after a page had been
   marked as the first of a run and before its header was written.  The
   walk then faulted on the unmapped table, or took old object data for a
   page header and walked it.  The arrays are filled with -1, which as a
   header is a filler of size -1, so that such data fails at once.  The
   fault then hung the program: the crash path takes the heap lock, which
   the stopped thread held.  VisitAllRefs now holds the heap lock while the
   others are stopped, as the collector does.

   Arguments, all optional: workers, rounds, arrays kept, microseconds
   between visits; a fifth prints the number of visits. *)

UNSAFE MODULE Main;
IMPORT Fmt, IO, Params, RTHeapRep, RTType, Scan, Thread;
IMPORT FloatMode, Lex, Stdio;

VAR
  Workers  := 8;
  Rounds   := 600;
  Live     := 24;  (* arrays each worker keeps, at most *)
  Gap      := 100; (* microseconds between visits *)

TYPE
  Arr = REF ARRAY OF INTEGER;
  Small = REF RECORD k: INTEGER; next: Small END;

VAR
  bad := 0;  badMu := NEW(MUTEX);
  stop := FALSE;  (* LL = badMu *)

PROCEDURE Bad (msg: TEXT) =
  BEGIN
    LOCK badMu DO
      INC(bad);
      IF bad <= 10 THEN IO.Put("BAD " & msg & "\n") END;
    END;
  END Bad;

PROCEDURE Fill (a: Arr) =
  BEGIN
    FOR j := 0 TO LAST(a^) DO a[j] := -1 END;
  END Fill;

PROCEDURE Work (cl: Thread.Closure): REFANY =
  VAR
    k := NARROW(cl, Worker).k;
    keep := NEW(REF ARRAY OF Arr, Live);
    s: Small := NIL;
    a: Arr;
    n, m: INTEGER;
  BEGIN
    FOR i := 1 TO Rounds DO
      (* from a fraction of a page of 64K to five pages; the live set
         grows with i, so the heap keeps growing *)
      CASE i MOD 3 OF
      | 0 => n := 9000 + ((k * 7919 + i * 104729) MOD 32000);
      | 1 => n := 1000 + ((k * 7919 + i * 104729) MOD 6000);
      ELSE   n := 10 + ((k * 7919 + i * 104729) MOD 500);
      END;
      a := NEW(Arr, n);
      Fill(a);
      a[0] := k;  a[n - 1] := i;
      m := 1 + (i * (Live - 1)) DIV Rounds;  (* slots in use this round *)
      keep[i MOD m] := a;
      FOR j := 1 TO 50 DO s := NEW(Small, k := j, next := s) END;
      IF i MOD 7 = 0 THEN s := NIL END;
      FOR j := 0 TO m - 1 DO
        WITH b = keep[j] DO
          IF b # NIL AND (b[0] # k OR b[LAST(b^)] < 1 OR b[LAST(b^)] > i) THEN
            Bad("worker " & Fmt.Int(k) & " round " & Fmt.Int(i));
          END;
        END;
      END;
    END;
    RETURN NIL;
  END Work;

TYPE Worker = Thread.Closure OBJECT k: INTEGER END;

(* The visitor must not allocate, take a lock or call malloc. *)
TYPE
  Counter = RTHeapRep.RefVisitor OBJECT
    n, bytes, badTc: INTEGER := 0;
    maxTc: INTEGER;
  OVERRIDES
    visit := Visit;
  END;

PROCEDURE Visit (self: Counter; tc: RTType.Typecode; <*UNUSED*> r: REFANY;
                 size: CARDINAL): BOOLEAN =
  BEGIN
    IF tc > self.maxTc THEN INC(self.badTc) END;
    INC(self.n);
    INC(self.bytes, size);
    RETURN TRUE;
  END Visit;

PROCEDURE Visits (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR c: Counter;  visits := 0;
  BEGIN
    LOOP
      LOCK badMu DO IF stop THEN EXIT END END;
      c := NEW(Counter, maxTc := RTType.MaxTypecode());
      RTHeapRep.VisitAllRefs(c);
      IF c.badTc # 0 THEN Bad("visit saw a bad typecode") END;
      INC(visits);
      IF Gap > 0 THEN Thread.Pause(FLOAT(Gap, LONGREAL) / 1.0D6) END;
    END;
    IF Params.Count > 5 THEN
      IO.Put("visits " & Fmt.Int(visits) & "\n", Stdio.stderr);
    END;
    IF visits = 0 THEN Bad("no visits") END;
    RETURN NIL;
  END Visits;

PROCEDURE Arg (i: INTEGER; VAR x: INTEGER) =
  BEGIN
    IF Params.Count > i THEN
      TRY x := Scan.Int(Params.Get(i)) EXCEPT
      | Lex.Error, FloatMode.Trap => (* keep default *)
      END;
    END;
  END Arg;

VAR
  t: REF ARRAY OF Thread.T;
  v: Thread.T;
BEGIN
  Arg(1, Workers);  Arg(2, Rounds);  Arg(3, Live);  Arg(4, Gap);
  t := NEW(REF ARRAY OF Thread.T, Workers);
  v := Thread.Fork(NEW(Thread.Closure, apply := Visits));
  FOR k := FIRST(t^) TO LAST(t^) DO
    t[k] := Thread.Fork(NEW(Worker, k := k, apply := Work));
  END;
  FOR k := FIRST(t^) TO LAST(t^) DO EVAL Thread.Join(t[k]) END;
  LOCK badMu DO stop := TRUE END;
  EVAL Thread.Join(v);
  IF bad = 0 THEN IO.Put("OK\n") ELSE IO.Put("FAILED\n") END;
END Main.
