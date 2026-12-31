(* Threads allocate objects of several pages each while others collect,
   with the collector's sanity check (@M3paranoidgc) walking the heap at
   the start and end of every collection.

   A large object comes from RTAllocator.AllocTraced's slow path, which
   leaves its critical section to take the heap lock and allocate the
   pages.  The thread was free to be stopped again between releasing the
   heap lock and re-entering the critical section, before its caller had
   written the new object's header; a collection that stopped it there
   found the run's first page holding nothing that reached into the next
   pages, and the sanity check failed ("ASSERT page.nb = 1").  The new
   object now parses as a filler of its own size until the header is
   written. *)

MODULE Main;
IMPORT Fmt, IO, Thread;

CONST
  Threads = 8;
  Rounds = 150;
  Live = 4;
  NSmall = 100;  (* small objects per round, from the thread's pool *)

TYPE
  Arr = REF ARRAY OF INTEGER;
  Small = REF RECORD k: INTEGER; next: Small END;

VAR
  bad := 0;  badMu := NEW(MUTEX);

PROCEDURE Bad (k, i: INTEGER) =
  BEGIN
    LOCK badMu DO
      INC(bad);
      IF bad <= 10 THEN
        IO.Put("BAD worker " & Fmt.Int(k) & " round " & Fmt.Int(i) & "\n");
      END;
    END;
  END Bad;

PROCEDURE Work (cl: Thread.Closure): REFANY =
  VAR
    k := NARROW(cl, Worker).k;
    keep: ARRAY [0 .. Live - 1] OF Arr;
    s: Small := NIL;
    a: Arr;
    n: INTEGER;
  BEGIN
    FOR i := 1 TO Rounds DO
      (* 9000 .. 32000 elements: from two pages of 64K to four *)
      n := 9000 + ((k * 7919 + i * 104729) MOD 23000);
      a := NEW(Arr, n);
      a[0] := k;  a[n - 1] := i;
      keep[i MOD Live] := a;
      FOR j := 1 TO NSmall DO s := NEW(Small, k := j, next := s) END;
      IF i MOD 5 = 0 THEN s := NIL END;
      WITH b = keep[(i + 1) MOD Live] DO
        IF b # NIL AND (b[0] # k OR b[LAST(b^)] # i + 1 - Live) THEN
          Bad(k, i);
        END;
      END;
    END;
    RETURN NIL;
  END Work;

TYPE Worker = Thread.Closure OBJECT k: INTEGER END;

VAR t: ARRAY [0 .. Threads - 1] OF Thread.T;
BEGIN
  FOR k := FIRST(t) TO LAST(t) DO
    t[k] := Thread.Fork(NEW(Worker, k := k, apply := Work));
  END;
  FOR k := FIRST(t) TO LAST(t) DO EVAL Thread.Join(t[k]) END;
  IF bad = 0 THEN IO.Put("OK\n") ELSE IO.Put("FAILED\n") END;
END Main.
