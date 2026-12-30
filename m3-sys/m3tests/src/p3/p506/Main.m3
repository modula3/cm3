(* Block copies of references while collections run: every target must be whole.

   A flip may stop a thread in the middle of a copy, with some of the
   references only in its registers, vector registers included: the collector
   must find them there.  And after the copy RTCollector.CheckLoadTracedBlock
   must clean each object that a copied reference leads to and that the
   collector has not cleaned yet.

   Arrays of references, of records with references, and of records with an
   array of references, copied from the heap to the heap and to a local, by
   threads that also replace elements, while the main thread collects.

   The new elements come from a pool made before the threads start: a thread
   that reads a reference to a newer object, without synchronizing, may not
   see the fields that NEW was given yet. *)

MODULE Main;
IMPORT Thread, Time, RTCollector, RTCollectorSRC, Random;
FROM Test IMPORT checkI, done;

CONST
  N = 400;
  M = 100;
  P = 8;

TYPE
  Node = REF RECORD n: INTEGER;  next: Node;  check: INTEGER END;
  Rec  = RECORD i: INTEGER;  a: Node;  c: CHAR;  b: Node END;
  Nest = RECORD k: INTEGER;  v: ARRAY [0 .. 4] OF Node END;
  Obj  = OBJECT a: Node;  r: Rec END;

VAR
  nodes := NEW (REF ARRAY OF Node, N);
  recs  := NEW (REF ARRAY OF Rec, N);
  nests := NEW (REF ARRAY OF Nest, N);
  pool  := NEW (REF ARRAY OF ARRAY [0 .. P-1] OF Node, N);
  mu    := NEW (MUTEX);
  stop  := FALSE;  (* LL = mu *)
  bad   := 0;      (* LL = mu *)

PROCEDURE New (n: INTEGER): Node =
  BEGIN
    RETURN NEW (Node, n := n, check := -n,
                next := NEW (Node, n := n + 1, check := -n - 1));
  END New;

PROCEDURE Ok (x: Node;  i: INTEGER): BOOLEAN =
  BEGIN
    RETURN x # NIL AND x.n MOD N = i AND x.check = -x.n
       AND x.next # NIL AND x.next.n = x.n + 1 AND x.next.check = -x.next.n;
  END Ok;

PROCEDURE Stopped (): BOOLEAN =
  BEGIN
    LOCK mu DO RETURN stop END;
  END Stopped;

TYPE Closure = Thread.Closure OBJECT OVERRIDES apply := Copier END;

PROCEDURE Copier (<*UNUSED*> self: Closure): REFANY =
  VAR
    a  := NEW (REF ARRAY OF Node, N);
    r  := NEW (REF ARRAY OF Rec, N);
    s  := NEW (REF ARRAY OF Nest, N);
    la : ARRAY [0 .. N-1] OF Node;
    lr : ARRAY [0 .. M-1] OF Rec;
    o  : Obj;
    rnd := NEW (Random.Default).init ();
    wrong, k := 0;
  BEGIN
    WHILE NOT Stopped () DO
      INC (k);

      a^ := nodes^;
      r^ := recs^;
      s^ := nests^;
      la := SUBARRAY (nodes^, 0, N);
      lr := SUBARRAY (recs^, 0, M);
      FOR i := 0 TO N - 1 DO
        IF NOT (Ok (a[i], i) AND Ok (la[i], i)
                AND Ok (r[i].a, i) AND Ok (r[i].b, i)
                AND Ok (s[i].v[0], i) AND Ok (s[i].v[4], i)) THEN
          INC (wrong);
        END;
      END;
      FOR i := 0 TO M - 1 DO
        IF NOT (Ok (lr[i].a, i) AND Ok (lr[i].b, i)) THEN INC (wrong) END;
      END;

      WITH i = rnd.integer (0, N - 1) DO
        o := NEW (Obj, a := New (i));
        o.r := r[i];
        IF NOT Ok (o.r.b, i) THEN INC (wrong) END;
        nodes[i] := pool[i][k MOD P];
        recs[i].a := pool[i][(k + 1) MOD P];
        recs[i].b := pool[i][(k + 2) MOD P];
        nests[i].v[4] := nodes[i];
      END;

      SUBARRAY (a^, 1, N - 1) := SUBARRAY (nodes^, 0, N - 1);
      FOR i := 1 TO N - 1 DO
        IF NOT Ok (a[i], i - 1) THEN INC (wrong) END;
      END;
    END;
    LOCK mu DO INC (bad, wrong) END;
    RETURN NIL;
  END Copier;

VAR
  threads: ARRAY [0 .. 3] OF Thread.T;
  start: Time.T;

BEGIN
  FOR i := 0 TO N - 1 DO
    FOR j := 0 TO P - 1 DO pool[i][j] := New (i + N * j) END;
  END;
  FOR i := 0 TO N - 1 DO
    nodes[i] := New (i);
    recs[i] := Rec {i, New (i), 'x', New (i)};
    nests[i].k := i;
    FOR j := 0 TO 4 DO nests[i].v[j] := New (i) END;
  END;

  RTCollectorSRC.StartBackgroundCollection ();
  FOR i := FIRST (threads) TO LAST (threads) DO
    threads[i] := Thread.Fork (NEW (Closure));
  END;
  start := Time.Now ();
  WHILE Time.Now () - start < 2.0d0 DO
    RTCollectorSRC.StartCollection ();
    Thread.Pause (0.0003d0);
    RTCollectorSRC.FinishCollection ();
  END;
  LOCK mu DO stop := TRUE END;
  FOR i := FIRST (threads) TO LAST (threads) DO
    EVAL Thread.Join (threads[i]);
  END;
  RTCollector.Collect ();

  LOCK mu DO checkI (bad, 0) END;
  done ();
END Main.
