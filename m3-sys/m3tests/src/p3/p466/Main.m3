(* Weak references and final cleanups with top-level cleanup procedures:
   the collector calls each with the right arguments, once, after the
   object becomes unreachable, and never for an object still reachable.

   The weak table holds the two kinds of procedure in fields of their own
   types (it used to hold either in an ADDRESS, stored and called through
   LOOPHOLE), so this checks that each kind of entry still reaches its
   own procedure: WeakRef.FromRef with a cleanup (called on the
   WeakCleaner thread with the weak ref and the object), WeakRef.FromRef
   without one (ToRef answers NIL once the object is gone, and nothing is
   called), and RTHeapRep.RegisterFinalCleanup (called by the collector
   with the object).  A nested procedure given to either is refused with
   a checked runtime error, before anything changes: the object can then
   be given a weak ref with a top-level cleanup as usual, and the nested
   procedure is never called.

   Each object is larger than a heap page, so that it has pages of its
   own: the collector keeps a whole page that a stack word refers to, and
   a stale word left on the stack keeps at most the one object.  So not
   every unreachable object need be found unreachable: the test asks that
   at least half are, and that every call made is right. *)

UNSAFE MODULE Main;

IMPORT WeakRef, RTHeapRep, RTCollector, RuntimeError, Thread, IO;

CONST
  N = 12;                   (* objects of each kind *)
  Size = 10000;             (* elements: more than a 64K page *)

TYPE
  Kind = {Cleanup, NoCleanup, Final, Live, Nested};
  R = REF ARRAY OF INTEGER; (* r[0] is the id; r[i] = Fill(id, i) *)

VAR
  mu := NEW(MUTEX);
  weak: ARRAY Kind, [0..N-1] OF WeakRef.T;
  live: ARRAY [0..N-1] OF R;          (* the Live objects, kept *)
  calls: ARRAY Kind, [0..N-1] OF INTEGER;  (* cleanup calls per object *)
  wrong := 0;                          (* calls with wrong arguments *)
  refused := 0;                        (* nested procedures refused *)
  nestedCalls := 0;                    (* calls of a nested procedure *)
  sink: R;
  failures := 0;

PROCEDURE Fill (id, i: INTEGER): INTEGER =
  BEGIN
    RETURN id * 7919 + i;
  END Fill;

PROCEDURE Id (k: Kind;  i: INTEGER): INTEGER =
  BEGIN
    RETURN ORD(k) * N + i;
  END Id;

PROCEDURE Make (k: Kind;  i: INTEGER): R =
  VAR r := NEW(R, Size);  id := Id(k, i);
  BEGIN
    r[0] := id;
    FOR j := 1 TO Size-1 DO r[j] := Fill(id, j) END;
    RETURN r;
  END Make;

(* The object 'ref' is intact and is object 'i' of kind 'k'. *)
PROCEDURE Intact (ref: REFANY;  VAR k: Kind;  VAR i: INTEGER): BOOLEAN =
  VAR r: R;  id: INTEGER;
  BEGIN
    IF NOT ISTYPE(ref, R) OR ref = NIL THEN RETURN FALSE END;
    r := ref;
    IF NUMBER(r^) # Size THEN RETURN FALSE END;
    id := r[0];
    IF id < 0 OR id >= NUMBER(Kind) * N THEN RETURN FALSE END;
    k := VAL(id DIV N, Kind);  i := id MOD N;
    FOR j := 1 TO Size-1 DO
      IF r[j] # Fill(id, j) THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END Intact;

(* A weak ref's cleanup: called on the WeakCleaner thread. *)
PROCEDURE Cleanup (READONLY w: WeakRef.T;  ref: REFANY) =
  VAR k: Kind;  i: INTEGER;
  BEGIN
    LOCK mu DO
      IF Intact(ref, k, i)
         AND k IN SET OF Kind{Kind.Cleanup, Kind.Live, Kind.Nested}
         AND w = weak[k, i] THEN
        INC(calls[k, i]);
      ELSE
        INC(wrong);
      END;
    END;
  END Cleanup;

(* A final cleanup: called by the collector, with the heap locked, so it
   neither allocates nor locks. *)
PROCEDURE Final (ref: REFANY) =
  VAR k: Kind;  i: INTEGER;
  BEGIN
    IF Intact(ref, k, i) AND k = Kind.Final THEN
      INC(calls[k, i]);
    ELSE
      INC(wrong);
    END;
  END Final;

PROCEDURE Register () =
  VAR r: R;
  BEGIN
    FOR i := 0 TO N-1 DO
      r := Make(Kind.Cleanup, i);
      weak[Kind.Cleanup, i] := WeakRef.FromRef(r, Cleanup);
      r := Make(Kind.NoCleanup, i);
      weak[Kind.NoCleanup, i] := WeakRef.FromRef(r);
      r := Make(Kind.Final, i);
      RTHeapRep.RegisterFinalCleanup(r, Final);
      live[i] := Make(Kind.Live, i);
      weak[Kind.Live, i] := WeakRef.FromRef(live[i], Cleanup);
    END;
    r := NIL;
  END Register;

(* Offer nested procedures for the Nested objects, then give each a weak
   ref with a top-level cleanup. *)
PROCEDURE RegisterNested () =
  VAR r: R;

  PROCEDURE NestedCleanup (<*UNUSED*> READONLY w: WeakRef.T;
                           <*UNUSED*> ref: REFANY) =
    BEGIN
      INC(nestedCalls);  r := NIL;
    END NestedCleanup;

  PROCEDURE NestedFinal (<*UNUSED*> ref: REFANY) =
    BEGIN
      INC(nestedCalls);  r := NIL;
    END NestedFinal;

  BEGIN
    FOR i := 0 TO N-1 DO
      r := Make(Kind.Nested, i);
      TRY
        weak[Kind.Nested, i] := WeakRef.FromRef(r, NestedCleanup);
      EXCEPT RuntimeError.E (e) =>
        IF e = RuntimeError.T.NarrowFailed THEN INC(refused) END;
      END;
      TRY
        RTHeapRep.RegisterFinalCleanup(r, NestedFinal);
      EXCEPT RuntimeError.E (e) =>
        IF e = RuntimeError.T.NarrowFailed THEN INC(refused) END;
      END;
      weak[Kind.Nested, i] := WeakRef.FromRef(r, Cleanup);
    END;
    r := NIL;
  END RegisterNested;

(* Overwrite the stack below us, so that fewer stale words refer to the
   objects Register made. *)
PROCEDURE Clobber () =
  VAR a: ARRAY [0..1023] OF INTEGER;
  BEGIN
    FOR i := FIRST(a) TO LAST(a) DO a[i] := 0 END;
    sink := NIL;
    IF a[17] # 0 THEN IO.Put("?\n") END;
  END Clobber;

PROCEDURE Count (k: Kind): INTEGER =
  VAR n := 0;
  BEGIN
    LOCK mu DO
      FOR i := 0 TO N-1 DO IF calls[k, i] > 0 THEN INC(n) END END;
    END;
    RETURN n;
  END Count;

PROCEDURE Dead (k: Kind): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO N-1 DO
      IF WeakRef.ToRef(weak[k, i]) = NIL THEN INC(n) END;
    END;
    RETURN n;
  END Dead;

PROCEDURE Check (ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF ok
      THEN IO.Put("ok   " & what & "\n");
      ELSE IO.Put("FAIL " & what & "\n");  INC(failures);
    END;
  END Check;

VAR
  twice, liveOk, cleanedAlive := 0;
  k: Kind;  i: INTEGER;
BEGIN
  Register();
  RegisterNested();
  Clobber();
  (* Collect until every Cleanup and Final object is cleaned up, or a
     few seconds have passed: the weak cleanups run on another thread. *)
  FOR round := 1 TO 300 DO
    IF round MOD 30 = 1 THEN
      Clobber();
      RTCollector.Collect();
    END;
    IF Count(Kind.Cleanup) = N AND Count(Kind.Final) = N
       AND Count(Kind.Nested) = N THEN EXIT END;
    Thread.Pause(0.01D0);
  END;

  LOCK mu DO
    FOR k := FIRST(Kind) TO LAST(Kind) DO
      FOR i := 0 TO N-1 DO
        IF calls[k, i] > 1 THEN INC(twice) END;
      END;
    END;
  END;
  FOR j := 0 TO N-1 DO
    IF calls[Kind.Cleanup, j] > 0
       AND WeakRef.ToRef(weak[Kind.Cleanup, j]) # NIL THEN
      INC(cleanedAlive);
    END;
    (* the Live objects have moved; ToRef answers them where they are *)
    IF WeakRef.ToRef(weak[Kind.Live, j]) = live[j]
       AND Intact(live[j], k, i) AND k = Kind.Live THEN
      INC(liveOk);
    END;
  END;

  Check(wrong = 0, "every cleanup was called with the right arguments");
  Check(twice = 0, "no cleanup was called twice");
  Check(Count(Kind.Cleanup) >= N DIV 2,
        "weak refs with a cleanup: the cleanup is called when the object dies");
  Check(cleanedAlive = 0,
        "weak refs with a cleanup: ToRef answers NIL once the cleanup is called");
  Check(Dead(Kind.NoCleanup) >= N DIV 2,
        "weak refs without a cleanup: ToRef answers NIL when the object dies");
  Check(Count(Kind.NoCleanup) = 0,
        "weak refs without a cleanup: nothing is called");
  Check(Count(Kind.Final) >= N DIV 2,
        "RegisterFinalCleanup: the procedure is called when the object dies");
  Check(Count(Kind.Live) = 0 AND liveOk = N,
        "a reachable object is not cleaned up, and ToRef answers it");
  Check(refused = 2 * N,
        "a nested procedure is refused with a checked runtime error");
  Check(nestedCalls = 0 AND Count(Kind.Nested) >= N DIV 2,
        "after the refusal, a top-level cleanup works and the nested one is never called");
  IF failures = 0
    THEN IO.Put("pass\n");
    ELSE IO.Put("fail\n");
  END;
END Main.
