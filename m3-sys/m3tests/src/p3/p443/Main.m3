(* CompareSwap, when "var" does not hold "expected", writes the value it
   found in "var" to "expected".  So an "expected" in the heap is stored
   to, and its object must be dirtied, as by any store of a traced
   reference; otherwise a partial (generational) collection need not
   scan the object.

   Each holder is made old and clean by a full collection.  A young leaf
   is put in an AtomicRefany, and a CompareSwap with the holder's field
   as "expected" fails and writes the leaf there; the atomic variable is
   then cleared, so the holder is all that refers to the leaf.  Then the
   program allocates, and the collector starts collections of its own,
   some of them partial (RTCollector.Collect is always a full one).  A
   partial collection that skips a holder that was not dirtied frees the
   leaf, and the holder's field points into freed storage: the next
   collection that scans the holder fails, or the leaf's storage is
   reused and no longer holds its value.  The values are read through
   untraced views, so that a stale reference never reaches the read
   barrier.

   The holders are large, so that each has pages of its own, and each
   leaf is allocated after a large filler, so that each is on a page of
   its own: the collector keeps a whole page that a thread's stack or
   registers may refer to, and one such reference would otherwise keep
   every leaf.  With @M3nogenerational the test passes either way. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt, RTCollector;
IMPORT AtomicRefany AS AR;

CONST N = 16;  Rounds = 8;  Fill = 25000;  Churns = 400;  Mark = 16_5EED0000;

TYPE
  Leaf = REF RECORD v: INTEGER END;
  Holder = REF RECORD e: REFANY;  pad: ARRAY [0 .. 32767] OF INTEGER END;
  Filler = REF ARRAY OF INTEGER;
  RawLeaf = UNTRACED REF RECORD v: INTEGER END;
  RawHolder = UNTRACED REF RECORD e: ADDRESS END;

VAR
  hs: ARRAY [0 .. N-1] OF Holder;
  vs: ARRAY [0 .. N-1] OF AR.T;
  junk: Filler;

PROCEDURE Build () =
  BEGIN
    FOR i := 0 TO N-1 DO hs[i] := NEW (Holder, e := NIL) END;
  END Build;

PROCEDURE WriteBack () =
  VAR leaf: Leaf;
  BEGIN
    FOR i := 0 TO N-1 DO
      junk := NEW (Filler, Fill);
      leaf := NEW (Leaf, v := Mark + i);
      AR.Store (vs[i], leaf);
      IF AR.CompareSwap (vs[i], hs[i].e, NIL) THEN
        IO.Put ("CompareSwap succeeded\n");
      END;
      AR.Store (vs[i], NIL);
    END;
    junk := NIL;
  END WriteBack;

PROCEDURE Churn () =
  BEGIN
    FOR i := 1 TO Churns DO junk := NEW (Filler, Fill) END;
    junk := NIL;
  END Churn;

PROCEDURE Count (): INTEGER =
  VAR bad := 0;  a: ADDRESS;
  BEGIN
    FOR i := 0 TO N-1 DO
      a := LOOPHOLE (hs[i], RawHolder).e;
      IF a = NIL OR LOOPHOLE (a, RawLeaf).v # Mark + i THEN INC (bad) END;
    END;
    RETURN bad;
  END Count;

VAR stale := 0;

BEGIN
  FOR k := 1 TO Rounds DO
    Build ();
    RTCollector.Collect ();     (* full: the holders are old and clean *)
    WriteBack ();
    Churn ();
    INC (stale, Count ());
  END;
  IO.Put (Fmt.Int (stale) & " stale\n");
END Main.
