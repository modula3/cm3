(* AtomicRefany's Load, Swap and CompareSwap give the reference they read
   the read barrier, as an ordinary load of a traced reference does.

   Each holder keeps the same node in an AtomicRefany and in a plain field.
   After a collection starts, the program reads each node through an
   atomic operation and then reads the node's leaf.  Without the barrier
   the node is still gray, its leaf field still holds the leaf's old
   address, and once the collection finishes that address is stale: it
   no longer matches the leaf reached through the plain field.

   The nodes are large, so the collector promotes their pages in place
   instead of copying them: a promoted page stays gray until something
   cleans it, where a small node copied beside the holder that refers to
   it is cleaned along with it.  The leaves are small and are copied.
   With incremental collection off (@M3noincremental) nothing is gray
   between StartCollection and FinishCollection, and the test passes
   either way. *)

MODULE Main;

IMPORT IO, Fmt, RTCollectorSRC;
IMPORT AtomicRefany AS AR;

CONST N = 100;

TYPE
  Leaf = REF RECORD v: INTEGER END;
  Node = REF RECORD leaf: Leaf;  pad: ARRAY [0 .. 4095] OF INTEGER END;
  Holder = REF RECORD a: AR.T;  b: REFANY END;
  Holders = REF ARRAY OF Holder;

VAR hs: Holders;
    leaves: ARRAY [0 .. N-1] OF Leaf;

PROCEDURE Build () =
  VAR n: Node;
  BEGIN
    hs := NEW (Holders, N);
    FOR i := 0 TO N-1 DO
      n := NEW (Node, leaf := NEW (Leaf, v := i));
      hs[i] := NEW (Holder, b := n);
      AR.Store (hs[i].a, n);
    END;
    (* Fill the pages in use, so that none of the leaves stays put for
       being on the current allocation page. *)
    FOR i := 1 TO 10000 DO EVAL NEW (Leaf) END;
  END Build;

PROCEDURE LeafOf (r: REFANY): Leaf =
  BEGIN
    RETURN NARROW (r, Node).leaf;
  END LeafOf;

PROCEDURE Count (name: TEXT) =
  VAR bad := 0;
  BEGIN
    RTCollectorSRC.FinishCollection ();
    FOR i := 0 TO N-1 DO
      IF leaves[i] # LeafOf (hs[i].b) OR leaves[i].v # i THEN INC (bad) END;
      leaves[i] := NIL;
    END;
    IO.Put (name & ": " & Fmt.Int (bad) & " stale\n");
  END Count;

PROCEDURE TestLoad () =
  BEGIN
    Build ();
    RTCollectorSRC.StartCollection ();
    FOR i := 0 TO N-1 DO leaves[i] := LeafOf (AR.Load (hs[i].a)) END;
    Count ("Load");
  END TestLoad;

PROCEDURE TestSwap () =
  BEGIN
    Build ();
    RTCollectorSRC.StartCollection ();
    FOR i := 0 TO N-1 DO leaves[i] := LeafOf (AR.Swap (hs[i].a, NIL)) END;
    Count ("Swap");
  END TestSwap;

PROCEDURE TestCompareSwap () =
  VAR expected: REFANY;
  BEGIN
    Build ();
    RTCollectorSRC.StartCollection ();
    FOR i := 0 TO N-1 DO
      expected := NIL;
      IF AR.CompareSwap (hs[i].a, expected, NIL) THEN
        IO.Put ("CompareSwap succeeded\n");
      END;
      leaves[i] := LeafOf (expected);
    END;
    Count ("CompareSwap");
  END TestCompareSwap;

BEGIN
  TestLoad ();
  TestSwap ();
  TestCompareSwap ();
END Main.
