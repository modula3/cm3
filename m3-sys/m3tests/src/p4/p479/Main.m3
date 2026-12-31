(* An array of traced references copied from the heap into an array
   constructor while a collection is in progress is given the read barrier,
   which cleans gray objects before the program can hold references to them.
   Each case starts a collection, finds an object gray, has the array
   copied, and expects the object not to be gray any more. *)

UNSAFE MODULE Main;

IMPORT IO, Thread, RT0, RTCollectorSRC;
TYPE
  Node = REF RECORD next: Node := NIL;  x := 0 END;
  Row  = ARRAY OF Node;  Pair = ARRAY [0..1] OF Node;
  S    = RECORD a: Node := NIL END;
  H    = REF RECORD f: Node := NIL;  s: S;  p: Pair;  r: REF Row END;
  P    = PROCEDURE (h: H);
  PA   = UNTRACED REF ADDRESS;
VAR
  gh: H;  gn: Node;  none: Node := NIL;  sink := 0;  tested := 0;

PROCEDURE Use (READONLY a: ARRAY OF Row) = BEGIN INC (sink, ORD (NUMBER (a) = 0)) END Use;
PROCEDURE UseP (READONLY a: ARRAY OF Pair) = BEGIN INC (sink, ORD (NUMBER (a) = 0)) END UseP;
PROCEDURE OpenElt  (h: H) = BEGIN Use (ARRAY OF Row {Pair {none, none}, h.r^}) END OpenElt;
PROCEDURE FixedElt (h: H) = VAR a := ARRAY [0..1] OF Pair {Pair {none, none}, h.r^}; BEGIN UseP (a) END FixedElt;
PROCEDURE Field    (h: H) = VAR a := ARRAY [0..1] OF Pair {Pair {none, none}, h.p}; BEGIN UseP (a) END Field;
PROCEDURE Dynamic  (h: H) = BEGIN Use (ARRAY OF Row {h.r^, h.r^}) END Dynamic;

PROCEDURE Gray (a: ADDRESS): BOOLEAN =
  (* a is the address of a reference, read here with no barrier *)
  VAR ref := LOOPHOLE (a, PA)^;
  BEGIN
    RETURN LOOPHOLE (ref - ADRSIZE (RT0.RefHeader), UNTRACED REF RT0.RefHeader)^.gray;
  END Gray;

PROCEDURE New (): Node =
  (* far enough from other nodes to be on another page: a page that a word
     on a stack happens to point to is cleaned when the collection starts *)
  VAR n: Node;
  BEGIN
    FOR i := 1 TO 12000 DO n := NEW (Node) END;
    RETURN NEW (Node, next := NEW (Node));
  END New;

PROCEDURE Fill (<*UNUSED*> cl: Thread.Closure): REFANY =
  (* by another thread, so that no reference to a node is left on this
     one's stack *)
  VAR h := gh;
  BEGIN
    h.f := New ();  h.s.a := New ();
    h.p[0] := New ();  h.p[1] := New ();
    h.r := NEW (REF Row, 2);  h.r[0] := New ();  h.r[1] := New ();
    gn := New ();
    EVAL New ();
    RETURN NIL;
  END Fill;

PROCEDURE Test (name: TEXT;  p: P;  where: PROCEDURE (h: H): ADDRESS) =
  VAR was := FALSE;  try := 0;
  BEGIN
    WHILE NOT was AND try < 10 DO
      INC (try);
      EVAL Thread.Join (Thread.Fork (NEW (Thread.Closure, apply := Fill)));
      RTCollectorSRC.FinishCollection ();
      RTCollectorSRC.StartCollection ();
      was := Gray (where (gh));
      p (gh);
      IF Gray (where (gh)) THEN IO.Put (name & ": the object is still gray\n") END;
      RTCollectorSRC.FinishCollection ();
    END;
    INC (tested, ORD (was));
  END Test;

PROCEDURE WP (h: H): ADDRESS = VAR a: ADDRESS := ADR (h.p[1]); BEGIN RETURN a END WP;
PROCEDURE WR (h: H): ADDRESS = VAR a: ADDRESS := ADR (h.r[1]); BEGIN RETURN a END WR;

BEGIN
  gh := NEW (H);
  Test ("OpenElt", OpenElt, WR);
  Test ("FixedElt", FixedElt, WR);
  Test ("Field", Field, WP);
  Test ("Dynamic", Dynamic, WR);
  IF tested = 0 THEN IO.Put ("no object was gray\n") END;
  IO.Put ("done\n");
  <*ASSERT sink = 0*>
END Main.
