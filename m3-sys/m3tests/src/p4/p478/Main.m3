(* A traced reference read from the heap or a global while a collection is
   in progress is given the read barrier, which cleans a gray object before
   the program can hold a reference to it.  So it is where the reference is
   read through a LOOPHOLE to an untraced type.  Each case starts a
   collection, finds the object gray, has the reference read, and expects
   the object not to be gray any more.  Each uses the reference for more than
   a comparison, which needs no barrier: the program does not hold it. *)

UNSAFE MODULE Main;

IMPORT IO, Thread, RT0, RTCollectorSRC;
TYPE
  Node = REF RECORD next: Node := NIL;  x := 0 END;
  Row  = ARRAY OF Node;  Pair = ARRAY [0..1] OF Node;
  S    = RECORD a: Node := NIL END;
  Num  = RECORD i: INTEGER END;
  H    = REF RECORD f: Node := NIL;  s: S;  p: Pair;  r: REF Row END;
  P    = PROCEDURE (h: H);
  PA   = UNTRACED REF ADDRESS;
VAR
  gh: H;  gn: Node;  adr: ADDRESS;  sink := 0;  tested := 0;

PROCEDURE Plain    (h: H) = BEGIN INC (sink, h.f.x) END Plain;
PROCEDURE ToInt    (h: H) = BEGIN INC (sink, ORD (LOOPHOLE (h.f, INTEGER) = 0)) END ToInt;
PROCEDURE ToAdr    (h: H) = BEGIN adr := LOOPHOLE (h.f, ADDRESS);  INC (sink, ORD (adr = NIL)) END ToAdr;
PROCEDURE Global   (<*UNUSED*> h: H) = BEGIN INC (sink, ORD (LOOPHOLE (gn, INTEGER) = 0)) END Global;
PROCEDURE ToRecord (h: H) = VAR n := LOOPHOLE (h.f, Num); BEGIN INC (sink, ORD (n.i = 0)) END ToRecord;
PROCEDURE RecToInt (h: H) = BEGIN INC (sink, ORD (LOOPHOLE (h.s, INTEGER) = 0)) END RecToInt;
PROCEDURE RecToRec (h: H) = VAR n := LOOPHOLE (h.s, Num); BEGIN INC (sink, ORD (n.i = 0)) END RecToRec;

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

PROCEDURE WF (h: H): ADDRESS = VAR a: ADDRESS := ADR (h.f); BEGIN RETURN a END WF;
PROCEDURE WG (<*UNUSED*> h: H): ADDRESS = VAR a: ADDRESS := ADR (gn); BEGIN RETURN a END WG;
PROCEDURE WS (h: H): ADDRESS = VAR a: ADDRESS := ADR (h.s); BEGIN RETURN a END WS;

BEGIN
  gh := NEW (H);
  Test ("Plain", Plain, WF);
  Test ("ToInt", ToInt, WF);
  Test ("ToAdr", ToAdr, WF);
  Test ("Global", Global, WG);
  Test ("ToRecord", ToRecord, WF);
  Test ("RecToInt", RecToInt, WS);
  Test ("RecToRec", RecToRec, WS);
  IF tested = 0 THEN IO.Put ("no object was gray\n") END;
  IO.Put ("done\n");
  <*ASSERT sink = 0*>
END Main.
