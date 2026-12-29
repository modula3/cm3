(* An open array of traced references assigned to a fixed one, where the
   compiler copies its elements from the heap: a record constructor's field,
   a result, a VALUE formal, a variable's initial value, a new record's
   field.  During a collection the copy is given the read barrier, which
   cleans gray objects before the program can hold references to them.  Each
   case starts a collection, finds an object gray, has the array copied, and
   expects the object not to be gray any more.  (See p479.) *)

UNSAFE MODULE Main;

IMPORT IO, Thread, RT0, RTCollectorSRC;
TYPE
  Node = REF RECORD next: Node := NIL;  x := 0 END;
  Row  = ARRAY OF Node;  Pair = ARRAY [0..1] OF Node;
  S    = RECORD a: Node := NIL END;
  H    = REF RECORD f: Node := NIL;  s: S;  p: Pair;  r: REF Row END;
  P    = PROCEDURE (h: H);
  PA   = UNTRACED REF ADDRESS;
  Rcd  = RECORD x := 0;  p: Pair END;
  Box  = REF RECORD p: Pair END;
VAR
  box: Box;  row := NEW (REF Row, 2);
  gh: H;  gn: Node;  none: Node := NIL;  sink := 0;  tested := 0;

(* From an open array; those with an F, from a fixed one. *)
PROCEDURE Value (a: Pair) =
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END Value;
PROCEDURE Result (h: H): Pair =
  BEGIN RETURN h.r^ END Result;
PROCEDURE ResultF (h: H): Pair =
  BEGIN RETURN h.p END ResultF;
PROCEDURE ToValue (h: H) =
  BEGIN Value (h.r^) END ToValue;
PROCEDURE Field (h: H) =
  VAR a := Rcd {1, h.r^};
  BEGIN INC (sink, ORD (NUMBER (a.p) = 0)) END Field;
PROCEDURE Return (h: H) =
  VAR a := Result (h);
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END Return;
PROCEDURE NewField (h: H) =
  BEGIN box := NEW (Box, p := h.r^) END NewField;
PROCEDURE ToValueF (h: H) =
  BEGIN Value (h.p) END ToValueF;
PROCEDURE FieldF (h: H) =
  VAR a := Rcd {1, h.p};
  BEGIN INC (sink, ORD (NUMBER (a.p) = 0)) END FieldF;
PROCEDURE ReturnF (h: H) =
  VAR a := ResultF (h);
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END ReturnF;
PROCEDURE NewFieldF (h: H) =
  BEGIN box := NEW (Box, p := h.p) END NewFieldF;
PROCEDURE Assign (h: H) =
  VAR a: Pair;
  BEGIN a := h.r^;  INC (sink, ORD (NUMBER (a) = 0)) END Assign;
PROCEDURE Init (h: H) =
  VAR a: Pair := h.r^;
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END Init;
PROCEDURE InitSub (h: H) =
  VAR a: Pair := SUBARRAY (h.r^, 0, 2);
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END InitSub;
PROCEDURE Element (h: H) =
  VAR a := ARRAY [0..1] OF Pair {Pair {none, none}, SUBARRAY (h.r^, 0, 2)};
  BEGIN INC (sink, ORD (NUMBER (a) = 0)) END Element;
PROCEDURE With (h: H) =
  BEGIN WITH w = Rcd {1, h.r^} DO INC (sink, ORD (NUMBER (w.p) = 0)) END END With;
PROCEDURE OpenToOpen (h: H) =
  BEGIN row^ := h.r^ END OpenToOpen;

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
  Test ("ToValue", ToValue, WR);
  Test ("Field", Field, WR);
  Test ("Return", Return, WR);
  Test ("NewField", NewField, WR);
  Test ("Assign", Assign, WR);
  Test ("Init", Init, WR);
  Test ("InitSub", InitSub, WR);
  Test ("Element", Element, WR);
  Test ("With", With, WR);
  Test ("OpenToOpen", OpenToOpen, WR);
  Test ("ToValueF", ToValueF, WP);
  Test ("FieldF", FieldF, WP);
  Test ("ReturnF", ReturnF, WP);
  Test ("NewFieldF", NewFieldF, WP);
  IF tested = 0 THEN IO.Put ("no object was gray\n") END;
  IO.Put ("done\n");
  <*ASSERT sink = 0*>
END Main.
