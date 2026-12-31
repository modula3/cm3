(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* A reference read twice.  The compiler may use the first reading again only
   if nothing in between can have changed the variable; here something always
   has, or the collector has run. *)

MODULE Main;

IMPORT RTCollector, RTCollectorSRC, Test, Text;

TYPE
  Node = REF RECORD
    next, prev : Node := NIL;
    n          : INTEGER := 0;
    in         : Inner;
  END;
  Inner = RECORD ref: Node := NIL;  k := 0 END;
  Obj = OBJECT
    a, b : Node := NIL;
  METHODS
    swap () := Swap;
  END;
  Sub = Obj OBJECT c: Node := NIL END;
  Vec = REF ARRAY OF Node;
  Row = REF ARRAY [0 .. 3] OF Node;

VAR
  global, other: Node;

PROCEDURE New (n: INTEGER;  next: Node := NIL): Node =
  BEGIN
    RETURN NEW (Node, n := n, next := next);
  END New;

PROCEDURE Swap (o: Obj) =
  VAR t := o.a;
  BEGIN
    o.a := o.b;  o.b := t;
  END Swap;

PROCEDURE SetNext (p, q: Node) =
  BEGIN
    p.next := q;
  END SetNext;

(* p and q may be one node *)
PROCEDURE Alias (p, q, r: Node): INTEGER =
  VAR x := p.next;
  BEGIN
    q.next := r;
    RETURN 100 * x.n + p.next.n;
  END Alias;

(* a store to another field of the same type changes nothing *)
PROCEDURE OtherField (p, q, r: Node): INTEGER =
  VAR x := p.next;
  BEGIN
    q.prev := r;
    RETURN 100 * x.n + p.next.n;
  END OtherField;

PROCEDURE Called (p, r: Node): INTEGER =
  VAR x := p.next;
  BEGIN
    SetNext (p, r);
    RETURN 100 * x.n + p.next.n;
  END Called;

PROCEDURE Formal (p: Node;  VAR v: Node;  r: Node): INTEGER =
  VAR x := p.next;
  BEGIN
    v := r;
    RETURN 100 * x.n + p.next.n;
  END Formal;

PROCEDURE FormalToo (p: Node;  VAR v: Node;  r: Node): INTEGER =
  VAR x := v;
  BEGIN
    p.next := r;
    RETURN 100 * x.n + v.n;
  END FormalToo;

PROCEDURE WholeRecord (p: Node;  r: Node): INTEGER =
  VAR x := p.in.ref;  i: Inner;
  BEGIN
    i.ref := r;
    p.in := i;
    RETURN 100 * x.n + p.in.ref.n;
  END WholeRecord;

PROCEDURE WholeReferent (p, q: Node): INTEGER =
  VAR x := p.next;
  BEGIN
    p^ := q^;
    RETURN 100 * x.n + p.next.n;
  END WholeReferent;

PROCEDURE Method (o: Obj): INTEGER =
  VAR x := o.a;
  BEGIN
    o.swap ();
    RETURN 100 * x.n + o.a.n;
  END Method;

PROCEDURE Global (r: Node): INTEGER =
  VAR x := global;  y: INTEGER;
  BEGIN
    global := r;
    y := 100 * x.n + global.n;
    SetGlobal (x);
    RETURN 100 * y + global.n;
  END Global;

PROCEDURE SetGlobal (r: Node) =
  BEGIN
    global := r;
  END SetGlobal;

(* the variable that says which object it is changes *)
PROCEDURE Base (p, q: Node): INTEGER =
  VAR v := p;  x := v.next;
  BEGIN
    v := q;
    RETURN 100 * x.n + v.next.n;
  END Base;

PROCEDURE Nested (p, q: Node): INTEGER =
  VAR v := p;  x := v.next;
  PROCEDURE Change () = BEGIN v := q END Change;
  BEGIN
    Change ();
    RETURN 100 * x.n + v.next.n;
  END Nested;

PROCEDURE Index (v: Vec;  i: INTEGER): INTEGER =
  VAR x := v[i];
  BEGIN
    INC (i);
    RETURN 100 * x.n + v[i].n;
  END Index;

PROCEDURE Element (v: Vec;  i, j: INTEGER;  r: Node): INTEGER =
  VAR x := v[i];
  BEGIN
    v[j] := r;
    RETURN 100 * x.n + v[i].n;
  END Element;

PROCEDURE FixedElement (v: Row;  i, j: INTEGER;  r: Node): INTEGER =
  VAR x := v[i];
  BEGIN
    v[j] := r;
    RETURN 100 * x.n + v[i].n;
  END FixedElement;

(* two constant arrays at one index: the pass that looks for repeated
   readings crashed comparing their addresses *)
CONST
  Lower = ARRAY OF TEXT {"a", "b", "c"};
  Upper = ARRAY OF TEXT {"A", "B", "C"};

PROCEDURE Constants (i: INTEGER): BOOLEAN =
  BEGIN
    RETURN Text.Equal (Lower[i], Upper[i]);
  END Constants;

PROCEDURE Loop (p: Node): INTEGER =
  VAR sum := 0;
  BEGIN
    WHILE p.next # NIL DO
      sum := 10 * sum + p.next.n;
      p := p.next;
    END;
    RETURN sum;
  END Loop;

PROCEDURE Unlink (p: Node): INTEGER =
  VAR sum := 0;
  BEGIN
    WHILE p.next # NIL DO
      sum := 10 * sum + p.next.n;
      p.next := p.next.next;
    END;
    RETURN sum;
  END Unlink;

EXCEPTION E;

PROCEDURE Raises (p, r: Node): INTEGER =
  VAR x := p.next;  y := 0;
  BEGIN
    TRY
      y := p.next.n;
      p.next := r;
      IF y > 0 THEN RAISE E END;
    EXCEPT E =>
      y := 10 * y + p.next.n;
    END;
    RETURN 100 * x.n + 100 * y + p.next.n;
  END Raises;

PROCEDURE Branch (p, r: Node;  b: BOOLEAN): INTEGER =
  VAR x := p.next;
  BEGIN
    IF b THEN p.next := r ELSE global := r END;
    RETURN 100 * x.n + p.next.n;
  END Branch;

(* only compared *)
PROCEDURE Compare (p, q: Node;  o: Sub): INTEGER =
  VAR k := 0;
  BEGIN
    IF p.next = q.next THEN INC (k, 1) END;
    IF p.next # NIL THEN INC (k, 2) END;
    IF p.prev = NIL THEN INC (k, 4) END;
    IF o.c = p.next THEN INC (k, 8) END;
    IF o.a = o.b THEN INC (k, 16) END;
    RETURN k;
  END Compare;

(* the collector runs, and moves things, between the readings *)
PROCEDURE Collected (o: Sub): INTEGER =
  VAR x := o.c;  sum := 0;
  BEGIN
    FOR i := 1 TO 20 DO
      other := NEW (Node, n := i, next := other);
      WITH y = NEW (Node, n := o.c.next.n), z = o.c DO
        IF z # x THEN INC (sum, 1000) END;
        INC (sum, y.n + o.c.next.n - z.next.n);
      END;
      IF i MOD 5 = 0 THEN
        RTCollector.Collect ();
        IF o.c # x OR o.c.next # x.next THEN INC (sum, 1000) END;
      ELSE
        RTCollectorSRC.StartCollection ();
        FOR j := 1 TO 200 DO other := NEW (Node, n := j, next := other) END;
        IF o.c # x OR o.c.next # x.next THEN INC (sum, 1000) END;
        RTCollectorSRC.FinishCollection ();
      END;
      other := NIL;
    END;
    RETURN sum;
  END Collected;

VAR
  n1 := New (1);  n2 := New (2);
  p, q, r: Node;
  o := NEW (Sub, a := n1, b := n2);
  v := NEW (Vec, 4);
  w := NEW (Row);
BEGIN
  p := New (0, n1);
  Test.checkI (Alias (p, p, n2), 102);
  p := New (0, n1);
  Test.checkI (Alias (p, New (0), n2), 101);
  Test.checkI (OtherField (p, p, n2), 101);
  Test.checkI (Called (p, n2), 102);
  p := New (0, n1);
  Test.checkI (Formal (p, p.next, n2), 102);
  p := New (0, n1);
  Test.checkI (FormalToo (p, p.next, n2), 102);
  p := New (0);  p.in.ref := n1;
  Test.checkI (WholeRecord (p, n2), 102);
  Test.checkI (WholeReferent (New (0, n1), New (0, n2)), 102);
  Test.checkI (Method (o), 102);
  global := n1;
  Test.checkI (Global (n2), 10201);
  Test.checkI (Base (New (0, n1), New (0, n2)), 102);
  Test.checkI (Nested (New (0, n1), New (0, n2)), 102);
  v[0] := n1;  v[1] := n2;
  Test.checkI (Index (v, 0), 102);
  Test.checkI (Element (v, 0, 0, n2), 102);
  Test.checkI (Element (v, 0, 1, n1), 202);
  w[0] := n1;
  Test.checkI (FixedElement (w, 0, 0, n2), 102);
  Test.checkI (FixedElement (w, 0, 1, n1), 202);
  Test.checkB (Constants (1), FALSE);
  p := New (0, New (1, New (2, New (3))));
  Test.checkI (Loop (p), 123);
  Test.checkI (Unlink (p), 123);
  Test.checkB (p.next = NIL, TRUE);
  Test.checkI (Raises (New (0, n1), n2), 1302);
  Test.checkI (Branch (New (0, n1), n2, TRUE), 102);
  Test.checkI (Branch (New (0, n1), n2, FALSE), 101);
  p := New (0, n1);  q := New (0, n1);  r := New (0, n2);
  o.c := n1;
  Test.checkI (Compare (p, q, o), 15);
  Test.checkI (Compare (p, r, o), 14);
  o.c := New (3, New (4));
  Test.checkI (Collected (o), 80);
  Test.done ();
END Main.
