(* INC (v, n) and DEC (v, n) locate v first, then evaluate n, then read v:
   what n's evaluation stores in v is kept, and what it does to a subscript
   or a pointer in v does not change which variable is updated. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt;

TYPE
  Tree = REF RECORD v: INTEGER;  l, r: Tree := NIL END;
  A    = ARRAY [0..3] OF INTEGER;
  Rec  = RECORD a: BITS 4 FOR [0..15];  b: BITS 12 FOR [0..4095] END;
  Pack = ARRAY [0..3] OF BITS 4 FOR [0..15];

VAR
  total := 0;  root: Tree;  i: INTEGER;  a: A;  rec: Rec;  pack: Pack;
  ref, first := NEW (REF INTEGER);  adr: ADDRESS;  byte: [0..255];  calls := 0;
  long: LONGINT;

PROCEDURE P (name: TEXT;  a, b, c: INTEGER := 0) =
  BEGIN
    IO.Put (name & " " & Fmt.Int (a) & " " & Fmt.Int (b) & " " & Fmt.Int (c) & "\n");
  END P;

PROCEDURE New (v: INTEGER;  l, r: Tree := NIL): Tree =
  BEGIN RETURN NEW (Tree, v := v, l := l, r := r) END New;

PROCEDURE Sum (t: Tree): INTEGER =
  (* the sum over t, of which its root's v is left to the caller to add *)
  BEGIN
    IF t = NIL THEN RETURN 0 END;
    INC (total, Sum (t.l));
    INC (total, Sum (t.r));
    RETURN t.v;
  END Sum;

PROCEDURE F (): INTEGER =
  BEGIN
    total := total + 100;  i := 2;  rec.b := 50;  byte := 200;  long := 70L;
    pack[1] := 9;  ref := NEW (REF INTEGER);  ref^ := 1000;
    adr := adr + 16;
    RETURN 1;
  END F;

PROCEDURE Index (): INTEGER = BEGIN INC (calls);  RETURN 1 END Index;

BEGIN
  root := New (1, New (2, New (4), New (5)), New (3));
  INC (total, Sum (root));                       P ("tree", total);
  total := 0;  INC (total, F ());                P ("INC", total);
  total := 0;  DEC (total, F ());                P ("DEC", total);
  a := A {0, ..};  i := 0;  INC (a[i], F ());    P ("a[i]", a[0], a[2]);
  a := A {0, ..};  i := 0;  DEC (a[i], F ());    P ("a[i]", a[0], a[2]);
  rec.b := 1;  INC (rec.b, F ());                P ("packed field", rec.b);
  pack := Pack {0, ..};  INC (pack[1], F ());    P ("packed element", pack[1], pack[0], pack[2]);
  byte := 1;  DEC (byte, F ());                  P ("subrange", byte);
  long := 1L;  INC (long, VAL (F (), LONGINT));  P ("LONGINT", VAL (long, INTEGER));
  first^ := 5;  ref := first;  INC (ref^, F ()); P ("ref^", first^, ref^);
  adr := ADR (a);  INC (adr, F ());              P ("ADDRESS", adr - ADR (a));
  INC (a[Index ()], F ());                       P ("designator evaluated", calls);
END Main.
