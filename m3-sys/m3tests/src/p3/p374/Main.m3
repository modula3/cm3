(* A record laid out as bits that holds an address (see p373), as a field
   and as the elements of an array field of an ordinary record constant,
   and that record as the element of a constant array.  The inner image is
   a struct of byte runs and pointers where the outer type declares bytes;
   each lowering lays the outer constant out by its members as written. *)
MODULE Main;
IMPORT IO, Fmt;
TYPE
  PR = RECORD f: BITS 4 FOR [0 .. 15];  b: BITS 4 FOR [0 .. 15];  t: TEXT;  n: INTEGER END;
  Outer = RECORD a: INTEGER;  p: PR;  name: TEXT;  q: ARRAY [0 .. 1] OF PR END;
CONST
  CP = PR {7, 9, "inner", 300};
  CO = Outer {1, CP, "outer", ARRAY [0 .. 1] OF PR {CP, PR {1, 2, NIL, 3}}};
  AO = ARRAY [0 .. 1] OF Outer {CO, Outer {2, PR {3, 4, "x", 5}, NIL, ARRAY [0 .. 1] OF PR {CP, ..}}};
VAR g := CO;  ga := AO;  i := 1;
PROCEDURE T (t: TEXT): TEXT = BEGIN IF t = NIL THEN RETURN "NIL" ELSE RETURN t END END T;
PROCEDURE Show (tag: TEXT;  READONLY o: Outer) =
  BEGIN
    IO.Put (tag & ": " & Fmt.Int (o.a) & " " & Fmt.Int (o.p.f) & Fmt.Int (o.p.b) & " " & T (o.p.t) & " " & Fmt.Int (o.p.n)
            & " " & T (o.name) & " " & T (o.q[0].t) & " " & T (o.q[1].t) & " " & Fmt.Int (o.q[1].n + o.q[i].f) & "\n");
  END Show;
BEGIN
  Show ("CO", CO);  Show ("g", g);  Show ("AO[1]", AO[i]);  Show ("ga[0]", ga[i - 1]);  Show ("ga[1]", ga[i]);
END Main.
