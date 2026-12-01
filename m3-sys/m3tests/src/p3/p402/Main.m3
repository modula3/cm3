(* Records are equal when their fields are, and arrays when their elements
   are (2.6.11).  A floating-point field is compared as a number: 0.0
   equals -0.0, and a NaN equals nothing, itself included.

   A record or an array with no padding in it was compared as bits,
   whatever it held.  So two that differed only in the sign of a zero were
   different, and one that held a NaN was equal to itself.  One with
   padding was compared field by field, and was right.

   Each line: two values that differ in the sign of a zero, = then #; the
   same with a NaN in each; two that differ; two that are the same. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Padded = RECORD c: CHAR;  x: LONGREAL END;
  Pair   = RECORD x, y: LONGREAL END;
  Vec    = ARRAY [0 .. 1] OF REAL;
  Long   = ARRAY [0 .. 9] OF LONGREAL;   (* more than is compared unrolled *)
  Nest   = RECORD p: Pair;  v: Vec END;
  Ext    = RECORD e, f: EXTENDED END;
  Grid   = ARRAY [0 .. 1], [0 .. 2] OF LONGREAL;

VAR
  z := 0.0d0;  zr := 0.0;  ze := 0.0x0;
  one, two, nan: LONGREAL;  nanr: REAL;  nane: EXTENDED;

PROCEDURE B (v: BOOLEAN) =
  BEGIN
    IO.Put (Fmt.Bool (v) & " ");
  END B;

PROCEDURE DoPadded () =
  VAR a, b: Padded;
  BEGIN
    IO.Put ("Padded: ");
    a.c := 'a';  b.c := 'a';
    a.x := z;    b.x := -z;    B (a = b);  B (a # b);
    a.x := nan;  b.x := nan;   B (a = b);  B (a # b);
    a.x := one;  b.x := two;   B (a = b);
    b.x := one;                B (a = b);
    IO.Put ("\n");
  END DoPadded;

PROCEDURE DoPair () =
  VAR a, b: Pair;
  BEGIN
    IO.Put ("Pair:   ");
    a.x := one;  b.x := one;
    a.y := z;    b.y := -z;    B (a = b);  B (a # b);
    a.y := nan;  b.y := nan;   B (a = b);  B (a # b);
    a.y := one;  b.y := two;   B (a = b);
    b.y := one;                B (a = b);
    IO.Put ("\n");
  END DoPair;

PROCEDURE DoVec () =
  VAR a, b: Vec;
  BEGIN
    IO.Put ("Vec:    ");
    a[0] := 1.0;   b[0] := 1.0;
    a[1] := zr;    b[1] := -zr;   B (a = b);  B (a # b);
    a[1] := nanr;  b[1] := nanr;  B (a = b);  B (a # b);
    a[1] := 1.0;   b[1] := 2.0;   B (a = b);
    b[1] := 1.0;                  B (a = b);
    IO.Put ("\n");
  END DoVec;

PROCEDURE DoLong () =
  VAR a, b: Long;
  BEGIN
    IO.Put ("Long:   ");
    FOR i := FIRST (a) TO LAST (a) DO a[i] := one;  b[i] := one END;
    a[7] := z;    b[7] := -z;    B (a = b);  B (a # b);
    a[7] := nan;  b[7] := nan;   B (a = b);  B (a # b);
    a[7] := one;  b[7] := two;   B (a = b);
    b[7] := one;                 B (a = b);
    IO.Put ("\n");
  END DoLong;

PROCEDURE DoNest () =
  VAR a, b: Nest;
  BEGIN
    IO.Put ("Nest:   ");
    a.p.x := one;  a.p.y := two;  a.v[0] := 1.0;  a.v[1] := 2.0;  b := a;
    a.p.y := z;    b.p.y := -z;      B (a = b);  B (a # b);
    a.p.y := two;  b.p.y := two;
    a.v[0] := nanr;  b.v[0] := nanr; B (a = b);  B (a # b);
    a.v[0] := 1.0;   b.v[0] := 2.0;  B (a = b);
    b.v[0] := 1.0;                   B (a = b);
    IO.Put ("\n");
  END DoNest;

PROCEDURE DoExt () =
  VAR a, b: Ext;
  BEGIN
    IO.Put ("Ext:    ");
    a.e := 1.0x0;  b.e := 1.0x0;
    a.f := ze;     b.f := -ze;     B (a = b);  B (a # b);
    a.f := nane;   b.f := nane;    B (a = b);  B (a # b);
    a.f := 1.0x0;  b.f := 2.0x0;   B (a = b);
    b.f := 1.0x0;                  B (a = b);
    IO.Put ("\n");
  END DoExt;

PROCEDURE DoGrid () =
  VAR a, b: Grid;
  BEGIN
    IO.Put ("Grid:   ");
    FOR i := 0 TO 1 DO FOR j := 0 TO 2 DO a[i, j] := one;  b[i, j] := one END END;
    a[1, 1] := z;    b[1, 1] := -z;    B (a = b);  B (a # b);
    a[1, 1] := nan;  b[1, 1] := nan;   B (a = b);  B (a # b);
    a[1, 1] := one;  b[1, 1] := two;   B (a = b);
    b[1, 1] := one;                    B (a = b);
    IO.Put ("\n");
  END DoGrid;

PROCEDURE DoOpen () =
  VAR
    a := NEW (REF ARRAY OF LONGREAL, 5);  b := NEW (REF ARRAY OF LONGREAL, 5);
    p := NEW (REF ARRAY OF Pair, 3);      q := NEW (REF ARRAY OF Pair, 3);
  BEGIN
    IO.Put ("Open:   ");
    FOR i := 0 TO 4 DO a[i] := one;  b[i] := one END;
    a[3] := z;    b[3] := -z;    B (a^ = b^);  B (a^ # b^);
    a[3] := nan;  b[3] := nan;   B (a^ = b^);  B (a^ # b^);
    a[3] := one;  b[3] := two;   B (a^ = b^);
    b[3] := one;                 B (a^ = b^);
    IO.Put ("\n");
    IO.Put ("OpenRec:");
    FOR i := 0 TO 2 DO p[i].x := one;  p[i].y := two;  q[i] := p[i] END;
    p[2].x := z;    q[2].x := -z;    B (p^ = q^);  B (p^ # q^);
    p[2].x := nan;  q[2].x := nan;   B (p^ = q^);  B (p^ # q^);
    p[2].x := one;  q[2].x := two;   B (p^ = q^);
    q[2].x := one;                   B (p^ = q^);
    IO.Put ("\n");
  END DoOpen;

PROCEDURE Branch (v: BOOLEAN) =
  BEGIN
    IF v THEN IO.Put ("yes ") ELSE IO.Put ("no ") END;
  END Branch;

PROCEDURE DoIf () =
  (* the comparison as the condition of an IF, which is compiled apart *)
  VAR a, b: Pair;  v, w: Vec;
  BEGIN
    IO.Put ("IF:     ");
    a.x := one;  b.x := one;  a.y := z;  b.y := -z;
    IF a = b THEN Branch (TRUE) ELSE Branch (FALSE) END;
    IF a # b THEN Branch (TRUE) ELSE Branch (FALSE) END;
    a.y := nan;  b.y := nan;
    IF a = b THEN Branch (TRUE) ELSE Branch (FALSE) END;
    IF a # b THEN Branch (TRUE) ELSE Branch (FALSE) END;
    v[0] := zr;  w[0] := -zr;  v[1] := 1.0;  w[1] := 1.0;
    IF v = w THEN Branch (TRUE) ELSE Branch (FALSE) END;
    v[1] := nanr;  w[1] := nanr;
    IF v = w THEN Branch (TRUE) ELSE Branch (FALSE) END;
    IO.Put ("\n");
  END DoIf;

BEGIN
  one := 1.0d0 + z;  two := 2.0d0 + z;
  nan := z / z;  nanr := zr / zr;  nane := ze / ze;
  DoPadded ();  DoPair ();  DoVec ();  DoLong ();  DoNest ();  DoExt ();
  DoGrid ();  DoOpen ();  DoIf ();
END Main.
