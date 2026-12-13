(* Address constants other than NIL, in code and in the static images of
   globals and of constants; and LOOPHOLE to an open array, as a value. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt;

TYPE
  R     = RECORD a: ADDRESS;  n: INTEGER END;
  Byte  = BITS 8 FOR [0 .. 255];
  Open  = ARRAY OF Byte;
  Bytes = ARRAY [0 .. BYTESIZE (INTEGER) - 1] OF Byte;

CONST
  A8 = NIL + 8;
  CR = R {A8, 3};

VAR
  ga: ADDRESS := NIL + 24;
  gr := CR;
  gr2 := R {NIL + 40, 4};
  gn: ADDRESS := NIL;
  arr := ARRAY [0 .. 1] OF ADDRESS {NIL + 16, NIL};

PROCEDURE I (s: TEXT;  v: INTEGER) =
  BEGIN
    IO.Put (s & " = " & Fmt.Int (v) & "\n");
  END I;

PROCEDURE D (p: ADDRESS := NIL + 32): INTEGER =
  BEGIN
    RETURN p - NIL;
  END D;

PROCEDURE Local () =
  VAR
    la: ADDRESS := A8 + 4;
    lr := CR;
    larr := ARRAY [0 .. 1] OF ADDRESS {NIL + 16, NIL};
  BEGIN
    I ("local", LOOPHOLE (la, INTEGER));
    I ("local record", LOOPHOLE (lr.a, INTEGER) + lr.n);
    I ("local array", LOOPHOLE (larr[0], INTEGER) + ORD (larr[1] = NIL));
    I ("default", D ());
    I ("actual", D (A8 - 4));
    I ("compare", ORD (A8 > NIL) + 2 * ORD (la = A8 + 4) + 4 * ORD (la < A8));
  END Local;

PROCEDURE F (): INTEGER =
  BEGIN
    RETURN 16_01020304;
  END F;

PROCEDURE Sum (READONLY a: Open): INTEGER =
  BEGIN
    RETURN a[0] + 10 * a[1] + 100 * a[2] + 1000 * a[3];
  END Sum;

(* The integers' bytes are set as bytes, so that the sums of the first
   four do not depend on the target's byte order. *)
PROCEDURE Loophole () =
  VAR i: INTEGER;  j: INTEGER;  b: Bytes;
  BEGIN
    LOOPHOLE (i, Bytes) := Bytes {4, 3, 2, 1, ..};
    j := i;
    I ("number", ORD (NUMBER (LOOPHOLE (i, Open)) = BYTESIZE (INTEGER)));
    I ("last", ORD (LAST (LOOPHOLE (F (), Open)) = BYTESIZE (INTEGER) - 1));
    b := LOOPHOLE (i, Open);
    I ("assign", Sum (b));
    I ("equal", ORD (LOOPHOLE (i, Open) = LOOPHOLE (j, Open)));
    INC (LOOPHOLE (j, Bytes)[0]);
    I ("unequal", ORD (LOOPHOLE (i, Open) = LOOPHOLE (j, Open)));
    I ("actual", Sum (LOOPHOLE (j, Open)));
  END Loophole;

BEGIN
  I ("global", LOOPHOLE (ga, INTEGER));
  I ("global record", LOOPHOLE (gr.a, INTEGER) + gr.n);
  I ("global constructor", LOOPHOLE (gr2.a, INTEGER) + gr2.n);
  I ("global nil", ORD (gn = NIL));
  I ("global array", LOOPHOLE (arr[0], INTEGER) + ORD (arr[1] = NIL));
  I ("constant", LOOPHOLE (CR.a, INTEGER));
  Local ();
  Loophole ();
END Main.
