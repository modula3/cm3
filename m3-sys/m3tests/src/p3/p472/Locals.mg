GENERIC MODULE Locals ();
(* Each procedure reads a local that nothing has stored, after Junk has
   left non-zero values where its frame will be.  Its value is arbitrary
   in the language, but fixed: two reads agree, and a branch on it goes
   one way.  cm3 makes it zero, on every back end. *)
IMPORT Fmt;
FROM Help IMPORT Junk, Use, Chk;

VAR how: TEXT;

PROCEDURE Int () =
  VAR i: INTEGER;  a, b: INTEGER;
  BEGIN
    a := i;  Use (0);  b := i;
    Chk (how & " INTEGER: two reads agree", a = b, b - a);
    Chk (how & " INTEGER: i = i", i = i, i);
    IF i = 0 THEN
      Chk (how & " INTEGER: branch on i = 0 consistent", i = 0, i);
    ELSE
      Chk (how & " INTEGER: branch on i # 0 consistent", i # 0, i);
    END;
    Chk (how & " INTEGER: zero", i = 0, i);
  END Int;

PROCEDURE Ch () =
  VAR c: CHAR;  x, y: CHAR;
  BEGIN
    x := c;  Use (0);  y := c;
    Chk (how & " CHAR: two reads agree", x = y, ORD (y) - ORD (x));
    IF c = 'a' THEN
      Chk (how & " CHAR: branch on c = 'a' consistent", c = 'a', ORD (c));
    ELSE
      Chk (how & " CHAR: branch on c # 'a' consistent", c # 'a', ORD (c));
    END;
    Chk (how & " CHAR: NUL", c = '\000', ORD (c));
  END Ch;

PROCEDURE Real () =
  VAR r: LONGREAL;
  BEGIN
    Use (0);
    Chk (how & " LONGREAL: zero", r = 0.0D0, 0);
  END Real;

PROCEDURE Ret (): INTEGER =
  VAR i: INTEGER;
  BEGIN
    EVAL Junk ();
    RETURN i;
  END Ret;

TYPE
  Rec = RECORD a: INTEGER;  c: CHAR;  b: INTEGER END;
  Arr = ARRAY [0 .. 7] OF INTEGER;

PROCEDURE Record () =
  VAR r: Rec;  a, b: INTEGER;
  BEGIN
    a := r.a;  Use (0);  b := r.a;
    Chk (how & " RECORD: two reads agree", a = b, b - a);
    Chk (how & " RECORD: zero", r.a = 0 AND r.b = 0 AND r.c = '\000', r.a);
  END Record;

PROCEDURE Array () =
  VAR v: Arr;  a, b: INTEGER;
  BEGIN
    a := v[3];  Use (0);  b := v[3];
    Chk (how & " ARRAY: two reads agree", a = b, b - a);
    FOR k := FIRST (v) TO LAST (v) DO
      Chk (how & " ARRAY: element " & Fmt.Int (k) & " zero", v[k] = 0, v[k]);
    END;
  END Array;

(* Up-level: u only read in the nested procedure, w also written there, ur
   a record (in C from the CG walk, members of Outer's frame structure;
   through MSIR, lambda lifting passes u's value and w's address); n the
   nested procedure's own. *)
PROCEDURE Outer () =
  VAR u, w: INTEGER;  ur: Rec;
  PROCEDURE Inner () =
    VAR n: INTEGER;  a, b: INTEGER;
    BEGIN
      a := u;  Use (0);  b := u;
      Chk (how & " up-level read: two reads agree", a = b, b - a);
      Chk (how & " up-level read: zero", u = 0, u);
      Chk (how & " up-level written: zero", w = 0, w);
      w := w + 1;
      Chk (how & " up-level record: zero", ur.a = 0 AND ur.b = 0, ur.b);
      a := n;  Use (0);  b := n;
      Chk (how & " nested local: two reads agree", a = b, b - a);
      Chk (how & " nested local: zero", n = 0, n);
    END Inner;
  BEGIN
    Inner ();
    Chk (how & " up-level written: one after", w = 1, w);
  END Outer;

(* A block's variable starts anew each time the block is entered. *)
PROCEDURE Loop () =
  BEGIN
    FOR k := 1 TO 3 DO
      VAR v: INTEGER;
      BEGIN
        Chk (how & " block local, entry " & Fmt.Int (k) & ": zero", v = 0, v);
        v := k;  Use (v);
      END;
    END;
  END Loop;

(* b is read by a's initializer, before its own stores it. *)
PROCEDURE Early () =
  VAR a := b;  b: INTEGER := 7;
  BEGIN
    Chk (how & " read before its initializer: zero", a = 0, a);
    Chk (how & " its initializer after", b = 7, b);
  END Early;

PROCEDURE Run (h: TEXT) =
  BEGIN
    how := h;
    EVAL Junk ();  Int ();
    EVAL Junk ();  Ch ();
    EVAL Junk ();  Real ();
    WITH i = Ret () DO Chk (how & " returned local: zero", i = 0, i) END;
    EVAL Junk ();  Record ();
    EVAL Junk ();  Array ();
    EVAL Junk ();  Outer ();
    EVAL Junk ();  Loop ();
    EVAL Junk ();  Early ();
  END Run;

BEGIN
END Locals.
