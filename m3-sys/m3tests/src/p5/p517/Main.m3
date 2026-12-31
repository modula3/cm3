(* The address of part of a local variable, computed at run time and stored in
   a field or an element of another variable, which a procedure is then given.
   What the procedure reads through it was stored before the call, and what
   the procedure stores through it is read after the call.  With optimization
   the gcc back end lost stores to the local: its points-to analysis forgot a
   pointer that was stored in part of a variable.  It did so in one way if the
   procedure was inlined, and in another if not, so each is called both
   directly and through a variable, which no back end inlines. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt;

TYPE
  A = ARRAY [0..3] OF INTEGER;
  P = UNTRACED REF INTEGER;
  R = RECORD n: INTEGER;  p: ADDRESS END;
  Q = ARRAY [0..1] OF ADDRESS;

VAR
  one := 1;
  readR := ReadR;  readQ := ReadQ;  writeR := WriteR;

PROCEDURE ReadR (READONLY r: R): INTEGER =
  VAR sum := 0;
  BEGIN
    FOR i := 0 TO r.n - 1 DO
      INC (sum, LOOPHOLE (r.p + i * ADRSIZE (INTEGER), P)^);
    END;
    RETURN sum;
  END ReadR;

PROCEDURE ReadQ (READONLY q: Q): INTEGER =
  BEGIN
    RETURN LOOPHOLE (q[0], P)^ + LOOPHOLE (q[1], P)^;
  END ReadQ;

PROCEDURE WriteR (READONLY r: R) =
  BEGIN
    LOOPHOLE (r.p, P)^ := 7;
  END WriteR;

PROCEDURE Field (i: INTEGER): INTEGER =
  VAR a: A;  r: R;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    r.n := 3;
    r.p := ADR (a) + i * ADRSIZE (INTEGER);
    RETURN ReadR (r);
  END Field;

PROCEDURE FieldV (i: INTEGER): INTEGER =
  VAR a: A;  r: R;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    r.n := 3;
    r.p := ADR (a) + i * ADRSIZE (INTEGER);
    RETURN readR (r);
  END FieldV;

PROCEDURE Element (i: INTEGER): INTEGER =
  VAR a: A;  q: Q;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    q[0] := ADR (a) + i * ADRSIZE (INTEGER);
    q[1] := ADR (a) + (i + 1) * ADRSIZE (INTEGER);
    RETURN ReadQ (q);
  END Element;

PROCEDURE ElementV (i: INTEGER): INTEGER =
  VAR a: A;  q: Q;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    q[0] := ADR (a) + i * ADRSIZE (INTEGER);
    q[1] := ADR (a) + (i + 1) * ADRSIZE (INTEGER);
    RETURN readQ (q);
  END ElementV;

PROCEDURE Written (i: INTEGER): INTEGER =
  VAR a: A;  r: R;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    r.n := 1;
    r.p := ADR (a) + i * ADRSIZE (INTEGER);
    WriteR (r);
    RETURN a[1];
  END Written;

PROCEDURE WrittenV (i: INTEGER): INTEGER =
  VAR a: A;  r: R;
  BEGIN
    a[0] := 1;  a[1] := 20;  a[2] := 300;  a[3] := 4000;
    r.n := 1;
    r.p := ADR (a) + i * ADRSIZE (INTEGER);
    writeR (r);
    RETURN a[1];
  END WrittenV;

PROCEDURE Check (what: TEXT;  got, want: INTEGER) =
  BEGIN
    IF got = want
      THEN IO.Put (what & " ok\n");
      ELSE IO.Put (what & " " & Fmt.Int (got) & " not " & Fmt.Int (want) & "\n");
    END;
  END Check;

BEGIN
  Check ("field", Field (one), 4320);
  Check ("field, by variable", FieldV (one), 4320);
  Check ("element", Element (one), 320);
  Check ("element, by variable", ElementV (one), 320);
  Check ("written", Written (one), 7);
  Check ("written, by variable", WrittenV (one), 7);
END Main.
