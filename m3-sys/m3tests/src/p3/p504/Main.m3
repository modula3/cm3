(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* Copies of arrays and records.  First, that they copy the right elements,
   for every small length and overlap.  Then, that a copy made while another
   thread writes the same variable has only values that one of them wrote:
   never part of one and part of the other, which might be outside a
   subrange, or no reference at all. *)

MODULE Main;

IMPORT AtomicBoolean, Test, Thread;

CONST
  Max    = 40;      (* elements *)
  Rounds = 30000;

TYPE
  Short  = [0 .. 1000];                         (* 16 bits *)
  Long   = BITS 32 FOR [-5 .. 16_10000000];
  Ref    = REF INTEGER;
  Flags  = RECORD                               (* not laid out as C would *)
    r: Ref;  f: BITS 1 FOR BOOLEAN;  g: BITS 15 FOR [0 .. 32767];  n: INTEGER;
  END;
  Three  = RECORD x, y, z: Short END;
  Big    = RECORD a: ARRAY [0 .. 9] OF Ref;  s: ARRAY [0 .. 6] OF Short END;
  Kind   = {Shorts, Longs, Refs, Flagged, Threes, Fixed, Bigs, None};

VAR
  shorts : ARRAY [0 .. Max] OF Short;
  longs  : ARRAY [0 .. Max] OF Long;
  refs   := NEW (REF ARRAY OF Ref, Max);
  flags  := NEW (REF ARRAY OF Flags, Max);
  threes : ARRAY [0 .. Max] OF Three;
  fixed  : ARRAY [0 .. 16] OF Short;
  big    : Big;
  r0, r1 : Ref;
  kind   := Kind.None;
  len    := 1;
  stop   : AtomicBoolean.T;

(*---------------------------------------------------- the right elements *)

PROCEDURE Moves () =
  VAR s, s0: ARRAY [0 .. Max - 1] OF Short;
      l, l0: ARRAY [0 .. Max - 1] OF Long;
      r, q : ARRAY [0 .. Max - 1] OF Ref;
      bad  := 0;
  BEGIN
    FOR i := 0 TO Max - 1 DO
      s0[i] := 20 * i + 3;  l0[i] := 1000003 * i;  q[i] := NEW (Ref);
    END;
    FOR n := 0 TO 20 DO
      FOR from := 0 TO 5 DO
        FOR to := 0 TO 5 DO
          s := s0;  l := l0;  r := q;
          SUBARRAY (s, to, n) := SUBARRAY (s, from, n);
          SUBARRAY (l, to, n) := SUBARRAY (l, from, n);
          SUBARRAY (r, to, n) := SUBARRAY (r, from, n);
          FOR i := 0 TO Max - 1 DO
            VAR j := i;
            BEGIN
              IF to <= i AND i < to + n THEN j := i - to + from END;
              IF s[i] # s0[j] OR l[i] # l0[j] OR r[i] # q[j] THEN INC (bad) END;
            END;
          END;
        END;
      END;
    END;
    Test.checkI (bad, 0);
  END Moves;

(*-------------------------------------------------------- while written *)

PROCEDURE S (x: BOOLEAN): Short = BEGIN IF x THEN RETURN 3 ELSE RETURN 768 END END S;
PROCEDURE L (x: BOOLEAN): Long = BEGIN IF x THEN RETURN -5 ELSE RETURN 16_10000000 END END L;
PROCEDURE R (x: BOOLEAN): Ref = BEGIN IF x THEN RETURN r0 ELSE RETURN r1 END END R;

PROCEDURE Writer (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR
    x  := FALSE;
    s  : ARRAY BOOLEAN OF ARRAY [0 .. Max - 1] OF Short;
    l  : ARRAY BOOLEAN OF ARRAY [0 .. Max - 1] OF Long;
    r  : ARRAY BOOLEAN OF ARRAY [0 .. Max - 1] OF Ref;
    f  : ARRAY BOOLEAN OF Flags;
    t  : ARRAY BOOLEAN OF Three;
    d  : ARRAY BOOLEAN OF ARRAY [0 .. 16] OF Short;
    b  : ARRAY BOOLEAN OF Big;
  BEGIN
    FOR y := FALSE TO TRUE DO
      FOR i := 0 TO Max - 1 DO s[y][i] := S (y);  l[y][i] := L (y);  r[y][i] := R (y) END;
      f[y] := Flags {R (y), y, 3, 4};
      t[y] := Three {S (y), S (y), S (y)};
      FOR i := 0 TO 16 DO d[y][i] := S (y) END;
      FOR i := 0 TO 9 DO b[y].a[i] := R (y) END;
      FOR i := 0 TO 6 DO b[y].s[i] := S (y) END;
    END;
    WHILE NOT AtomicBoolean.Load (stop) DO
      x := NOT x;
      CASE kind OF
      | Kind.Shorts  => SUBARRAY (shorts, 1, len) := SUBARRAY (s[x], 0, len);
      | Kind.Longs   => SUBARRAY (longs, 1, len) := SUBARRAY (l[x], 0, len);
      | Kind.Refs    => SUBARRAY (refs^, 1, len) := SUBARRAY (r[x], 0, len);
      | Kind.Flagged => flags[1] := f[x];
      | Kind.Threes  => threes[1] := t[x];
      | Kind.Fixed   => fixed := d[x];
      | Kind.Bigs    => big := b[x];
      | Kind.None    =>
      END;
    END;
    RETURN NIL;
  END Writer;

PROCEDURE BadS (s: Short): INTEGER =
  BEGIN RETURN ORD (s # S (FALSE) AND s # S (TRUE)) END BadS;
PROCEDURE BadL (l: Long): INTEGER =
  BEGIN RETURN ORD (l # L (FALSE) AND l # L (TRUE)) END BadL;
PROCEDURE BadR (r: Ref): INTEGER =
  BEGIN RETURN ORD (r # r0 AND r # r1) END BadR;

(* One copy, and how many of its scalars nobody wrote. *)
PROCEDURE Read (): INTEGER =
  VAR
    bad := 0;
    s   : ARRAY [0 .. Max - 1] OF Short;
    l   : ARRAY [0 .. Max - 1] OF Long;
    r   : ARRAY [0 .. Max - 1] OF Ref;
  BEGIN
    CASE kind OF
    | Kind.Shorts =>
        SUBARRAY (s, 0, len) := SUBARRAY (shorts, 1, len);
        FOR i := 0 TO len - 1 DO INC (bad, BadS (s[i])) END;
    | Kind.Longs =>
        SUBARRAY (l, 0, len) := SUBARRAY (longs, 1, len);
        FOR i := 0 TO len - 1 DO INC (bad, BadL (l[i])) END;
    | Kind.Refs =>
        SUBARRAY (r, 0, len) := SUBARRAY (refs^, 1, len);
        FOR i := 0 TO len - 1 DO INC (bad, BadR (r[i])) END;
    | Kind.Flagged =>
        VAR f := flags[1]; BEGIN INC (bad, BadR (f.r)) END;
    | Kind.Threes =>
        VAR t := threes[1];
        BEGIN INC (bad, BadS (t.x) + BadS (t.y) + BadS (t.z)) END;
    | Kind.Fixed =>
        VAR d := fixed;
        BEGIN FOR i := 0 TO 16 DO INC (bad, BadS (d[i])) END END;
    | Kind.Bigs =>
        VAR b := big;
        BEGIN
          FOR i := 0 TO 9 DO INC (bad, BadR (b.a[i])) END;
          FOR i := 0 TO 6 DO INC (bad, BadS (b.s[i])) END;
        END;
    | Kind.None =>
    END;
    RETURN bad;
  END Read;

PROCEDURE Race (k: Kind;  n: INTEGER) =
  VAR t: Thread.T;  bad := 0;
  BEGIN
    kind := k;  len := n;
    AtomicBoolean.Store (stop, FALSE);
    t := Thread.Fork (NEW (Thread.Closure, apply := Writer));
    FOR i := 1 TO Rounds DO INC (bad, Read ()) END;
    AtomicBoolean.Store (stop, TRUE);
    EVAL Thread.Join (t);
    Test.checkI (bad, 0);
  END Race;

BEGIN
  Moves ();
  r0 := NEW (Ref);
  FOR i := 1 TO 5000 DO r1 := NEW (Ref) END;  (* not near r0 *)
  FOR i := 0 TO Max DO
    shorts[i] := S (TRUE);  longs[i] := L (TRUE);  threes[i] := Three {S (TRUE), S (TRUE), S (TRUE)};
  END;
  FOR i := 0 TO Max - 1 DO refs[i] := r0;  flags[i] := Flags {r0, TRUE, 3, 4} END;
  FOR i := 0 TO 16 DO fixed[i] := S (TRUE) END;
  FOR i := 0 TO 9 DO big.a[i] := r0 END;
  FOR i := 0 TO 6 DO big.s[i] := S (TRUE) END;
  Race (Kind.Shorts, 1);  Race (Kind.Shorts, 3);  Race (Kind.Shorts, 17);
  Race (Kind.Longs, 1);   Race (Kind.Longs, 5);
  Race (Kind.Refs, 1);    Race (Kind.Refs, 11);
  Race (Kind.Flagged, 1);
  Race (Kind.Threes, 1);
  Race (Kind.Fixed, 17);
  Race (Kind.Bigs, 1);
  Test.done ();
END Main.
