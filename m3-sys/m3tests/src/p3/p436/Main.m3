(* Fields of no size: an empty array, an empty set.  A record's later
   fields are at the same offsets as if the empty field were not there,
   and M3C's C struct has no member for it: C++ gives an empty type a
   byte, which would put the later fields past their Modula-3 offsets
   (and #1668's offset checks then stopped the C compiler).  Equality of
   such records compares their other fields. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  E = ARRAY [1..0] OF BITS 3 FOR [0..7];
  ES = SET OF [1..0];
  RE = RECORD e: E;  n: INTEGER END;
  OE = OBJECT e: E;  s: ES;  n: INTEGER END;

  E4 = ARRAY [1..0] OF BITS 4 FOR [0..15];
  R = RECORD e: E4;  i: INTEGER END;
  R5 = RECORD e: E4;  a, b, c, d, f: INTEGER END;
  R6 = RECORD e: E4;  c: CHAR;  f: INTEGER END;

EXCEPTION XS (ES);

VAR
  ge: E;  gs: ES;  go := NEW (OE, n := 3);  gref := NEW (REF E);
  groe := NEW (REF ARRAY OF E, 2);

PROCEDURE P (s: TEXT;  i: INTEGER) =
  BEGIN IO.Put (s & "=" & Fmt.Int (i) & "\n") END P;

PROCEDURE T1 () = VAR e: E;  BEGIN P ("T1", NUMBER (e)) END T1;
PROCEDURE T2 () = VAR s: ES;  BEGIN s := ES {};  P ("T2", ORD (s = ES {})) END T2;
PROCEDURE Callee (e: E): INTEGER = BEGIN RETURN NUMBER (e) + 10 END Callee;
PROCEDURE T3 () = BEGIN P ("T3", Callee (ge)) END T3;
PROCEDURE RetS (): ES = BEGIN RETURN gs END RetS;
PROCEDURE T4 () = BEGIN P ("T4", ORD (RetS () = gs)) END T4;
PROCEDURE T5 () = BEGIN WITH w = go.e DO P ("T5", NUMBER (w) + go.n) END END T5;
PROCEDURE T6 () = BEGIN WITH w = gref^ DO P ("T6", NUMBER (w)) END END T6;
PROCEDURE T7 () = BEGIN WITH w = groe^ DO P ("T7", NUMBER (w)) END END T7;
PROCEDURE T8 () = BEGIN WITH w = E {} DO P ("T8", NUMBER (w)) END END T8;
PROCEDURE T9 () =
  BEGIN TRY RAISE XS (gs) EXCEPT XS (s) => P ("T9", ORD (s = gs)) END END T9;
PROCEDURE T10 () = VAR r: RE;  BEGIN r.n := 4;  P ("T10", r.n + NUMBER (r.e)) END T10;
PROCEDURE T11 () = BEGIN go.s := gs;  ge := go.e;  P ("T11", go.n) END T11;
PROCEDURE T12 () =
  VAR z: ARRAY [1..0] OF INTEGER;  BEGIN WITH w = z DO P ("T12", NUMBER (w)) END END T12;

PROCEDURE B (v: BOOLEAN) = BEGIN IO.Put (Fmt.Bool (v) & "\n") END B;
PROCEDURE P2 (READONLY p, q: R): BOOLEAN = BEGIN RETURN p = q END P2;
PROCEDURE P3 (READONLY p, q: R5): BOOLEAN = BEGIN RETURN p = q END P3;
PROCEDURE P4 (READONLY p, q: R6): BOOLEAN = BEGIN RETURN p = q END P4;

PROCEDURE Equality () =
  VAR x, y: R;  u, v: R5;  s, t: R6;
  BEGIN
    x.i := 1;  y.i := 1;  u.d := 2;  v.d := 3;
    s.c := 'a';  t.c := 'a';  s.f := 1;  t.f := 1;
    B (P2 (x, y));  B (P3 (u, v));  B (P4 (s, t));
    B (x = y);  B (u = v);  B (s = t);
  END Equality;

BEGIN
  T1 ();  T2 ();  T3 ();  T4 ();  T5 ();  T6 ();  T7 ();  T8 ();  T9 ();  T10 ();
  T11 ();  T12 ();
  Equality ();
END Main.
