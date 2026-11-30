(* Constants of a record laid out as bits (it has BITS fields) that also
   holds addresses: a TEXT, a procedure, a NIL reference.  Alone, as the
   elements of constant arrays, and as the initial values of globals.  The
   record is bytes to MSIR, and a byte cannot hold an address the linker
   fills in, so the constant's image is the bytes around the pointers and
   the pointers. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Proc = PROCEDURE (x: INTEGER): INTEGER;
  Q4   = ARRAY [0 .. 3] OF BITS 2 FOR [0 .. 3];
  PR   = RECORD
           f: BITS 4 FOR [0 .. 15];
           b: BITS 1 FOR BOOLEAN;
           d: BITS 5 FOR [-16 .. 15] := -7;
           t: TEXT;
           p: Proc;
           r: REF INTEGER;
           n: INTEGER;
           q: Q4;
           u: TEXT;
         END;

PROCEDURE Twice (x: INTEGER): INTEGER =
  BEGIN
    RETURN 2 * x;
  END Twice;

CONST
  C1 = PR {f := 7, b := TRUE, t := "one", p := Twice, r := NIL, n := 300,
           q := Q4 {1, 2, 3, 0}, u := NIL};
  C2 = PR {f := 9, b := FALSE, d := 5, t := NIL, p := NIL, r := NIL, n := -4,
           q := Q4 {3, ..}, u := "two"};
  F  = ARRAY [0 .. 2] OF PR {C1, C2, C1};
  O  = ARRAY OF PR {C2, C1};

VAR
  g1 := C1;
  g2 := C2;
  gf := F;
  i  := 1;

PROCEDURE Txt (t: TEXT): TEXT =
  BEGIN
    IF t = NIL THEN RETURN "NIL" ELSE RETURN t END;
  END Txt;

PROCEDURE Show (tag: TEXT;  READONLY r: PR) =
  VAR called := -1;
  BEGIN
    IF r.p # NIL THEN called := r.p (21) END;
    IO.Put (tag & ": " & Fmt.Int (r.f) & " " & Fmt.Bool (r.b) & " "
            & Fmt.Int (r.d) & " " & Txt (r.t) & " " & Fmt.Int (called) & " "
            & Fmt.Bool (r.r = NIL) & " " & Fmt.Int (r.n) & " "
            & Fmt.Int (r.q[0]) & Fmt.Int (r.q[1]) & Fmt.Int (r.q[2])
            & Fmt.Int (r.q[3]) & " " & Txt (r.u) & "\n");
  END Show;

BEGIN
  Show ("C1", C1);
  Show ("C2", C2);
  Show ("F[1]", F[i]);
  Show ("F[2]", F[i + 1]);
  Show ("O[0]", O[i - 1]);
  Show ("O[1]", O[i]);
  Show ("g1", g1);
  Show ("g2", g2);
  Show ("gf[1]", gf[i]);
  Show ("gf[0]", gf[i - 1]);
  gf[i].t := "new";  gf[i].f := 1;  gf[i].p := Twice;
  Show ("gf[1] changed", gf[i]);
  Show ("F[1] as before", F[i]);
  IO.Put (Fmt.Int (NUMBER (O)) & " " & Txt (F[2].t) & Txt (O[0].u) & "\n");
END Main.
