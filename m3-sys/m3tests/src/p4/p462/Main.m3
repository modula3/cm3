(* The results of a set's IN, = and # are INTEGER values: M3CG gives
   set_member, set_eq and set_ne a result of an integer type.  For a set of
   more than one word, the gcc back end (m3cc) built them as one-byte
   booleans instead, and a call passes an argument as built, so an INTEGER
   parameter given ORD (i IN s) or ORD (a = b) had in its upper bits
   whatever the register or stack slot held before.

   Checked here, for sets of more than one word: ORD (i IN s), ORD (a = b),
   ORD (a # b), and ORD of a < b, a <= b, a > b and a >= b, passed as
   INTEGER arguments (in registers and, past the sixth, on the stack after
   all-ones arguments to another call), stored in INTEGER variables and
   returned as INTEGER results. *)
MODULE Main;
IMPORT IO, Fmt, Check;
FROM Check IMPORT Chk, Chk8, Junk;

TYPE
  E = [0 .. 199];
  S = SET OF E;  (* several words, with 32-bit or 64-bit words *)

CONST X = -1;  (* all ones *)

VAR
  sixes, threes, fives, empty: S;
  all := S {FIRST (E) .. LAST (E)};

PROCEDURE In (i: INTEGER;  READONLY s: S): INTEGER =
  BEGIN
    RETURN ORD (i IN s);
  END In;

PROCEDURE Members (what: TEXT;  READONLY s: S;  m: INTEGER) =
  (* s should be the multiples of m in S, or none if m = 0. *)
  VAR want, v: INTEGER;
  BEGIN
    FOR i := FIRST (E) TO LAST (E) DO
      want := ORD (m # 0 AND i MOD m = 0);
      Junk (X, X, X, X, X, X);
      Chk (what & " " & Fmt.Int (i), ORD (i IN s), want);
      Junk (X, X, X, X, X, X);
      Chk8 (what & " " & Fmt.Int (i),
            ORD (i IN s), ORD (i IN s), ORD (i IN s), ORD (i IN s),
            ORD (i IN s), ORD (i IN s), ORD (i IN s), ORD (i IN s),
            ARRAY OF INTEGER {want, want, want, want,
                              want, want, want, want});
      v := ORD (i IN s);
      Chk (what & " " & Fmt.Int (i) & " stored", v, want);
      Chk (what & " " & Fmt.Int (i) & " returned", In (i, s), want);
    END;
  END Members;

PROCEDURE Compare (what: TEXT;  READONLY a, b: S;
                   eq, ne, lt, le, gt, ge: BOOLEAN) =
  VAR v: INTEGER;
  BEGIN
    Junk (X, X, X, X, X, X);
    Chk8 (what,
          ORD (a = b), ORD (a # b), ORD (a < b), ORD (a <= b),
          ORD (a > b), ORD (a >= b), ORD (b = a), ORD (b # a),
          ARRAY OF INTEGER {ORD (eq), ORD (ne), ORD (lt), ORD (le),
                            ORD (gt), ORD (ge), ORD (eq), ORD (ne)});
    Junk (X, X, X, X, X, X);
    Chk (what & " =", ORD (a = b), ORD (eq));
    Junk (X, X, X, X, X, X);
    Chk (what & " #", ORD (a # b), ORD (ne));
    v := ORD (a = b);
    Chk (what & " = stored", v, ORD (eq));
    v := ORD (a # b);
    Chk (what & " # stored", v, ORD (ne));
  END Compare;

BEGIN
  FOR i := FIRST (E) TO LAST (E) DO
    IF i MOD 6 = 0 THEN sixes := sixes + S {i} END;
    IF i MOD 3 = 0 THEN threes := threes + S {i} END;
    IF i MOD 5 = 0 THEN fives := fives + S {i} END;
  END;

  Members ("sixes", sixes, 6);
  Members ("threes", threes, 3);
  Members ("fives", fives, 5);
  Members ("all", all, 1);
  Members ("empty", empty, 0);

  (*                                    =      #      <      <=     >      >=  *)
  Compare ("sixes, sixes", sixes, sixes, TRUE,  FALSE, FALSE, TRUE,  FALSE, TRUE);
  Compare ("sixes, threes", sixes, threes, FALSE, TRUE,  TRUE,  TRUE,  FALSE, FALSE);
  Compare ("threes, sixes", threes, sixes, FALSE, TRUE,  FALSE, FALSE, TRUE,  TRUE);
  Compare ("sixes, fives", sixes, fives, FALSE, TRUE,  FALSE, FALSE, FALSE, FALSE);
  Compare ("empty, all", empty, all, FALSE, TRUE,  TRUE,  TRUE,  FALSE, FALSE);
  Compare ("all, all", all, all, TRUE,  FALSE, FALSE, TRUE,  FALSE, TRUE);

  IF Check.bad = 0
    THEN IO.Put ("ok\n");
    ELSE IO.Put (Fmt.Int (Check.bad) & " bad\n");
  END;
END Main.
