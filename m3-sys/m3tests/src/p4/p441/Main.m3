MODULE Main;

(* RAISE of an exception with a record argument, in several procedures of
   a module whose box type's cell is in an imported interface. *)

IMPORT X, IO, Fmt;

VAR fails := 0;

PROCEDURE Check (what: TEXT;  READONLY r: X.R;  k: INTEGER;  v: LONGREAL) =
  BEGIN
    IF r.k # k OR r.v # v THEN
      IO.Put ("FAIL " & what & ": " & Fmt.Int (r.k) & " "
              & Fmt.LongReal (r.v) & "\n");
      INC (fails);
    END;
  END Check;

BEGIN
  TRY X.A (7); IO.Put ("FAIL A: no exception\n"); INC (fails)
  EXCEPT X.E (r) => Check ("A", r, 7, 1.5D0)
  END;
  TRY X.B (2.0D0, 5); IO.Put ("FAIL B: no exception\n"); INC (fails)
  EXCEPT X.E (r) => Check ("B", r, 15, 5.0D0)
  END;
  TRY X.C (ARRAY OF INTEGER {1, 2, 3, 4}); IO.Put ("FAIL C: no exception\n"); INC (fails)
  EXCEPT X.E (r) => Check ("C", r, 10, 4.0D0)
  END;
  IF fails = 0 THEN IO.Put ("OK\n") END;
END Main.
