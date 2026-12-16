(* Compiler.ThisException in the ELSE clause of a TRY-EXCEPT: the
   activation of the exception that entered it, or NIL if an EXIT or
   RETURN from the body did (the ELSE clause catches those too).  With
   and without named handlers.  The nearest enclosing handler decides,
   as for a handler nested in the ELSE clause, and the ELSE clause's
   activation stays the right one across an exception raised and
   handled inside it. *)

UNSAFE MODULE Main;
IMPORT IO, Fmt, Compiler, RT0;

EXCEPTION E(INTEGER);  F(INTEGER);

PROCEDURE Show (tag: TEXT;  a: ADDRESS) =
  VAR s: TEXT;
  BEGIN
    IF a = NIL THEN
      s := "NIL";
    ELSE
      WITH p = LOOPHOLE (a, RT0.ActivationPtr) DO
        IF p.exception = NIL THEN
          s := "activation with no exception";
        ELSE
          s := "exception " & Fmt.Int (LOOPHOLE (p.arg, INTEGER));
        END;
      END;
    END;
    IO.Put (tag & ": " & s & "\n");
  END Show;

PROCEDURE Raise (k: INTEGER) RAISES {E} =
  BEGIN
    RAISE E (k);
  END Raise;

PROCEDURE Returns () =
  BEGIN
    TRY
      RETURN;
    EXCEPT ELSE
      Show ("ELSE after RETURN", Compiler.ThisException ());
    END;
  END Returns;

PROCEDURE ReturnsValue (): INTEGER =
  BEGIN
    TRY
      RETURN 1;
    EXCEPT
    | F (j) => EVAL j;
    ELSE
      Show ("ELSE after RETURN, with handlers", Compiler.ThisException ());
    END;
    RETURN 2;
  END ReturnsValue;

PROCEDURE Either (raise: BOOLEAN) =
  (* the same ELSE clause, entered by an exception or by RETURN *)
  BEGIN
    TRY
      IF raise THEN Raise (5) END;
      RETURN;
    EXCEPT ELSE
      Show ("ELSE after RAISE or RETURN", Compiler.ThisException ());
    END;
  END Either;

BEGIN
  TRY
    Raise (1);
  EXCEPT ELSE
    Show ("ELSE after RAISE", Compiler.ThisException ());
    TRY RAISE F (6) EXCEPT F (j) => Show ("handler in ELSE", Compiler.ThisException ()); EVAL j END;
    Show ("ELSE after RAISE, again", Compiler.ThisException ());
  END;
  TRY
    Raise (2);
  EXCEPT
  | F (j) => EVAL j;
  ELSE
    Show ("ELSE after RAISE, with handlers", Compiler.ThisException ());
  END;
  LOOP
    TRY
      EXIT;
    EXCEPT ELSE
      Show ("ELSE after EXIT", Compiler.ThisException ());
      TRY RAISE F (3) EXCEPT F (j) => Show ("handler in ELSE", Compiler.ThisException ()); EVAL j END;
      Show ("ELSE after EXIT, again", Compiler.ThisException ());
      EXIT;
    END;
  END;
  LOOP
    TRY
      EXIT;
    EXCEPT
    | F (j) => EVAL j;
    ELSE
      Show ("ELSE after EXIT, with handlers", Compiler.ThisException ());
      EXIT;
    END;
  END;
  Returns ();
  IO.Put ("ReturnsValue: " & Fmt.Int (ReturnsValue ()) & "\n");
  Either (TRUE);
  Either (FALSE);
  TRY Raise (4) EXCEPT E (n) => Show ("handler", Compiler.ThisException ()); EVAL n END;
END Main.
