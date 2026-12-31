(* Compiler.ThisException in FINALLY code: the activation of the exception
   that entered the FINALLY, or NIL if it was entered otherwise (normal
   completion, EXIT, RETURN); in handler code, the handled exception's.
   The nearest enclosing handler or FINALLY code decides.  The activation
   stays the right one across a collection and across an exception raised
   and handled inside the FINALLY code. *)

UNSAFE MODULE Main;
IMPORT IO, Fmt, Compiler, RT0, RTCollector;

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

PROCEDURE Ret (): INTEGER =
  BEGIN
    TRY RETURN 1 FINALLY Show ("FINALLY after RETURN", Compiler.ThisException ()) END;
  END Ret;

PROCEDURE Raises (k: INTEGER) RAISES {E} =
  BEGIN
    TRY
      RAISE E (k);
    FINALLY
      Show ("FINALLY after RAISE", Compiler.ThisException ());
      TRY RAISE F (-k) EXCEPT F (j) => Show ("handler in FINALLY", Compiler.ThisException ()); EVAL j END;
      TRY Show ("TRY in FINALLY", NIL) FINALLY Show ("FINALLY in FINALLY", Compiler.ThisException ()) END;
      RTCollector.Collect ();
      Show ("FINALLY after RAISE, again", Compiler.ThisException ());
    END;
  END Raises;

BEGIN
  TRY Show ("TRY", NIL) FINALLY Show ("FINALLY after completion", Compiler.ThisException ()) END;
  LOOP TRY EXIT FINALLY Show ("FINALLY after EXIT", Compiler.ThisException ()) END END;
  EVAL Ret ();
  TRY Raises (7) EXCEPT E (n) => Show ("handler", Compiler.ThisException ()); EVAL n END;
  TRY
    RAISE E (8);
  EXCEPT
  | E =>
      TRY
        Show ("TRY-FINALLY body in handler", Compiler.ThisException ());
      FINALLY
        Show ("FINALLY in handler", Compiler.ThisException ());
      END;
      Show ("handler, after", Compiler.ThisException ());
  END;
END Main.
