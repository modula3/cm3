(* Compiler.ThisException in FINALLY code that can itself EXIT or RETURN,
   which the front end compiles in line rather than as a procedure under
   ex_frame: the activation of the exception that entered the FINALLY,
   or NIL if it was entered otherwise (normal completion, EXIT, RETURN).
   p448 has the same cases for FINALLY code that cannot leave. *)

UNSAFE MODULE Main;
IMPORT IO, Fmt, Compiler, RT0;

EXCEPTION E(INTEGER);

VAR leave := FALSE;  (* never set: the FINALLY code can leave, but doesn't *)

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

PROCEDURE Completes () =
  BEGIN
    TRY
      IO.Put ("TRY\n");
    FINALLY
      Show ("FINALLY after completion", Compiler.ThisException ());
      IF leave THEN RETURN END;
    END;
  END Completes;

PROCEDURE Exits () =
  BEGIN
    LOOP
      TRY
        EXIT;
      FINALLY
        Show ("FINALLY after EXIT", Compiler.ThisException ());
        IF leave THEN EXIT END;
      END;
    END;
  END Exits;

PROCEDURE Returns () =
  (* A proper procedure: in a function, C compilers can't see that the
     inline FINALLY code always ends in a RETURN, and warn. *)
  BEGIN
    TRY
      RETURN;
    FINALLY
      Show ("FINALLY after RETURN", Compiler.ThisException ());
      IF leave THEN RETURN END;
    END;
  END Returns;

PROCEDURE Raises (k: INTEGER) RAISES {E} =
  BEGIN
    TRY
      RAISE E (k);
    FINALLY
      Show ("FINALLY after RAISE", Compiler.ThisException ());
      IF leave THEN RETURN END;
    END;
  END Raises;

PROCEDURE RaisesThenExits (k: INTEGER) RAISES {E} =
  BEGIN
    LOOP
      TRY
        RAISE E (k);
      FINALLY
        Show ("FINALLY after RAISE, leaving by EXIT", Compiler.ThisException ());
        EXIT;
      END;
    END;
    IO.Put ("after the loop: the exception is gone\n");
  END RaisesThenExits;

BEGIN
  Completes ();
  Exits ();
  Returns ();
  TRY Raises (7) EXCEPT E (n) => Show ("handler", Compiler.ThisException ()); EVAL n END;
  TRY RaisesThenExits (9) EXCEPT E => IO.Put ("not reached\n") END;
END Main.
