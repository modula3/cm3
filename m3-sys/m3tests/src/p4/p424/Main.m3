(* A procedure's RAISES clause is checked where an exception would leave
   the procedure, not where it is raised.  A FINALLY clause inside the
   procedure that returns, exits, or raises an exception the clause
   lists replaces the exception, so the procedure never raises it and
   there is no error.  A handler for RuntimeError.E inside the
   procedure doesn't see the error either: it arises at the procedure's
   boundary.  The same on every target, whether exceptions are frames
   (ex_frame) or C++ exceptions (ex_stack). *)
MODULE Main;
IMPORT IO, Fmt, RuntimeError;

EXCEPTION E;  F;  G;

VAR
  n  := 3;
  mu := NEW (MUTEX);

PROCEDURE FinallyReturns () RAISES {} =
  <*FATAL E*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("  finally\n");
      RETURN;
    END;
  END FinallyReturns;

PROCEDURE FinallyReturnsValue (): INTEGER RAISES {} =
  <*FATAL E*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("  finally\n");
      RETURN 42;
    END;
  END FinallyReturnsValue;

PROCEDURE FinallyReturnsInLock () RAISES {} =
  <*FATAL E*>
  BEGIN
    LOCK mu DO
      TRY
        RAISE E;
      FINALLY
        IO.Put ("  finally\n");
        RETURN;
      END;
    END;
  END FinallyReturnsInLock;

PROCEDURE FinallyExits () RAISES {} =
  <*FATAL E*>
  BEGIN
    LOOP
      TRY
        RAISE E;
      FINALLY
        IO.Put ("  finally\n");
        EXIT;
      END;
    END;
    IO.Put ("  after the LOOP\n");
  END FinallyExits;

PROCEDURE FinallyRaisesListed () RAISES {F} =
  (* The FINALLY clause has no RETURN or EXIT: on ex_frame it is a
     FinallyProc frame. *)
  <*FATAL E*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("  finally\n");
      RAISE F;
    END;
  END FinallyRaisesListed;

PROCEDURE FinallyRaisesListedOrReturns () RAISES {F} =
  (* The FINALLY clause may RETURN: on ex_frame it is a Finally frame. *)
  <*FATAL E*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("  finally\n");
      IF n > 0 THEN RAISE F END;
      RETURN;
    END;
  END FinallyRaisesListedOrReturns;

PROCEDURE FinallyRaisesUnlisted () RAISES {F} =
  <*FATAL E, G*>
  BEGIN
    TRY
      RAISE E;
    FINALLY
      IO.Put ("  finally\n");
      IF n > 0 THEN RAISE G END;
      IF n < 0 THEN RAISE F END;
    END;
  END FinallyRaisesUnlisted;

PROCEDURE InnerHandler () RAISES {} =
  <*FATAL E*>
  BEGIN
    TRY
      RAISE E;
    EXCEPT
    | RuntimeError.E (e) =>
        IO.Put ("  inner handler: " & RuntimeError.Tag (e) & ": wrong\n");
    END;
  END InnerHandler;

PROCEDURE InnerHandlerNested () RAISES {} =
  <*FATAL E*>
  PROCEDURE Inner () RAISES {E} =
    BEGIN
      IF n > 0 THEN RAISE E END;
    END Inner;
  BEGIN
    TRY
      TRY
        Inner ();
      FINALLY
        IO.Put ("  finally\n");
      END;
    EXCEPT
    | RuntimeError.E (e) =>
        IO.Put ("  inner handler: " & RuntimeError.Tag (e) & ": wrong\n");
    END;
  END InnerHandlerNested;

TYPE Proc = PROCEDURE () RAISES ANY;

PROCEDURE Blocked (name: TEXT;  p: Proc) =
  <*FATAL ANY*>
  BEGIN
    IO.Put (name & ":\n");
    TRY
      p ();
      IO.Put ("  not blocked: wrong\n");
    EXCEPT
    | RuntimeError.E (e) => IO.Put ("  " & RuntimeError.Tag (e) & "\n");
    | E => IO.Put ("  E got through: wrong\n");
    | G => IO.Put ("  G got through: wrong\n");
    END;
  END Blocked;

(* The callers of the procedures that don't raise E handle only what the
   procedures' RAISES clauses list. *)
BEGIN
  IO.Put ("FINALLY RETURN:\n");
  FinallyReturns ();
  IO.Put ("  returned\n");
  IO.Put ("FINALLY RETURN 42:\n");
  IO.Put ("  returned " & Fmt.Int (FinallyReturnsValue ()) & "\n");
  IO.Put ("FINALLY RETURN inside LOCK:\n");
  FinallyReturnsInLock ();
  IO.Put ("  returned\n");
  LOCK mu DO IO.Put ("the LOCK was released\n") END;
  IO.Put ("FINALLY EXIT:\n");
  FinallyExits ();
  IO.Put ("  returned\n");
  IO.Put ("FINALLY RAISE F, listed:\n");
  TRY FinallyRaisesListed () EXCEPT F => IO.Put ("  F caught\n") END;
  IO.Put ("FINALLY RAISE F, listed, or RETURN:\n");
  TRY FinallyRaisesListedOrReturns () EXCEPT F => IO.Put ("  F caught\n") END;
  Blocked ("FINALLY RAISE G, not listed", FinallyRaisesUnlisted);
  Blocked ("RuntimeError.E handler inside", InnerHandler);
  Blocked ("RuntimeError.E handler inside, nested", InnerHandlerNested);
  TRY RAISE E EXCEPT E => IO.Put ("E caught\n") END;
  IO.Put ("done\n");
END Main.
