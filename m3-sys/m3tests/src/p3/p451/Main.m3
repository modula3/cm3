(* FINALLY and LOCK clauses on the way to a handler run, innermost first
   (2.3.8, 2.3.19), however they are compiled (cleanups or catches): nested,
   in several procedures, and FINALLY code that RETURNs, EXITs, or raises an
   exception of its own, handled there or not (#1637). *)
UNSAFE MODULE Main;
IMPORT IO, MutexRep;
EXCEPTION E; F;

TYPE M = MUTEX OBJECT OVERRIDES release := Release END;

PROCEDURE Release (m: M) =
  BEGIN
    IO.Put ("  LOCK released\n");
    MUTEX.release (m);
  END Release;

VAR mu := NEW (M);

PROCEDURE Raise () RAISES {E} = BEGIN RAISE E END Raise;

(* a FINALLY inside a TRY that handles the exception *)
PROCEDURE A () =
  BEGIN
    IO.Put ("A\n");
    TRY
      TRY Raise () FINALLY IO.Put ("  finally\n") END
    EXCEPT E => IO.Put ("  handled E\n")
    END
  END A;

(* a FINALLY that RETURNs replaces a handled exception *)
PROCEDURE B0 () RAISES {E} =
  BEGIN
    TRY Raise () FINALLY IO.Put ("  finally, RETURN\n"); RETURN END
  END B0;
PROCEDURE B () =
  BEGIN
    IO.Put ("B\n");
    TRY B0 (); IO.Put ("  returned normally\n")
    EXCEPT E => IO.Put ("  handled E (wrong)\n")
    END
  END B;

(* nested FINALLYs and a LOCK between the RAISE and the handler, in two
   procedures *)
PROCEDURE C0 () RAISES {E} =
  BEGIN
    LOCK mu DO
      TRY
        TRY Raise () FINALLY IO.Put ("  inner finally\n") END
      FINALLY
        IO.Put ("  outer finally\n")
      END
    END
  END C0;
PROCEDURE C () =
  BEGIN
    IO.Put ("C\n");
    TRY
      TRY C0 () FINALLY IO.Put ("  caller's finally\n") END
    EXCEPT E => IO.Put ("  handled E\n")
    END
  END C;

(* FINALLY code that raises and handles an exception of its own while E
   passes through *)
PROCEDURE D () =
  BEGIN
    IO.Put ("D\n");
    TRY
      TRY Raise ()
      FINALLY
        TRY RAISE F EXCEPT F => IO.Put ("  finally handled F\n") END
      END
    EXCEPT
    | E => IO.Put ("  handled E\n")
    END
  END D;

(* FINALLY code that raises F, which replaces E *)
PROCEDURE G0 () RAISES {E, F} =
  BEGIN
    TRY Raise () FINALLY IO.Put ("  finally raises F\n"); RAISE F END
  END G0;
PROCEDURE G () =
  BEGIN
    IO.Put ("G\n");
    TRY G0 ()
    EXCEPT
    | E => IO.Put ("  handled E (wrong)\n")
    | F => IO.Put ("  handled F\n")
    END
  END G;

(* EXIT through FINALLY and LOCK, after a handled exception *)
PROCEDURE H () =
  BEGIN
    IO.Put ("H\n");
    LOOP
      LOCK mu DO
        TRY
          TRY Raise () EXCEPT E => IO.Put ("  handled E\n") END;
          EXIT
        FINALLY
          IO.Put ("  finally on EXIT\n")
        END
      END
    END;
    IO.Put ("  after the loop\n")
  END H;

(* an ELSE handler two procedures up *)
PROCEDURE I () =
  BEGIN
    IO.Put ("I\n");
    TRY
      TRY C0 () FINALLY IO.Put ("  caller's finally\n") END
    EXCEPT ELSE IO.Put ("  ELSE handled it\n")
    END
  END I;

BEGIN
  A (); B (); C (); D (); G (); H (); I ();
  IO.Put ("done\n")
END Main.
