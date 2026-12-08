(* An exception declared <*IMPLICIT*>, as RuntimeError.E is, may pass
   through a procedure whose RAISES clause does not list it.  On a target
   that checks RAISES clauses at run time (ex_frame), its descriptor's
   implicit flag is what lets it through.

   A procedure gets a run-time RAISES check only if its body may raise an
   exception its clause does not list; the RAISE Imp that never runs (n
   is never negative) is what gives Fault and FaultThroughList theirs. *)
MODULE Main;
IMPORT IO, RuntimeError;

<*IMPLICIT*> EXCEPTION Imp;
EXCEPTION Plain;

VAR a := ARRAY [0..2] OF INTEGER {1, 2, 3};  n := 3;

PROCEDURE RaiseImp () RAISES {} =
  BEGIN
    RAISE Imp;
  END RaiseImp;

PROCEDURE ThroughNone () RAISES {} =
  BEGIN
    IF n < 0 THEN RAISE Imp END;
    RaiseImp ();
  END ThroughNone;

PROCEDURE ThroughList () RAISES {Plain} =
  BEGIN
    IF n < 0 THEN RAISE Plain END;
    RaiseImp ();
  END ThroughList;

PROCEDURE Fault (READONLY a: ARRAY OF INTEGER;  i: INTEGER): INTEGER
  RAISES {} =
  BEGIN
    IF n < 0 THEN RAISE Imp END;
    RETURN a[i];
  END Fault;

PROCEDURE FaultThroughList (READONLY a: ARRAY OF INTEGER;  i: INTEGER): INTEGER
  RAISES {Plain} =
  BEGIN
    IF n < 0 THEN RAISE Imp END;
    IF n < -1 THEN RAISE Plain END;
    RETURN Fault (a, i);
  END FaultThroughList;

BEGIN
  TRY RaiseImp ();     EXCEPT Imp => IO.Put ("RAISES {}: caught\n") END;
  TRY ThroughNone ();  EXCEPT Imp => IO.Put ("through RAISES {}: caught\n") END;
  TRY ThroughList ();
  EXCEPT Imp => IO.Put ("through RAISES {Plain}: caught\n")
  | Plain => IO.Put ("Plain: wrong\n")
  END;
  TRY EVAL Fault (a, n);
  EXCEPT RuntimeError.E (e) =>
    IO.Put ("subscript fault in RAISES {}: caught, ");
    IO.Put (RuntimeError.Tag (e));  IO.Put ("\n");
  END;
  TRY EVAL FaultThroughList (a, n);
  EXCEPT RuntimeError.E (e) =>
    IO.Put ("subscript fault through RAISES {Plain}: caught, ");
    IO.Put (RuntimeError.Tag (e));  IO.Put ("\n");
  | Plain => IO.Put ("Plain: wrong\n")
  END;
  IO.Put ("done\n");
END Main.
