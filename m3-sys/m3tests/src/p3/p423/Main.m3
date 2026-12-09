(* A procedure's RAISES clause is checked at run time.  An exception it
   does not list, unless <*IMPLICIT*>, is blocked: it becomes
   RuntimeError.E (BlockedException), which a handler outside may catch.
   The same on every target, whether exceptions are frames (ex_frame) or
   C++ exceptions (ex_stack, #1628).

   A procedure gets the check only if its body may raise something the
   clause does not list; the <*FATAL*> pragmas say so without a warning. *)
MODULE Main;
IMPORT IO, Fmt, RuntimeError;

EXCEPTION E;  F;
<*IMPLICIT*> EXCEPTION Imp;

VAR
  n  := 3;
  a  := ARRAY [0..2] OF INTEGER {1, 2, 3};
  mu := NEW (MUTEX);

PROCEDURE RaiseE () RAISES {E} =
  BEGIN
    RAISE E;
  END RaiseE;

PROCEDURE RaiseEorF () RAISES {E, F} =
  BEGIN
    IF n < 0 THEN RAISE F END;
    RAISE E;
  END RaiseEorF;

PROCEDURE Listed () RAISES {E} =
  <*FATAL F*>
  BEGIN
    IF n < 0 THEN RAISE F END;
    RaiseE ();
  END Listed;

PROCEDURE BlockNone () RAISES {} =
  <*FATAL E*>
  BEGIN
    RAISE E;
  END BlockNone;

PROCEDURE BlockList () RAISES {F} =
  <*FATAL E*>
  BEGIN
    IF n < 0 THEN RAISE F END;
    RaiseE ();
  END BlockList;

PROCEDURE BlockThroughTry () RAISES {} =
  <*FATAL E*>
  BEGIN
    TRY RaiseEorF () EXCEPT F => IO.Put ("F: wrong\n") END;
  END BlockThroughTry;

PROCEDURE BlockThroughFinally () RAISES {} =
  <*FATAL E*>
  BEGIN
    TRY RaiseE () FINALLY IO.Put ("  finally\n") END;
  END BlockThroughFinally;

PROCEDURE BlockThroughLock () RAISES {} =
  <*FATAL E*>
  BEGIN
    LOCK mu DO RaiseE () END;
  END BlockThroughLock;

PROCEDURE BlockInNested () RAISES {} =
  <*FATAL E*>
  BEGIN
    VAR k := n;
    PROCEDURE Inner (): INTEGER RAISES {E} =
      BEGIN
        IF k > 0 THEN RAISE E END;
        RETURN k;
      END Inner;
    BEGIN
      EVAL Inner ();
    END;
  END BlockInNested;

PROCEDURE PassImplicit () RAISES {} =
  <*FATAL E*>
  BEGIN
    IF n < 0 THEN RAISE E END;
    RAISE Imp;
  END PassImplicit;

PROCEDURE PassFault (i: INTEGER): INTEGER RAISES {F} =
  <*FATAL E*>
  BEGIN
    IF n < 0 THEN RAISE E END;
    IF n < -1 THEN RAISE F END;
    RETURN a[i];
  END PassFault;

PROCEDURE Double (i: INTEGER): INTEGER RAISES {} =
  <*FATAL E*>
  BEGIN
    IF i < 0 THEN RAISE E END;
    RETURN 2 * i;
  END Double;

TYPE Blocker = PROCEDURE () RAISES ANY;

PROCEDURE Blocked (name: TEXT;  p: Blocker) =
  <*FATAL ANY*>
  BEGIN
    TRY
      p ();
      IO.Put (name & ": not blocked: wrong\n");
    EXCEPT
    | RuntimeError.E (e) => IO.Put (name & ": " & RuntimeError.Tag (e) & "\n");
    | E => IO.Put (name & ": E got through: wrong\n");
    END;
  END Blocked;

BEGIN
  TRY Listed () EXCEPT E => IO.Put ("listed: E caught\n") END;
  Blocked ("RAISES {}", BlockNone);
  Blocked ("RAISES {F}", BlockList);
  Blocked ("through an inner TRY-EXCEPT", BlockThroughTry);
  Blocked ("through TRY-FINALLY", BlockThroughFinally);
  Blocked ("through LOCK", BlockThroughLock);
  LOCK mu DO IO.Put ("the LOCK was released\n") END;
  Blocked ("from a nested procedure", BlockInNested);
  TRY PassImplicit () EXCEPT Imp => IO.Put ("implicit: caught\n") END;
  TRY EVAL PassFault (n);
  EXCEPT
  | RuntimeError.E (e) => IO.Put ("subscript fault: " & RuntimeError.Tag (e) & "\n");
  | F => IO.Put ("F: wrong\n");
  END;
  IO.Put ("no exception: " & Fmt.Int (Double (n)) & "\n");
  IO.Put ("done\n");
END Main.
