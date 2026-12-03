(* RETURN, EXIT and RAISE from inside LOCK, TRY FINALLY and TRY EXCEPT, in
   functions whose only way out is from inside the statement.

   With C++ exception handling (ex_stack) the C written for such a function
   had a path from the statement to the function's end, which no execution
   takes: the re-raise that ends a FINALLY clause, a LOCK, or the handlers
   of a TRY EXCEPT was not known not to return, and TRY FINALLY and LOCK
   tested for "no exception pending" even where their body cannot fall
   through.  C compilers warned of each ("control reaches end of non-void
   function").  This checks that each way out still does what it did. *)
MODULE Main;
IMPORT IO, Fmt;

EXCEPTION E;  EXCEPTION F;

VAR mu := NEW (MUTEX);  g := 0;

PROCEDURE May (x: INTEGER): INTEGER RAISES {E} =
  BEGIN
    IF x < 0 THEN RAISE E END;
    RETURN x;
  END May;

PROCEDURE Locked (x: INTEGER): INTEGER RAISES {E} =
  BEGIN
    LOCK mu DO RETURN May (x) + 1 END;
  END Locked;

PROCEDURE Raises (): INTEGER RAISES {E} =
  BEGIN
    LOCK mu DO RAISE E END;
  END Raises;

PROCEDURE Rethrow (x: INTEGER): INTEGER RAISES {F} =
  BEGIN
    TRY RETURN May (x) EXCEPT E => RAISE F END;
  END Rethrow;

PROCEDURE Both (x: INTEGER): INTEGER =
  BEGIN
    TRY RETURN May (x) EXCEPT E => RETURN -1 END;
  END Both;

PROCEDURE Fin (x: INTEGER): INTEGER RAISES {E} =
  BEGIN
    TRY RETURN May (x) FINALLY INC (g) END;
  END Fin;

(* EXIT from inside TRY FINALLY and LOCK, whose bodies can also fall through *)
PROCEDURE Loop (n: INTEGER): INTEGER =
  VAR i := 0;
  BEGIN
    LOOP
      TRY
        LOCK mu DO IF i = n THEN EXIT END END;
        INC (i);
      FINALLY
        INC (g);
      END;
    END;
    RETURN i;
  END Loop;

(* a TYPECASE or CASE with no ELSE as the last statement: no match is a
   checked runtime error, which does not return *)
PROCEDURE Tc (r: REFANY): INTEGER =
  BEGIN
    TYPECASE r OF
    | TEXT => RETURN 1
    | REFANY => RETURN 2
    END
  END Tc;

PROCEDURE Cs (n: [0 .. 2]): INTEGER =
  BEGIN
    CASE n OF
    | 0 => RETURN 10
    | 1, 2 => RETURN 11
    END
  END Cs;

PROCEDURE P (t: TEXT;  v: INTEGER) =
  BEGIN IO.Put (t & "=" & Fmt.Int (v) & " ") END P;

<*FATAL E*>
BEGIN
  P ("locked", Locked (1));
  TRY P ("locked", Locked (-1)) EXCEPT E => IO.Put ("locked: E ") END;
  P ("again", Locked (2));                 (* the lock was released *)
  TRY P ("raises", Raises ()) EXCEPT E => IO.Put ("raises: E ") END;
  P ("again", Locked (3));
  IO.Put ("\n");
  TRY P ("rethrow", Rethrow (1));  P ("rethrow", Rethrow (-1));
  EXCEPT F => IO.Put ("rethrow: F ") END;
  P ("both", Both (3));  P ("both", Both (-1));
  IO.Put ("\n");
  TRY P ("fin", Fin (2));  P ("g", g);  P ("fin", Fin (-1));
  EXCEPT E => IO.Put ("fin: E ") END;
  P ("g", g);
  P ("loop", Loop (3));  P ("g", g);  P ("again", Locked (4));
  IO.Put ("\n");
  P ("tc", Tc ("t"));  P ("tc", Tc (mu));  P ("cs", Cs (0));  P ("cs", Cs (2));
  IO.Put ("\n");
END Main.
