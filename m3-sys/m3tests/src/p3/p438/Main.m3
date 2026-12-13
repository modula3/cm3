(* Calls through procedure values, to nested and to top-level procedures.
   M3C passes a static link on such a call, NIL for a top-level
   procedure.  It now calls a top-level one through a type without the
   link, and a nested one through a type with it, since calling a
   function with an extra argument is undefined in C and traps where
   indirect calls are type-checked (WebAssembly; Klaus Preschern, #1513).
   Each argument must still be evaluated once. *)

MODULE Main;
IMPORT IO, Fmt;
TYPE F = PROCEDURE (a: INTEGER; b: LONGREAL): INTEGER;
     G = PROCEDURE (x: INTEGER);
VAR evals := 0;  total := 0;

PROCEDURE Count (x: INTEGER): INTEGER = BEGIN INC (evals); RETURN x END Count;

PROCEDURE Top (a: INTEGER; b: LONGREAL): INTEGER =
  BEGIN RETURN a + ROUND (b) END Top;
PROCEDURE TopG (x: INTEGER) = BEGIN INC (total, x) END TopG;
PROCEDURE TopNone () : INTEGER = BEGIN RETURN 7 END TopNone;

PROCEDURE Call (f: F; a: INTEGER): INTEGER =
  BEGIN RETURN f (Count (a), 0.5D0 + FLOAT (Count (1), LONGREAL)) END Call;
PROCEDURE CallG (g: G; x: INTEGER) = BEGIN g (Count (x)) END CallG;
PROCEDURE CallN (h: PROCEDURE (): INTEGER): INTEGER = BEGIN RETURN h () END CallN;

PROCEDURE Outer (k: INTEGER): INTEGER =
  VAR r := 0;
  PROCEDURE Nested (a: INTEGER; b: LONGREAL): INTEGER =
    BEGIN RETURN a * k + ROUND (b) END Nested;
  PROCEDURE NestedG (x: INTEGER) = BEGIN INC (r, x * k) END NestedG;
  PROCEDURE NestedN (): INTEGER = BEGIN RETURN k END NestedN;
  BEGIN
    r := Call (Nested, 3);        (* 3*k + 2 *)
    CallG (NestedG, 5);           (* r += 5*k *)
    INC (r, CallN (NestedN));     (* r += k *)
    RETURN r
  END Outer;

PROCEDURE Check (name: TEXT; got, want: INTEGER) =
  BEGIN
    IF got = want THEN IO.Put ("ok   ") ELSE IO.Put ("FAIL ") END;
    IO.Put (name & " = " & Fmt.Int (got) & " (want " & Fmt.Int (want) & ")\n");
  END Check;

BEGIN
  Check ("top", Call (Top, 4), 6);
  CallG (TopG, 9);  Check ("topG", total, 9);
  Check ("topN", CallN (TopNone), 7);
  Check ("nested", Outer (10), 32 + 50 + 10);
  Check ("evals", evals, 6);
END Main.
