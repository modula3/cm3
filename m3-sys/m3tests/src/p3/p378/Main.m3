(* An exception passes through procedures whose TRY EXCEPT handles other
   exceptions, and through TRY FINALLY, to a handler further out.  Lowered
   to LLVM, a landing pad that found no handler resumed, which from the
   frame the unwinder chose for the handler lands in the same pad for
   ever. *)
MODULE Main;
IMPORT IO, Fmt, RuntimeError;

EXCEPTION A;  B (INTEGER);  C (TEXT);  D;

VAR three := 3;  arr: ARRAY [0..2] OF INTEGER;

PROCEDURE Raise (k: INTEGER) RAISES {A, B, C, D} =
  BEGIN
    CASE k OF
    | 0 => RAISE A;
    | 1 => RAISE B (41);
    | 2 => RAISE C ("see");
    | 3 => RAISE D;
    | 4 => arr[three + k - 4] := 1;      (* a checked runtime error *)
    ELSE
    END;
  END Raise;

PROCEDURE Inner (k: INTEGER) RAISES ANY =
  BEGIN
    TRY Raise (k) EXCEPT A => IO.Put (" A.Inner") END;
  END Inner;

PROCEDURE Mid (k: INTEGER) RAISES ANY =
  BEGIN
    TRY
      TRY Inner (k) FINALLY IO.Put (" fin") END;
    EXCEPT B (n) => IO.Put (" B.Mid " & Fmt.Int (n));
    END;
  END Mid;

(* two TRYs in one frame, neither with the handler *)
PROCEDURE Two (k: INTEGER) RAISES ANY =
  BEGIN
    TRY
      TRY Mid (k) EXCEPT A => IO.Put (" A.Two") END;
    EXCEPT B => IO.Put (" B.Two");
    END;
  END Two;

(* a handler that raises another exception past its own TRY *)
PROCEDURE Again (k: INTEGER) RAISES ANY =
  BEGIN
    TRY Two (k) EXCEPT C (t) => IO.Put (" C.Again " & t);  RAISE D END;
  END Again;

(* as Two, with nothing printed on the way *)
PROCEDURE Quiet (k: INTEGER) RAISES ANY =
  BEGIN
    TRY
      TRY Raise (k) EXCEPT A => IO.Put (" A.Quiet") END;
    EXCEPT B => IO.Put (" B.Quiet");
    END;
  END Quiet;

PROCEDURE Run (k: INTEGER) =
  BEGIN
    IO.Put (Fmt.Int (k) & ":");
    TRY
      TRY
        TRY Again (k) EXCEPT A => IO.Put (" A.Run") END;
        IO.Put (" none");
      EXCEPT
      | D => IO.Put (" D.Run");
      END;
    EXCEPT
    | RuntimeError.E => IO.Put (" fault.Run");
    ELSE IO.Put (" else.Run");
    END;
    IO.Put ("\n");
  END Run;

BEGIN
  FOR k := 0 TO 5 DO Run (k) END;
  FOR i := 1 TO 2000 DO
    TRY Quiet (2) EXCEPT C => INC (three) ELSE END;
  END;
  IO.Put (Fmt.Int (three) & "\n");
END Main.
