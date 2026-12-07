(* Block-local variables with initializers: one in a nested procedure, and
   one in a loop body, re-initialized on every iteration.  The nested one
   is initialized in the nested procedure, not in the one it is nested in,
   and the loop's on every iteration, not once at procedure entry. *)

MODULE Main;
IMPORT IO, Fmt;

PROCEDURE Outer (n: INTEGER): INTEGER =
  VAR sum := 0;
  PROCEDURE Inner (k: INTEGER) =
    BEGIN
      VAR z: INTEGER := k * 10; BEGIN
        INC (sum, z);
      END;
    END Inner;
  BEGIN
    FOR i := 1 TO n DO Inner (i) END;
    RETURN sum;
  END Outer;

BEGIN
  FOR i := 1 TO 3 DO
    VAR x := i - i; BEGIN
      INC (x);
      IO.Put (Fmt.Int (x) & " ");
    END;
  END;
  IO.Put ("| " & Fmt.Int (Outer (3)) & "\n");
END Main.
