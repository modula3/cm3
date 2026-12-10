(* Under ex_frame, a variable changed inside a TRY and read in its handler
   keeps its new value in code the C compiler optimizes (#1638).

   With setjmp exception handling (ex_frame), each TRY calls setjmp, and a
   RAISE that reaches the handler is a longjmp back to it.  C11 7.13.2.1:
   after the longjmp, an automatic object of the function that called setjmp
   is indeterminate if it is not volatile and was changed after the setjmp.
   M3C declared none volatile, so at -O2 the handler could read the value
   the variable had at the setjmp: g++ deletes the store in the TRY as dead
   and reloads what it spilled before the setjmp.  M3C now declares the
   automatics of a procedure that calls setjmp volatile, and accesses them
   as volatile.

   The m3makefile asks for optimized code (m3_optimize), so that the C
   compiler does what it did; n comes from the command line so that it
   cannot fold the values.  A local, a record field (stored at an offset), a
   VALUE parameter, and a local of an enclosing procedure (in its frame). *)

MODULE Main;
IMPORT IO, Fmt, Params;

EXCEPTION E;

VAR sink := 0;

PROCEDURE Raise (n: INTEGER) RAISES {E} =
  BEGIN
    INC (sink);
    IF n > 0 THEN RAISE E END;
  END Raise;

PROCEDURE Local (n: INTEGER): INTEGER =
  VAR x := n + 1;
  BEGIN
    TRY
      x := x * 7 + n;
      Raise (n);
      x := 0;
    EXCEPT E =>
      RETURN x;
    END;
    RETURN x;
  END Local;

TYPE R = RECORD a, b: INTEGER END;

PROCEDURE Field (n: INTEGER): INTEGER =
  VAR r := R {n, n + 1};
  BEGIN
    TRY
      r.b := r.b * 7 + n;
      Raise (n);
      r.b := 0;
    EXCEPT E =>
      RETURN r.b;
    END;
    RETURN r.b;
  END Field;

PROCEDURE Param (n: INTEGER): INTEGER =
  BEGIN
    TRY
      n := n * 7 + 1;
      Raise (n);
      n := 0;
    EXCEPT E =>
      RETURN n;
    END;
    RETURN n;
  END Param;

PROCEDURE Uplevel (n: INTEGER): INTEGER =
  VAR x := n + 1;
  PROCEDURE Bump () RAISES {E} =
    BEGIN
      x := x * 7 + n;
      Raise (n);
    END Bump;
  BEGIN
    TRY
      Bump ();
      x := 0;
    EXCEPT E =>
      RETURN x;
    END;
    RETURN x;
  END Uplevel;

VAR n := Params.Count;  (* 1: the test runs with no arguments *)
BEGIN
  IO.Put ("Local=" & Fmt.Int (Local (n)) & " Field=" & Fmt.Int (Field (n))
          & " Param=" & Fmt.Int (Param (n)) & " Uplevel=" & Fmt.Int (Uplevel (n))
          & "\n");
END Main.
