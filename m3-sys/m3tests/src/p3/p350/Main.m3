(* Diagnostics and run-time errors the CG walk made at code generation, and
   the MSIR walk must make too (D25 step 6b, B74): a function that may not
   return a value, a NUMBER too large, SUBARRAY bounds known to be out of
   range, and a nested procedure passed to an external procedure. *)

MODULE Main;
IMPORT Fmt, IO, RuntimeError, X;

TYPE Big = [FIRST (INTEGER) .. LAST (INTEGER)];

VAR a: ARRAY [0..9] OF INTEGER;  i := 2;  n := 3;

PROCEDURE F (x: INTEGER): INTEGER =
  BEGIN
    IF x > 0 THEN RETURN 1 END;
  END F;

PROCEDURE Outer (y: INTEGER): INTEGER =
  PROCEDURE G (x: INTEGER): INTEGER =
    BEGIN
      IF x > y THEN RETURN 1 END;
    END G;
  BEGIN
    RETURN G (0);
  END Outer;

(* <*ASSERT FALSE*> does not fall through: no warning that H may not return
   a value, and one that the statement after the assertion is unreachable. *)
PROCEDURE H (x: INTEGER): INTEGER =
  BEGIN
    IF x > 0 THEN RETURN 1 END;
    <*ASSERT FALSE*>
  END H;

PROCEDURE Dead (x: INTEGER): INTEGER =
  BEGIN
    <*ASSERT x > 0*>
    <*ASSERT FALSE*>
    RETURN x;
  END Dead;

PROCEDURE Num (): INTEGER =
  BEGIN
    RETURN NUMBER (Big);
  END Num;

PROCEDURE Use (READONLY x: ARRAY OF INTEGER) =
  BEGIN
    EVAL x;
  END Use;

PROCEDURE SubBoth () =
  BEGIN
    Use (SUBARRAY (a, 5, 6));
  END SubBoth;

PROCEDURE SubLen () =
  BEGIN
    Use (SUBARRAY (a, i, 20));
  END SubLen;

PROCEDURE SubStart () =
  BEGIN
    Use (SUBARRAY (a, 20, n));
  END SubStart;

PROCEDURE Ext () =
  VAR k := 0;
  PROCEDURE Cmp (<*UNUSED*> p, q: ADDRESS): INTEGER =
    BEGIN
      INC (k);
      RETURN 0;
    END Cmp;
  BEGIN
    X.Sort (NIL, 0, 0, Cmp);
  END Ext;

PROCEDURE Try (name: TEXT;  p: PROCEDURE ()) =
  BEGIN
    TRY
      p ();
      IO.Put (name & ": no error\n");
    EXCEPT RuntimeError.E (e) =>
      IO.Put (name & ": " & RuntimeError.Tag (e) & "\n");
    END;
  END Try;

PROCEDURE CallF ()     = BEGIN EVAL F (0) END CallF;
PROCEDURE CallOuter () = BEGIN EVAL Outer (5) END CallOuter;
PROCEDURE CallNum ()   = BEGIN EVAL Num () END CallNum;
PROCEDURE CallH ()     = BEGIN EVAL H (0) END CallH;
PROCEDURE CallDead ()  = BEGIN EVAL Dead (1) END CallDead;

BEGIN
  IO.Put ("F (1) = " & Fmt.Int (F (1)) & "\n");
  Try ("F (0)", CallF);
  Try ("Outer (5)", CallOuter);
  Try ("NUMBER", CallNum);
  Try ("H (0)", CallH);
  Try ("Dead (1)", CallDead);
  Try ("SUBARRAY (a, 5, 6)", SubBoth);
  Try ("SUBARRAY (a, i, 20)", SubLen);
  Try ("SUBARRAY (a, 20, n)", SubStart);
  IF i = 0 THEN Ext () END;
END Main.
