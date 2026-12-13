(* LOOPHOLE of a LONGINT constant to LONGREAL, which the front end leaves
   to the back end.  On 32-bit x86 the integrated back end put the constant
   in a temporary with one MOV of an 8-byte immediate, an instruction x86
   does not have: only the low half was stored, the four bytes after the
   4-byte immediate were decoded as the next instruction, and with -verbose
   the compiler failed listing it (#1716, #1709).  m3core's IEEE.Infinity_D
   and NaN_D are such LOOPHOLEs. *)

UNSAFE MODULE Main;
IMPORT IO, Fmt;

CONST
  Two      = 16_4000000000000000L;   (* 2.0: low half zero *)
  MinusOne = 16_BFF0000000000000L;   (* -1.0: sign bit in the high half *)
  Inf      = 16_7FF0000000000000L;   (* +infinity *)
  NaN      = 16_7FF8000000000000L;   (* a quiet NaN *)
  Next1    = 16_3FF0000000000001L;   (* 1 + 2^-52: both halves nonzero *)
  Pi       = 16_400921FB54442D18L;

VAR failures := 0;

PROCEDURE Check (name: TEXT;  x: LONGREAL;  bits: LONGINT) =
  VAR got := LOOPHOLE (x, LONGINT);
  BEGIN
    IO.Put (name & " " & Fmt.LongUnsigned (got, 16));
    IF got = bits THEN
      IO.Put (" ok\n");
    ELSE
      IO.Put (" WRONG, expected " & Fmt.LongUnsigned (bits, 16) & "\n");
      INC (failures);
    END;
  END Check;

PROCEDURE Infinity (): LONGREAL =
  BEGIN
    RETURN LOOPHOLE (Inf, LONGREAL);
  END Infinity;

PROCEDURE QuietNaN (): LONGREAL =
  BEGIN
    RETURN LOOPHOLE (NaN, LONGREAL);
  END QuietNaN;

PROCEDURE Scaled (k: LONGREAL): LONGREAL =
  BEGIN
    RETURN LOOPHOLE (Two, LONGREAL) * k;
  END Scaled;

VAR r: LONGREAL;
BEGIN
  Check ("two", LOOPHOLE (Two, LONGREAL), Two);
  Check ("minus one", LOOPHOLE (MinusOne, LONGREAL), MinusOne);
  Check ("next after one", LOOPHOLE (Next1, LONGREAL), Next1);
  Check ("pi", LOOPHOLE (Pi, LONGREAL), Pi);
  Check ("infinity", Infinity (), Inf);
  Check ("nan", QuietNaN (), NaN);
  r := LOOPHOLE (MinusOne, LONGREAL);
  Check ("assigned", r, MinusOne);
  Check ("two times three", Scaled (3.0D0), 16_4018000000000000L);
  IF failures = 0 THEN
    IO.Put ("OK\n");
  ELSE
    IO.Put (Fmt.Int (failures) & " FAILED\n");
  END;
END Main.
