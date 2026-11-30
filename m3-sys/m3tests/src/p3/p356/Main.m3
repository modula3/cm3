(* An equality of records or arrays, used as a value, evaluated each
   operand twice: EqualExpr.Prep prepared the operands and then called
   PrepBR, which prepared them again.  A procedure called in an operand
   was called twice. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  F = ARRAY [0..3] OF INTEGER;
  F9 = ARRAY [0..8] OF INTEGER;
  R = RECORD c: CHAR;  i: INTEGER END;
  Big = RECORD a: F9;  t: TEXT END;

VAR
  r := NEW (REF ARRAY OF INTEGER, 4);
  cnt := 0;

PROCEDURE G (k: INTEGER): F =
  BEGIN INC (cnt);  RETURN F {k, k + 1, k + 2, k + 3} END G;
PROCEDURE G9 (k: INTEGER): F9 =
  BEGIN INC (cnt);  RETURN F9 {k, ..} END G9;
PROCEDURE GR (k: INTEGER): R =
  BEGIN INC (cnt);  RETURN R {'a', k} END GR;
PROCEDURE GB (k: INTEGER): Big =
  BEGIN INC (cnt);  RETURN Big {F9 {k, ..}, "t"} END GB;
PROCEDURE Rf (): REF ARRAY OF INTEGER =
  BEGIN INC (cnt);  RETURN r END Rf;

PROCEDURE B (name: TEXT;  x: BOOLEAN) =
  BEGIN
    IO.Put (name & ": " & Fmt.Bool (x) & ", " & Fmt.Int (cnt) & " calls\n");
    cnt := 0;
  END B;

PROCEDURE Branch (name: TEXT) =
  (* the same comparisons as conditions *)
  VAR n := 0;
  BEGIN
    IF Rf ()^ = G (1) THEN INC (n) END;
    IF G9 (1) = G9 (1) THEN INC (n) END;
    IF GR (1) # GR (2) THEN INC (n) END;
    WHILE GB (1) # GB (1) DO INC (n) END;
    IO.Put (name & ": " & Fmt.Int (n) & " true, " & Fmt.Int (cnt) & " calls\n");
    cnt := 0;
  END Branch;

BEGIN
  FOR j := 0 TO 3 DO r[j] := j + 1 END;
  B ("r^ = G (1)", r^ = G (1));
  B ("G (1) = r^", G (1) = r^);
  B ("Rf ()^ = G (1)", Rf ()^ = G (1));
  B ("Rf ()^ = Rf ()^", Rf ()^ = Rf ()^);
  B ("G (1) = G (1)", G (1) = G (1));
  B ("G (1) = G (2)", G (1) = G (2));
  B ("G9 (1) = G9 (1)", G9 (1) = G9 (1));
  B ("G9 (1) # G9 (1)", G9 (1) # G9 (1));
  B ("GR (1) = GR (1)", GR (1) = GR (1));
  B ("GR (1) # GR (2)", GR (1) # GR (2));
  B ("GB (1) = GB (1)", GB (1) = GB (1));
  B ("GB (1) = GB (2)", GB (1) = GB (2));
  Branch ("as conditions");
END Main.
