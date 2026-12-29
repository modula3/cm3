GENERIC MODULE Orders (Real);
(* Each group makes one TEXT of the operators whose comparison was TRUE. *)
IMPORT RuntimeError;
FROM Help IMPORT Chk, Yes, No;

CONST One = FLOAT (1.0, Real.T);

PROCEDURE Test (type: TEXT;  a, b: Real.T;  want: TEXT) =
  VAR r: TEXT;  n: INTEGER;  v: BOOLEAN;
  BEGIN
    r := "";
    v := a <  b;  IF v THEN r := r & "< "  END;
    v := a <= b;  IF v THEN r := r & "<= " END;
    v := a >  b;  IF v THEN r := r & "> "  END;
    v := a >= b;  IF v THEN r := r & ">= " END;
    Chk (type, "value", r, want);

    r := "";
    IF a <  b THEN r := r & "< "  END;
    IF a <= b THEN r := r & "<= " END;
    IF a >  b THEN r := r & "> "  END;
    IF a >= b THEN r := r & ">= " END;
    Chk (type, "IF", r, want);

    r := "";
    IF NOT (a <  b) THEN ELSE r := r & "< "  END;
    IF NOT (a <= b) THEN ELSE r := r & "<= " END;
    IF NOT (a >  b) THEN ELSE r := r & "> "  END;
    IF NOT (a >= b) THEN ELSE r := r & ">= " END;
    Chk (type, "IF NOT", r, want);

    r := "";
    IF No () THEN ELSIF a <  b THEN r := r & "< "  ELSE END;
    IF No () THEN ELSIF a <= b THEN r := r & "<= " ELSE END;
    IF No () THEN ELSIF a >  b THEN r := r & "> "  ELSE END;
    IF No () THEN ELSIF a >= b THEN r := r & ">= " ELSE END;
    Chk (type, "ELSIF", r, want);

    r := "";
    IF a <  b AND Yes () THEN r := r & "< "  END;
    IF a <= b AND Yes () THEN r := r & "<= " END;
    IF a >  b AND Yes () THEN r := r & "> "  END;
    IF a >= b AND Yes () THEN r := r & ">= " END;
    Chk (type, "IF x AND TRUE", r, want);

    r := "";
    IF Yes () AND a <  b THEN r := r & "< "  END;
    IF Yes () AND a <= b THEN r := r & "<= " END;
    IF Yes () AND a >  b THEN r := r & "> "  END;
    IF Yes () AND a >= b THEN r := r & ">= " END;
    Chk (type, "IF TRUE AND x", r, want);

    r := "";
    IF a <  b OR No () THEN r := r & "< "  END;
    IF a <= b OR No () THEN r := r & "<= " END;
    IF a >  b OR No () THEN r := r & "> "  END;
    IF a >= b OR No () THEN r := r & ">= " END;
    Chk (type, "IF x OR FALSE", r, want);

    r := "";
    IF No () OR a <  b THEN r := r & "< "  END;
    IF No () OR a <= b THEN r := r & "<= " END;
    IF No () OR a >  b THEN r := r & "> "  END;
    IF No () OR a >= b THEN r := r & ">= " END;
    Chk (type, "IF FALSE OR x", r, want);

    r := "";
    IF NOT (a <  b AND Yes ()) THEN ELSE r := r & "< "  END;
    IF NOT (a <= b AND Yes ()) THEN ELSE r := r & "<= " END;
    IF NOT (a >  b OR  No ())  THEN ELSE r := r & "> "  END;
    IF NOT (a >= b OR  No ())  THEN ELSE r := r & ">= " END;
    Chk (type, "IF NOT (x AND TRUE), NOT (x OR FALSE)", r, want);

    r := "";
    WHILE a <  b DO r := r & "< ";   EXIT END;
    WHILE a <= b DO r := r & "<= ";  EXIT END;
    WHILE a >  b DO r := r & "> ";   EXIT END;
    WHILE a >= b DO r := r & ">= ";  EXIT END;
    Chk (type, "WHILE", r, want);

    r := "";
    n := 0;  WHILE NOT (a <  b) DO n := 1;  EXIT END;
    IF n = 0 THEN r := r & "< "  END;
    n := 0;  WHILE NOT (a <= b) DO n := 1;  EXIT END;
    IF n = 0 THEN r := r & "<= " END;
    n := 0;  WHILE NOT (a >  b) DO n := 1;  EXIT END;
    IF n = 0 THEN r := r & "> "  END;
    n := 0;  WHILE NOT (a >= b) DO n := 1;  EXIT END;
    IF n = 0 THEN r := r & ">= " END;
    Chk (type, "WHILE NOT", r, want);

    (* The body runs once if the condition holds, else twice. *)
    r := "";
    n := 0;  REPEAT INC (n);  IF n = 2 THEN EXIT END UNTIL a <  b;
    IF n = 1 THEN r := r & "< "  END;
    n := 0;  REPEAT INC (n);  IF n = 2 THEN EXIT END UNTIL a <= b;
    IF n = 1 THEN r := r & "<= " END;
    n := 0;  REPEAT INC (n);  IF n = 2 THEN EXIT END UNTIL a >  b;
    IF n = 1 THEN r := r & "> "  END;
    n := 0;  REPEAT INC (n);  IF n = 2 THEN EXIT END UNTIL a >= b;
    IF n = 1 THEN r := r & ">= " END;
    Chk (type, "REPEAT", r, want);

    r := "";
    n := 0;  LOOP IF a <  b THEN EXIT END;  n := 1;  EXIT END;
    IF n = 0 THEN r := r & "< "  END;
    n := 0;  LOOP IF a <= b THEN EXIT END;  n := 1;  EXIT END;
    IF n = 0 THEN r := r & "<= " END;
    n := 0;  LOOP IF a >  b THEN EXIT END;  n := 1;  EXIT END;
    IF n = 0 THEN r := r & "> "  END;
    n := 0;  LOOP IF a >= b THEN EXIT END;  n := 1;  EXIT END;
    IF n = 0 THEN r := r & ">= " END;
    Chk (type, "IF x THEN EXIT", r, want);

    r := "";
    TRY <*ASSERT a <  b*> r := r & "< "  EXCEPT RuntimeError.E => END;
    TRY <*ASSERT a <= b*> r := r & "<= " EXCEPT RuntimeError.E => END;
    TRY <*ASSERT a >  b*> r := r & "> "  EXCEPT RuntimeError.E => END;
    TRY <*ASSERT a >= b*> r := r & ">= " EXCEPT RuntimeError.E => END;
    Chk (type, "ASSERT", r, want);

    r := "";
    TRY <*ASSERT NOT a <  b*> EXCEPT RuntimeError.E => r := r & "< "  END;
    TRY <*ASSERT NOT a <= b*> EXCEPT RuntimeError.E => r := r & "<= " END;
    TRY <*ASSERT NOT a >  b*> EXCEPT RuntimeError.E => r := r & "> "  END;
    TRY <*ASSERT NOT a >= b*> EXCEPT RuntimeError.E => r := r & ">= " END;
    Chk (type, "ASSERT NOT", r, want);
  END Test;

PROCEDURE TestOne (type: TEXT;  a: Real.T;  want: TEXT) =
  (* A constant operand is loaded last, which can swap the operands. *)
  VAR r := "";
  BEGIN
    IF a <  One THEN r := r & "< "  END;
    IF a <= One THEN r := r & "<= " END;
    IF a >  One THEN r := r & "> "  END;
    IF a >= One THEN r := r & ">= " END;
    Chk (type, "IF x op 1", r, want);

    r := "";
    IF One >  a THEN r := r & "< "  END;
    IF One >= a THEN r := r & "<= " END;
    IF One <  a THEN r := r & "> "  END;
    IF One <= a THEN r := r & ">= " END;
    Chk (type, "IF 1 op x", r, want);
  END TestOne;

BEGIN
END Orders.
