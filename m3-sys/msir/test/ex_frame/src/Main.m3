MODULE Main;
IMPORT RTProcess, Thread, Text, IO, Fmt;
EXCEPTION E (INTEGER);  F;  G (REAL);  H (LONGREAL);  T (TEXT);
          R (RECORD a, b, c: INTEGER END);

VAR log := 0;  fails := 0;  mu := NEW (MUTEX);

PROCEDURE Check (cond: BOOLEAN;  code: INTEGER) =
  BEGIN IF NOT cond THEN fails := fails * 1000 + code END END Check;

PROCEDURE Raise (k: INTEGER) RAISES ANY =
  BEGIN
    CASE k OF
    | 1 => RAISE E (42)
    | 2 => RAISE F
    | 3 => RAISE G (2.5)
    | 4 => RAISE H (-1.25D0)
    | 5 => RAISE T ("tee")
    | 6 => RAISE R (RECORD a, b, c: INTEGER END {7, 8, 9})
    ELSE
    END;
  END Raise;

(* registers vs longjmp: accumulators changed in a TRY, read after *)
PROCEDURE Acc (n, at: INTEGER): INTEGER =
  VAR sum := 0;  prod := 1;  i := 0;
  BEGIN
    TRY
      WHILE i < n DO
        INC (sum, i);  prod := (prod * 3) MOD 1000003;
        IF i = at THEN Raise (1) END;
        INC (i);
      END;
    EXCEPT
    | E (v) => RETURN sum * 1000 + prod MOD 1000 + i * 1000000 + v * 0;
    END;
    RETURN -1;
  END Acc;

PROCEDURE AccFin (n, at: INTEGER): INTEGER =
  VAR sum := 0;  i := 0;  seen := 0;
  BEGIN
    TRY
      TRY
        WHILE i < n DO
          INC (sum, i * i);
          IF i = at THEN Raise (2) END;
          INC (i);
        END;
      FINALLY
        seen := sum + i;
      END;
    EXCEPT
    | F => RETURN seen * 10 + 1;
    END;
    RETURN seen * 10;
  END AccFin;

PROCEDURE Args (k: INTEGER): INTEGER =
  BEGIN
    TRY Raise (k);
    EXCEPT
    | E (v) => RETURN v;
    | G (r) => IF r = 2.5 THEN RETURN 3 END;
    | H (d) => IF d = -1.25D0 THEN RETURN 4 END;
    | T (t) => IF Text.Equal (t, "tee") THEN RETURN 5 END;
    | R (r) => RETURN r.a * 100 + r.b * 10 + r.c;
    ELSE RETURN 99;
    END;
    RETURN 0;
  END Args;

PROCEDURE TwoFinally (k: INTEGER): INTEGER RAISES ANY =
  BEGIN
    TRY
      TRY
        IF k = 0 THEN RETURN 10 END;
        Raise (k);
      FINALLY
        INC (log);
      END;
    FINALLY
      INC (log, 10);
    END;
    RETURN 20;
  END TwoFinally;

PROCEDURE ExitThrough (): INTEGER =
  VAR n := 0;
  BEGIN
    LOOP
      TRY
        INC (n);
        IF n = 4 THEN EXIT END;
      FINALLY
        INC (log);
      END;
    END;
    RETURN n;
  END ExitThrough;

PROCEDURE Replace (): INTEGER =
  BEGIN
    TRY
      TRY Raise (1);
      FINALLY Raise (2);
      END;
    EXCEPT
    | E => RETURN 1;
    | F => RETURN 2;
    END;
    RETURN 0;
  END Replace;

PROCEDURE Reraise (): INTEGER =
  VAR x := 0;
  BEGIN
    TRY
      TRY
        x := 5;  Raise (1);
      EXCEPT
      | E (v) => x := x + v;  RAISE F;
      END;
    EXCEPT
    | F => RETURN x;
    END;
    RETURN -1;
  END Reraise;

PROCEDURE InHandler (): INTEGER =
  VAR x := 0;
  BEGIN
    TRY Raise (1);
    EXCEPT
    | E =>
        TRY x := 1;  Raise (2);  EXCEPT F => INC (x, 10) END;
    END;
    TRY x := x * 2;
    FINALLY
      TRY Raise (3) EXCEPT G => INC (x, 100) END;
    END;
    RETURN x;
  END InHandler;

PROCEDURE Locked (k: INTEGER): INTEGER RAISES ANY =
  BEGIN
    TRY
      LOCK mu DO
        IF k = 0 THEN RETURN 1 END;
        Raise (k);
      END;
    EXCEPT
    | E => RETURN 2;
    END;
    RETURN 3;
  END Locked;

PROCEDURE Outer (): INTEGER =
  VAR v := 0;
  PROCEDURE Inner () RAISES {E} =
    BEGIN INC (v, 7);  RAISE E (v) END Inner;
  BEGIN
    TRY
      v := 1;  Inner ();
    EXCEPT
    | E (w) => RETURN v * 100 + w;
    END;
    RETURN 0;
  END Outer;

PROCEDURE NoRaise () RAISES {} =
  BEGIN INC (log) END NoRaise;

PROCEDURE Some (k: INTEGER) RAISES {E, F} =
  BEGIN IF k > 0 THEN Raise (k) END END Some;


PROCEDURE Worker (<*UNUSED*> c: Thread.Closure): REFANY =
  BEGIN
    FOR i := 1 TO 1000 DO
      Check (Acc (10, i MOD 12) # 0, 40);  TRY Check (Locked (i MOD 2) # 0, 41) EXCEPT ELSE Check (FALSE, 42) END;
    END;
    RETURN NIL;
  END Worker;

BEGIN
  Check (Acc (10, 100) = -1, 1);
  Check (Acc (10, 6) = 21 * 1000 + 187 + 6000000, 2);
  Check (AccFin (10, 100) = (285 + 10) * 10, 3);
  Check (AccFin (10, 3) = (14 + 3) * 10 + 1, 4);
  FOR k := 1 TO 6 DO Check (Args (k) = ARRAY [1..6] OF INTEGER {42, 99, 3, 4, 5, 789}[k], 10 + k) END;
  log := 0;
  Check (TwoFinally (0) = 10 AND log = 11, 20);
  TRY EVAL TwoFinally (2) EXCEPT F => Check (log = 22, 21) END;
  log := 0;
  Check (ExitThrough () = 4 AND log = 4, 22);
  Check (Replace () = 2, 23);
  Check (Reraise () = 47, 24);
  Check (InHandler () = 122, 25);
  Check (Locked (0) = 1, 26);
  Check (Locked (1) = 2, 27);
  TRY EVAL Locked (2) EXCEPT F => END;
  Check (Locked (0) = 1, 28);   (* mu was released each time *)
  Check (Outer () = 808, 29);
  NoRaise ();  Some (0);
  TRY Some (1) EXCEPT E (v) => Check (v = 42, 30) END;
  WITH t = Thread.Fork (NEW (Thread.Closure, apply := Worker)) DO
    Check (Thread.Join (t) = NIL, 31);
  END;
  IF fails # 0 THEN IO.Put ("fails " & Fmt.Int (fails) & "\n"); RTProcess.Exit (1) END;
END Main.
