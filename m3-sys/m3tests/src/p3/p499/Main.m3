(* A racy read of a LONGINT subrange never gives a value outside it.

   On a 32-bit target such a read takes two loads, so it can join the high
   word of one value to the low word of another: 16_1FFFFFFFF from a variable
   of type R below.  The compiler trusts the type, so nothing caught it when
   the value was then assigned to another R.  The read now checks its value
   where that can happen: a race can raise RuntimeError.E, but it can't go on
   with a value outside the subrange. *)

MODULE Main;
IMPORT AtomicBoolean, Fmt, IO, RuntimeError, Thread;

CONST
  Reads = 500000;
  Unit = 16_40000000L;
  Hi = 16_100000000L;

TYPE
  R = [0L .. Hi];              (* Hi - 1L and Hi can be read as 16_1FFFFFFFF *)
  N = [-Hi - 1L .. Hi];
  Obj = OBJECT r: R := 0L;  n: N := 0L END;
  Writer = Thread.Closure OBJECT OVERRIDES apply := Write END;

VAR
  stop := AtomicBoolean.T {FALSE};
  o := NEW (Obj);
  e := NEW (REF ARRAY OF R, 3);
  g: R := 0L;
  high := ARRAY [0L .. 4L] OF INTEGER {0, 1, 2, 3, 4};
  failures := 0;

PROCEDURE Set (r: R) =
  BEGIN
    o.r := r;  e[1] := r;  g := r;  o.n := -r;
  END Set;

PROCEDURE Write (<*UNUSED*> self: Writer): REFANY =
  BEGIN
    WHILE NOT AtomicBoolean.Load (stop) DO
      FOR i := 1 TO 100 DO Set (Hi - 1L);  Set (Hi) END;
    END;
    RETURN NIL;
  END Write;

PROCEDURE Check (what: TEXT;  v, lo, hi: LONGINT) =
  BEGIN
    IF v < lo OR hi < v THEN
      INC (failures);
      IF failures <= 10 THEN
        IO.Put (what & " read as 16_" & Fmt.LongUnsigned (v) & "\n");
      END;
    END;
  END Check;

PROCEDURE ByRef (VAR r: R) =
  BEGIN
    Check ("a VAR parameter", r, 0L, Hi);
  END ByRef;

PROCEDURE Subscript () =
  VAR i := high[o.r DIV Unit];
  BEGIN
    IF i < 3 AND i # 0 OR i > 4 THEN
      INC (failures);
      IF failures <= 10 THEN IO.Put ("element " & Fmt.Int (i) & "\n") END;
    END;
  END Subscript;

PROCEDURE Read (kind: INTEGER) =
  BEGIN
    CASE kind OF
    | 0 => Check ("a field", o.r, 0L, Hi);
    | 1 => Check ("an element", e[1], 0L, Hi);
    | 2 => Check ("a global", g, 0L, Hi);
    | 3 => Check ("a negative field", o.n, FIRST (N), LAST (N));
    | 4 => ByRef (o.r);
    | 5 => WITH r = o.r DO Check ("a WITH", r, 0L, Hi) END;
    | 6 => Subscript ();
    ELSE
    END;
  END Read;

PROCEDURE Quiet (r: R) =
  (* No race: each read gives the value written. *)
  BEGIN
    Set (r);
    IF o.r # r OR e[1] # r OR g # r OR o.n # -r THEN
      INC (failures);
      IO.Put ("16_" & Fmt.LongUnsigned (r) & " read back wrong\n");
    END;
  END Quiet;

BEGIN
  Quiet (0L);  Quiet (1L);  Quiet (Unit);  Quiet (Hi - 1L);  Quiet (Hi);

  WITH t = Thread.Fork (NEW (Writer)) DO
    FOR kind := 0 TO 6 DO
      FOR i := 1 TO Reads DO
        TRY Read (kind) EXCEPT RuntimeError.E => (* the check *) END;
      END;
    END;
    AtomicBoolean.Store (stop, TRUE);
    EVAL Thread.Join (t);
  END;

  IF failures = 0 THEN IO.Put ("OK\n") END;
END Main.
