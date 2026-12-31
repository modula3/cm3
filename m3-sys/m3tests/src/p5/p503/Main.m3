(* A value read from a variable that another thread writes is read once: the
   check of it and the use of it see one value.  C and LLVM may read an
   ordinary variable again instead of keeping its value.  Were a CASE
   statement's selector read twice, once to check that it has a label and
   again to index the table of labels, a race could make a safe module jump
   anywhere. *)

MODULE Main;
IMPORT AtomicBoolean, IO, Fmt, Thread;

CONST
  Reads = 5000000;
  Wild  = 16_123456;

TYPE
  Obj = OBJECT k: INTEGER := 0 END;
  Writer = Thread.Closure OBJECT OVERRIDES apply := Write END;

VAR
  stop := AtomicBoolean.T {FALSE};
  o := NEW (Obj);
  count := ARRAY [0 .. 8] OF INTEGER {0, ..};

PROCEDURE Write (<*UNUSED*> self: Writer): REFANY =
  VAR i := 0;
  BEGIN
    WHILE NOT AtomicBoolean.Load (stop) DO
      o.k := i MOD 8;
      o.k := Wild;
      INC (i);
    END;
    RETURN NIL;
  END Write;

PROCEDURE Select (o: Obj): INTEGER =
  BEGIN
    CASE o.k OF
    | 0 => INC (count[0]);  RETURN 3;
    | 1 => INC (count[1]);  RETURN 1;
    | 2 => INC (count[2]);  RETURN 4;
    | 3 => INC (count[3]);  RETURN 1;
    | 4 => INC (count[4]);  RETURN 5;
    | 5 => INC (count[5]);  RETURN 9;
    | 6 => INC (count[6]);  RETURN 2;
    | 7 => INC (count[7]);  RETURN 6;
    ELSE   INC (count[8]);  RETURN 0;
    END;
  END Select;

VAR n, sum := 0;
BEGIN
  WITH t = Thread.Fork (NEW (Writer)) DO
    FOR i := 1 TO Reads DO INC (sum, Select (o)) END;
    AtomicBoolean.Store (stop, TRUE);
    EVAL Thread.Join (t);
  END;
  FOR i := FIRST (count) TO LAST (count) DO INC (n, count[i]) END;
  IF n = Reads AND sum >= 0 THEN IO.Put ("OK\n") ELSE IO.Put (Fmt.Int (n) & "\n") END;
END Main.
