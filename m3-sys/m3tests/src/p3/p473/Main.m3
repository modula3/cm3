(* A procedure value is a closure (a nested procedure passed as an actual)
   or a plain procedure, and a call through a formal tells them apart by
   the target's closure encoding (MSIR-design O18): a low-bit tag, the top
   bit, or a marker word.  Plain procedures, C functions among them (one at
   an odd address on x86), are never taken for closures; closures made at
   many stack depths, on the main thread's stack and on a forked thread's,
   all are, and their values all follow the one encoding; procedure
   equality compares a closure by its procedure and activation. *)
UNSAFE MODULE Main;

IMPORT IO, Word, Thread;

TYPE P = PROCEDURE (x: INTEGER): INTEGER;

<*EXTERNAL o18_odd_add1*> PROCEDURE OddAdd1 (x: INTEGER): INTEGER;
<*EXTERNAL o18_add2*>     PROCEDURE Add2 (x: INTEGER): INTEGER;

TYPE Enc = {Unknown, LowBit, TopBit, Even};

VAR
  fails := 0;
  enc   := Enc.Unknown;
  seen  := 0;
  mu    := NEW (MUTEX);

PROCEDURE Check (ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF NOT ok THEN INC (fails);  IO.Put ("FAIL: " & what & "\n") END;
  END Check;

PROCEDURE Bits (p: P): Word.T =
  (* p's value as the formal holds it *)
  BEGIN
    RETURN LOOPHOLE (ADR (p), UNTRACED REF Word.T)^;
  END Bits;

PROCEDURE EncOf (b: Word.T): Enc =
  BEGIN
    IF Word.And (b, 1) # 0 THEN RETURN Enc.LowBit END;
    IF BITSIZE (ADDRESS) = 64 AND LOOPHOLE (b, INTEGER) < 0 THEN
      RETURN Enc.TopBit;
    END;
    RETURN Enc.Even;
  END EncOf;

PROCEDURE Call (p: P;  x: INTEGER): INTEGER =
  BEGIN
    RETURN p (x);
  END Call;

PROCEDURE CallVar (VAR p: P;  x: INTEGER): INTEGER =
  BEGIN
    RETURN p (x);
  END CallVar;

PROCEDURE Same (p, q: P): BOOLEAN =
  BEGIN
    RETURN p = q;
  END Same;

PROCEDURE IsNil (p: P): BOOLEAN =
  BEGIN
    RETURN p = NIL;
  END IsNil;

PROCEDURE Plain (x: INTEGER): INTEGER =
  BEGIN
    RETURN 3 * x;
  END Plain;

PROCEDURE NoteClosure (p: P;  k: INTEGER) =
  (* p is a closure that adds k *)
  VAR e := EncOf (Bits (p));
  BEGIN
    LOCK mu DO
      IF enc = Enc.Unknown THEN enc := e END;
      Check (e = enc, "a closure's value follows another encoding");
      INC (seen);
    END;
    Check (Call (p, 10) = 10 + k, "call of a closure");
    Check (CallVar (p, 20) = 20 + k, "call of a closure through a VAR formal");
    Check (Same (p, p), "a closure equals itself");
    Check (NOT Same (p, Plain), "a closure is not a plain procedure");
    Check (NOT IsNil (p), "a closure is not NIL");
  END NoteClosure;

PROCEDURE Deep (n, k: INTEGER) =
  VAR pad: ARRAY [0 .. 63] OF INTEGER;
  PROCEDURE Nested (x: INTEGER): INTEGER =
    BEGIN
      RETURN x + k + pad[n MOD 64];
    END Nested;
  BEGIN
    FOR i := FIRST (pad) TO LAST (pad) DO pad[i] := 0 END;
    NoteClosure (Nested, k);
    IF n > 0 THEN Deep (n - 1, k + 1) END;
    (* a closure of this activation is not one of another *)
    Check (NOT Same (Nested, OddAdd1), "a closure is not a C function");
  END Deep;

PROCEDURE NotePlain (p: P;  x, r: INTEGER;  what: TEXT) =
  BEGIN
    Check (Call (p, x) = r, what & " through a formal");
    Check (CallVar (p, x) = r, what & " through a VAR formal");
    Check (Same (p, p), what & " equals itself");
    Check (NOT IsNil (p), what & " is not NIL");
  END NotePlain;

TYPE Forked = Thread.SizedClosure OBJECT OVERRIDES apply := Apply END;

PROCEDURE Apply (<*UNUSED*> self: Forked): REFANY =
  BEGIN
    Deep (400, 0);
    RETURN NIL;
  END Apply;

VAR t: Thread.T;

BEGIN
  NotePlain (Plain, 5, 15, "a Modula-3 procedure");
  NotePlain (Add2, 5, 7, "a C function");
  NotePlain (OddAdd1, 5, 6, "a C function at an odd address on x86");
  Deep (1000, 0);
  t := Thread.Fork (NEW (Forked, stackSize := 1024 * 1024));
  EVAL Thread.Join (t);
  Check (seen = 1001 + 401, "closures seen");
  (* no plain procedure has the closures' tag *)
  IF enc = Enc.LowBit OR enc = Enc.TopBit THEN
    Check (EncOf (Bits (Plain)) # enc, "a Modula-3 procedure has the tag");
    Check (EncOf (Bits (Add2)) # enc, "a C function has the tag");
    IF enc = Enc.TopBit THEN
      Check (EncOf (Bits (OddAdd1)) # enc, "an odd C function has the tag");
    END;
  END;
  IF fails = 0 THEN IO.Put ("OK\n") END;
END Main.
