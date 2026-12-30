MODULE Main;
(* One thread allocates objects and stores each reference in a variable that
   another thread reads without synchronisation.  That race is an error in the
   program, and the reader may get NIL, the variable's old value.  But this is
   a safe module, so if it gets the new reference it must not find an object
   with no type, no bounds or no initial value, as it could on an ARM, which
   may show the store of the reference before those that made the object.

   The threads meet, by way of an Atomic, only between rounds. *)

IMPORT AtomicInteger, IO, Fmt, Scheduler, Thread, Time;

CONST
  N      = 512;
  Rounds = 3000;
  Limit  = 5.0D0;  (* seconds, for a slow machine *)
  Tries  = 3000;   (* reads of a variable that is still NIL *)

TYPE
  Kind  = {Array, UntracedArray, Object, Record};
  Rec   = REF RECORD a := 7 END;
  Obj   = OBJECT a := 7 METHODS m (): INTEGER := M END;
  Slot  = RECORD
      a: REF ARRAY OF INTEGER := NIL;
      u: UNTRACED REF ARRAY OF INTEGER := NIL;
      r: REFANY := NIL;
      pad: ARRAY [0..12] OF INTEGER;  (* on cache lines of its own *)
    END;

VAR
  slots  : ARRAY [0..N - 1] OF Slot;
  round  := AtomicInteger.T {0};  (* the round to write; -1: stop *)
  written:= AtomicInteger.T {0};  (* the last round written *)
  nothing:= AtomicInteger.T {0};
  wrong  := ARRAY Kind OF INTEGER {0, ..};

PROCEDURE M (o: Obj): INTEGER = BEGIN RETURN o.a END M;

PROCEDURE KindOf (n: INTEGER): Kind =
  BEGIN
    (* untraced arrays are never freed: few of them *)
    IF n MOD 64 = 0 THEN RETURN Kind.UntracedArray END;
    CASE n MOD 3 OF
    | 0 => RETURN Kind.Array;
    | 1 => RETURN Kind.Object;
    ELSE   RETURN Kind.Record;
    END;
  END KindOf;

PROCEDURE Await (READONLY v: AtomicInteger.T;  not: INTEGER): INTEGER =
  VAR n := 0;  x: INTEGER;
  BEGIN
    LOOP
      x := AtomicInteger.Load (v);
      IF x # not THEN RETURN x END;
      INC (n);
      IF n MOD 10000 = 0 THEN Scheduler.Yield () END;
    END;
  END Await;

PROCEDURE Write (<*UNUSED*> cl: Thread.Closure): REFANY =
  VAR n := 0;
  BEGIN
    LOOP
      n := Await (round, n);
      IF n = -1 THEN RETURN NIL END;
      CASE KindOf (n) OF
      | Kind.Array =>
          FOR i := 0 TO N - 1 DO slots[i].a := NEW (REF ARRAY OF INTEGER, 5) END;
      | Kind.UntracedArray =>
          FOR i := 0 TO N - 1 DO
            slots[i].u := NEW (UNTRACED REF ARRAY OF INTEGER, 5);
          END;
      | Kind.Object => FOR i := 0 TO N - 1 DO slots[i].r := NEW (Obj) END;
      | Kind.Record => FOR i := 0 TO N - 1 DO slots[i].r := NEW (Rec) END;
      END;
      AtomicInteger.Store (written, n);
    END;
  END Write;

PROCEDURE Right (kind: Kind;  VAR s: Slot): BOOLEAN =
  (* Read s until it is not NIL, or for long enough. *)
  VAR k := 0;
  BEGIN
    WHILE k < Tries DO
      CASE kind OF
      | Kind.Array =>
          VAR a := s.a; BEGIN
            IF a # NIL THEN RETURN NUMBER (a^) = 5 END;
          END;
      | Kind.UntracedArray =>
          VAR u := s.u; BEGIN
            IF u # NIL THEN RETURN NUMBER (u^) = 5 END;
          END;
      | Kind.Object, Kind.Record =>
          VAR r := s.r;
          BEGIN
            IF r # NIL THEN
              TYPECASE r OF
              | Obj (o) => RETURN o.m () = 7;
              | Rec (x) => RETURN x.a = 7;
              ELSE         RETURN FALSE;
              END;
            END;
          END;
      END;
      (* the compiler can't see that this leaves s alone *)
      EVAL AtomicInteger.Load (nothing);
      INC (k);
    END;
    RETURN TRUE;
  END Right;

VAR
  writer := Thread.Fork (NEW (Thread.Closure, apply := Write));
  start  := Time.Now ();
  bad    := FALSE;
BEGIN
  FOR n := 1 TO Rounds DO
    IF Time.Now () - start > Limit THEN EXIT END;
    AtomicInteger.Store (round, n);
    FOR i := 0 TO N - 1 DO
      IF NOT Right (KindOf (n), slots[i]) THEN INC (wrong[KindOf (n)]) END;
    END;
    WHILE AtomicInteger.Load (written) # n DO Scheduler.Yield () END;
    FOR i := 0 TO N - 1 DO
      slots[i].a := NIL;  slots[i].u := NIL;  slots[i].r := NIL;
    END;
  END;
  AtomicInteger.Store (round, -1);
  EVAL Thread.Join (writer);
  FOR k := FIRST (Kind) TO LAST (Kind) DO
    IF wrong[k] # 0 THEN
      bad := TRUE;
      IO.Put (Fmt.Int (wrong[k]) & " wrong, kind " & Fmt.Int (ORD (k)) & "\n");
    END;
  END;
  IF NOT bad THEN IO.Put ("OK\n") END;
END Main.
