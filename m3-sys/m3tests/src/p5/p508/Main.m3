(* A racy read of a packed field never gives a value outside its type.

   A field that has more than one byte of bits, but not as many as a machine
   integer has, takes several accesses to load or to store.  So does one that
   crosses a byte or is not aligned to its size.  A read can then join bits
   of two values, 16_FF and 16_100 as 16_1FF say, and the compiler trusts the
   type.  The read now checks its value: a race can raise RuntimeError.E, but
   it can't go on with a value outside the type. *)

MODULE Main;
IMPORT AtomicBoolean, Fmt, IO, RuntimeError, Thread;

CONST
  Reads = 200000;

TYPE
  S5  = [0 .. 16];                    (* 15 and 16 give 31 *)
  S12 = [0 .. 16_100];                (* 16_FF and 16_100 give 16_1FF *)
  N12 = [-16_101 .. 16_100];
  S24 = [0 .. 16_10000];
  S28 = [0L .. 16_1000000L];
  All = [0 .. 16_FFF];                (* any 12 bits are one: not checked *)
  Color = {C0, C1, C2, C3, C4, C5, C6, C7, C8};

  R = RECORD
    a: BITS 6 FOR [0 .. 63] := 0;
    five: BITS 5 FOR S5 := 0;         (* crosses a byte *)
    b: BITS 5 FOR [0 .. 31] := 0;
    c: BITS 16 FOR [0 .. 16_FFFF] := 0;
    twelve: BITS 12 FOR S12 := 0;
    all: BITS 12 FOR All := 0;
    d: BITS 8 FOR [0 .. 255] := 0;
  END;
  Q = RECORD
    neg: BITS 12 FOR N12 := 0;
    color: BITS 12 FOR Color := Color.C0;
    e: BITS 8 FOR [0 .. 255] := 0;
    three: BITS 24 FOR S24 := 0;      (* bytes, but three of them *)
    f: BITS 8 FOR [0 .. 255] := 0;
  END;
  L = RECORD
    long: BITS 28 FOR S28 := 0L;
    g: BITS 4 FOR [0 .. 15] := 0;
  END;
  U = RECORD
    h: BITS 8 FOR [0 .. 255] := 0;
    odd: BITS 16 FOR S12 := 0;        (* at an odd byte *)
    i: BITS 8 FOR [0 .. 255] := 0;
  END;
  E = BITS 32 FOR RECORD
    j: BITS 8 FOR [0 .. 255] := 0;
    x: BITS 24 FOR S24 := 0;
  END;
  In = RECORD
    s: S12 := 0;                      (* aligned here *)
    k, l: BITS 8 FOR [0 .. 255] := 0;
  END;
  Out = RECORD
    m: BITS 8 FOR [0 .. 255] := 0;
    in: BITS 32 FOR In;               (* but not here *)
    n: BITS 24 FOR [0 .. 16_FFFFFF] := 0;
  END;
  Obj = OBJECT
    r: R;  q: Q;  l: L;  u: U;  out: Out;
    own: BITS 24 FOR S24 := 0;
    e12: ARRAY [0 .. 1] OF BITS 12 FOR S12;
    e24: ARRAY [0 .. 3] OF E;
  END;
  Writer = Thread.Closure OBJECT OVERRIDES apply := Write END;

VAR
  stop := AtomicBoolean.T {FALSE};
  o := NEW (Obj);
  one := 1;
  failures := 0;
  said: TEXT := NIL;                  (* the last failure reported *)

PROCEDURE Set (high: BOOLEAN) =
  BEGIN
    IF high THEN
      o.r.five := 16;  o.r.twelve := 16_100;  o.r.all := 16_F00;
      o.q.neg := 16_100;  o.q.color := Color.C8;  o.q.three := 16_10000;
      o.l.long := 16_1000000L;  o.u.odd := 16_100;  o.out.in.s := 16_100;  o.own := 16_10000;
      o.e12[one] := 16_100;  o.e24[one].x := 16_10000;
    ELSE
      o.r.five := 15;  o.r.twelve := 16_FF;  o.r.all := 16_FF;
      o.q.neg := -16_101;  o.q.color := Color.C7;  o.q.three := 16_FFFF;
      o.l.long := 16_FFFFFFL;  o.u.odd := 16_FF;  o.out.in.s := 16_FF;  o.own := 16_FFFF;
      o.e12[one] := 16_FF;  o.e24[one].x := 16_FFFF;
    END;
  END Set;

PROCEDURE Write (<*UNUSED*> self: Writer): REFANY =
  BEGIN
    WHILE NOT AtomicBoolean.Load (stop) DO
      FOR i := 1 TO 100 DO Set (TRUE);  Set (FALSE) END;
    END;
    RETURN NIL;
  END Write;

PROCEDURE Check (what: TEXT;  v, lo, hi: INTEGER) =
  BEGIN
    IF v < lo OR hi < v THEN
      INC (failures);
      IF what # said THEN
        IO.Put (what & " read as " & Fmt.Int (v) & "\n");  said := what;
      END;
    END;
  END Check;

PROCEDURE CheckL (what: TEXT;  v, lo, hi: LONGINT) =
  BEGIN
    IF v < lo OR hi < v THEN
      INC (failures);
      IF what # said THEN
        IO.Put (what & " read as " & Fmt.LongInt (v) & "\n");  said := what;
      END;
    END;
  END CheckL;

PROCEDURE Read (kind: INTEGER) =
  BEGIN
    CASE kind OF
    | 0  => Check ("5 bits that cross a byte", o.r.five, 0, 16);
    | 1  => Check ("12 bits", o.r.twelve, 0, 16_100);
    | 2  => Check ("12 signed bits", o.q.neg, -16_101, 16_100);
    | 3  => Check ("an enumeration", ORD (o.q.color), 0, 8);
    | 4  => Check ("24 bits", o.q.three, 0, 16_10000);
    | 5  => CheckL ("28 bits", o.l.long, 0L, 16_1000000L);
    | 6  => Check ("16 bits at an odd byte", o.u.odd, 0, 16_100);
    | 7  => Check ("24 bits of an object", o.own, 0, 16_10000);
    | 8  => Check ("an element of 12 bits", o.e12[one], 0, 16_100);
    | 9  => Check ("24 bits of an element", o.e24[one].x, 0, 16_10000);
    | 10 => WITH x = o.r.twelve DO Check ("a WITH", x, 0, 16_100) END;
    | 11 => VAR r := o.r; BEGIN
              Check ("12 bits of a copy", r.twelve, 0, 16_100);
            END;
    | 12 => VAR q := o.q; BEGIN
              Check ("24 bits of a copy", q.three, 0, 16_10000);
            END;
    | 13 => Check ("16 bits of a record at an odd byte", o.out.in.s, 0, 16_100);
    | 14 => WITH x = o.out.in.s DO Check ("a WITH at an odd byte", x, 0, 16_100) END;
    ELSE
    END;
  END Read;

PROCEDURE Quiet (high: BOOLEAN) =
  (* No race: each read gives the value written. *)
  VAR small := 16_FF;  big := 16_FFFF;
  BEGIN
    Set (high);
    IF high THEN INC (small);  INC (big) END;
    IF o.r.five # 15 + ORD (high) OR o.r.twelve # small
      OR o.q.neg # ARRAY BOOLEAN OF INTEGER {-16_101, 16_100} [high]
      OR ORD (o.q.color) # 7 + ORD (high) OR o.q.three # big
      OR o.l.long # 16_FFFFFFL + VAL (ORD (high), LONGINT)
      OR o.u.odd # small OR o.out.in.s # small OR o.own # big
      OR o.e12[one] # small
      OR o.e24[one].x # big THEN
      INC (failures);
      IO.Put ("a value was read back wrong\n");
    END;
  END Quiet;

PROCEDURE ReadAll () =
  (* A value that uses all its bits may be any mixture. *)
  VAR sum := 0;
  BEGIN
    FOR i := 1 TO Reads DO INC (sum, o.r.all) END;
    IF sum < 0 THEN IO.Put ("a negative sum\n") END;
  END ReadAll;

BEGIN
  Quiet (TRUE);  Quiet (FALSE);

  WITH t = Thread.Fork (NEW (Writer)) DO
    FOR kind := 0 TO 14 DO
      FOR i := 1 TO Reads DO
        TRY Read (kind) EXCEPT RuntimeError.E => (* the check *) END;
      END;
    END;
    ReadAll ();
    AtomicBoolean.Store (stop, TRUE);
    EVAL Thread.Join (t);
  END;

  IF failures = 0 THEN IO.Put ("OK\n") END;
END Main.
