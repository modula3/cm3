(* Packed fields are laid out in the target's byte order, as CG lays them
   out (#1627, #1629).  A field's offset is a logical bit number from the
   start of its record or array, logical bit k being in byte k DIV 8.  On
   a little-endian target a field's least significant bit comes first and
   a byte's first bit is its bottom one; on a big-endian target a field's
   most significant bit comes first and a byte's first bit is its top one.
   A record or array value in a packed field is its bytes, byte j at the
   field's bits 8j .. 8j + 7.  So a field of whole bytes at a byte offset
   is the integer that a natural load or store of those bytes is, and a
   field reads the same however it was written: by a constant or a
   run-time constructor, NEW, an assignment, or an element at a run-time
   index.  A value LOOPHOLE'd to a record of its bytes is those bytes as
   they are in memory.

   Each case checks the bytes of a packed record or array against the
   image those rules give for the target, and reads the fields back.  The
   output is the same on every target.  msir laid a packed field's bytes
   out little-endian whatever the target, while it read a field of whole
   bytes with a natural load: on S390X_LINUX, m3linker's Mx.TypeName
   fields (case Rev below) came out byte-reversed.  It also stored a value
   LOOPHOLE'd to a record at its computation width, a word, so
   Swap.FindByteOrder saw the high half of the word (TestLoophole). *)

UNSAFE MODULE Main;
IMPORT IO, Fmt, Text, Word, Compiler;

CONST Big = Compiler.ThisEndian = Compiler.ENDIAN.BIG;

TYPE Bytes = UNTRACED REF ARRAY [0 .. 63] OF BITS 8 FOR [0 .. 255];

VAR failures := 0;

(*--------------------------------------------------------- the expected image *)

VAR want: ARRAY [0 .. 63] OF [0 .. 255];

PROCEDURE Clear () =
  BEGIN
    FOR i := FIRST (want) TO LAST (want) DO want[i] := 0 END;
  END Clear;

PROCEDURE SetBit (p: INTEGER) =
  BEGIN
    IF Big
      THEN want[p DIV 8] := Word.Or (want[p DIV 8], Word.Shift (1, 7 - p MOD 8));
      ELSE want[p DIV 8] := Word.Or (want[p DIV 8], Word.Shift (1, p MOD 8));
    END;
  END SetBit;

(* A scalar field of w bits at bit off holding v. *)
PROCEDURE Field (off, w: INTEGER;  v: Word.T) =
  BEGIN
    FOR t := 0 TO w - 1 DO
      IF Word.Extract (v, t, 1) = 1 THEN
        IF Big THEN SetBit (off + w - 1 - t) ELSE SetBit (off + t) END;
      END;
    END;
  END Field;

(* A record or array value of n bytes, b, in a field at bit off. *)
PROCEDURE Agg (off: INTEGER;  READONLY b: ARRAY OF [0 .. 255]) =
  BEGIN
    FOR j := 0 TO LAST (b) DO Field (off + 8 * j, 8, b[j]) END;
  END Agg;

PROCEDURE Check (name: TEXT;  addr: ADDRESS;  n: INTEGER) =
  VAR got := LOOPHOLE (addr, Bytes);  ok := TRUE;
  BEGIN
    FOR i := 0 TO n - 1 DO
      IF got[i] # want[i] THEN ok := FALSE END;
    END;
    IF ok THEN RETURN END;
    INC (failures);
    IO.Put (name & ": bytes ");
    FOR i := 0 TO n - 1 DO IO.Put (Fmt.Pad (Fmt.Int (got[i], 16), 2, '0')) END;
    IO.Put (", expected ");
    FOR i := 0 TO n - 1 DO IO.Put (Fmt.Pad (Fmt.Int (want[i], 16), 2, '0')) END;
    IO.Put ("\n");
  END Check;

PROCEDURE Same (name: TEXT;  got, expected: INTEGER) =
  BEGIN
    IF got # expected THEN
      INC (failures);
      IO.Put (name & " = 16_" & Fmt.Int (got, 16) & ", expected 16_"
                & Fmt.Int (expected, 16) & "\n");
    END;
  END Same;

(*--------------------------------------- Rev: whole bytes at a byte offset *)

TYPE
  Int32 = BITS 32 FOR [-16_7fffffff - 1 .. 16_7fffffff];
  Rev = REF RECORD                      (* as m3linker's Mx.Revelation *)
    source  : INTEGER;
    lhs     : Int32;
    rhs     : Int32;
    next    : Rev;
    partial : BOOLEAN;
  END;

PROCEDURE TestRev () =
  CONST L = 16_50f86574;  R = 16_7e2f4762;  R2 = 16_01020304;
  VAR r := NEW (Rev, source := 7, lhs := L, rhs := R);
  BEGIN
    Clear ();
    Field (0, 32, L);                  (* from the byte after source *)
    Field (32, 32, R);
    Check ("Rev (NEW)", ADR (r^) + BYTESIZE (INTEGER), 8);
    Same ("Rev.lhs", r.lhs, L);
    Same ("Rev.rhs", r.rhs, R);
    r.rhs := R2;
    Clear ();
    Field (0, 32, L);
    Field (32, 32, R2);
    Check ("Rev (assigned)", ADR (r^) + BYTESIZE (INTEGER), 8);
    Same ("Rev.lhs after rhs", r.lhs, L);
    Same ("Rev.rhs assigned", r.rhs, R2);
  END TestRev;

(*------------------------------------- Two, Nib: fields across 1 to 4 bytes *)

TYPE
  Two = RECORD
    a : BITS  4 FOR [0 .. 16_F];         (* bit 0 *)
    b : BITS 12 FOR [0 .. 16_FFF];       (* bit 4: two bytes *)
    c : BITS 16 FOR [0 .. 16_FFFF];      (* bit 16 *)
  END;
  Nib = RECORD
    a : BITS  4 FOR [0 .. 16_F];         (* bit 0 *)
    b : BITS 20 FOR [0 .. 16_FFFFF];     (* bit 4: three bytes *)
    c : BITS  8 FOR [0 .. 16_FF];        (* bit 24 *)
    e : BITS  4 FOR [0 .. 16_F];         (* bit 32 *)
    d : BITS 28 FOR [0 .. 16_FFFFFFF];   (* bit 36: four bytes *)
  END;

CONST
  KTwo = Two {a := 16_A, b := 16_BCD, c := 16_1234};
  KNib = Nib {a := 16_A, b := 16_BCDEF, c := 16_12, e := 16_3,
              d := 16_4567890};

VAR gTwo := KTwo;  gNib := KNib;

PROCEDURE TestTwo (a, b, c: INTEGER) =
  VAR n := Two {a := a, b := b, c := c};  m: Two;
  BEGIN
    Clear ();
    Field (0, 4, KTwo.a);  Field (4, 12, KTwo.b);  Field (16, 16, KTwo.c);
    Check ("Two (constant)", ADR (gTwo), BYTESIZE (Two));
    Clear ();
    Field (0, 4, a);  Field (4, 12, b);  Field (16, 16, c);
    Check ("Two (constructor)", ADR (n), BYTESIZE (Two));
    m.a := a;  m.b := b;  m.c := c;
    Check ("Two (assigned)", ADR (m), BYTESIZE (Two));
    Same ("Two.a", m.a, a);  Same ("Two.b", m.b, b);  Same ("Two.c", m.c, c);
    m.b := 16_123;
    Same ("Two.a after b", m.a, a);  Same ("Two.b after b", m.b, 16_123);
    Same ("Two.c after b", m.c, c);
  END TestTwo;

PROCEDURE TestNib (a, b, c, e, d: INTEGER) =
  VAR n := Nib {a := a, b := b, c := c, e := e, d := d};  m: Nib;
  BEGIN
    Clear ();
    Field (0, 4, KNib.a);  Field (4, 20, KNib.b);  Field (24, 8, KNib.c);
    Field (32, 4, KNib.e);  Field (36, 28, KNib.d);
    Check ("Nib (constant)", ADR (gNib), BYTESIZE (Nib));
    Clear ();
    Field (0, 4, a);  Field (4, 20, b);  Field (24, 8, c);
    Field (32, 4, e);  Field (36, 28, d);
    Check ("Nib (constructor)", ADR (n), BYTESIZE (Nib));
    m.a := a;  m.b := b;  m.c := c;  m.e := e;  m.d := d;
    Check ("Nib (assigned)", ADR (m), BYTESIZE (Nib));
    Same ("Nib.a", m.a, a);  Same ("Nib.b", m.b, b);  Same ("Nib.c", m.c, c);
    Same ("Nib.e", m.e, e);  Same ("Nib.d", m.d, d);
    m.d := 16_FEDCBA9;
    Same ("Nib.e after d", m.e, e);  Same ("Nib.d after d", m.d, 16_FEDCBA9);
  END TestNib;

(*-------------- Wide: five to eight bytes, unaligned (on a 64-bit target) *)

CONST GW = BITSIZE (INTEGER) - 20;       (* 44 on a 64-bit target *)

TYPE
  Wide = RECORD
    a : BITS  4 FOR [0 .. 16_F];
    g : BITS GW FOR [0 .. Word.Shift (1, GW) - 1];
    h : BITS 16 FOR [0 .. 16_FFFF];
  END;

PROCEDURE TestWide (a, g, h: INTEGER) =
  VAR w: Wide;
  BEGIN
    g := Word.And (g, Word.Shift (1, GW) - 1);
    w := Wide {a := a, g := g, h := h};
    Clear ();
    Field (0, 4, a);  Field (4, GW, g);  Field (4 + GW, 16, h);
    Check ("Wide", ADR (w), BYTESIZE (Wide));
    Same ("Wide.g", w.g, g);  Same ("Wide.h", w.h, h);
  END TestWide;

(*--------------------- packed arrays, at indexes known only at run time *)

CONST N6 = BITSIZE (INTEGER) DIV 6;     (* 10 on a 64-bit target *)

TYPE
  A4  = ARRAY [0 .. 7] OF BITS 4 FOR [0 .. 15];         (* in a byte *)
  A6  = ARRAY [0 .. N6 - 1] OF BITS 6 FOR [0 .. 63];    (* in a word *)
  R12 = RECORD a, b, c: BITS 4 FOR [0 .. 15] END;
  A12 = ARRAY [0 .. 9] OF BITS 12 FOR R12;              (* more than a word *)

PROCEDURE TestArrays (k: INTEGER) =
  VAR a4: A4;  a6: A6;  a12: A12;
  BEGIN
    Clear ();
    FOR i := 0 TO 7 DO a4[i] := (i + k) MOD 16;  Field (4 * i, 4, (i + k) MOD 16) END;
    Check ("A4", ADR (a4), BYTESIZE (A4));
    Clear ();
    FOR i := 0 TO N6 - 1 DO
      a6[i] := (7 * i + k) MOD 64;  Field (6 * i, 6, (7 * i + k) MOD 64);
    END;
    Check ("A6", ADR (a6), BYTESIZE (A6));
    Clear ();
    FOR i := 0 TO 9 DO
      a12[i] := R12 {(i + k) MOD 16, (3 * i + k) MOD 16, (5 * i + k) MOD 16};
      Field (12 * i, 4, (i + k) MOD 16);
      Field (12 * i + 4, 4, (3 * i + k) MOD 16);
      Field (12 * i + 8, 4, (5 * i + k) MOD 16);
    END;
    Check ("A12", ADR (a12), 15);
    FOR i := 0 TO 7 DO Same ("A4[" & Fmt.Int (i) & "]", a4[i], (i + k) MOD 16) END;
    FOR i := 0 TO N6 - 1 DO
      Same ("A6[" & Fmt.Int (i) & "]", a6[i], (7 * i + k) MOD 64);
    END;
    FOR i := 0 TO 9 DO
      Same ("A12[" & Fmt.Int (i) & "].a", a12[i].a, (i + k) MOD 16);
      Same ("A12[" & Fmt.Int (i) & "].b", a12[i].b, (3 * i + k) MOD 16);
      Same ("A12[" & Fmt.Int (i) & "].c", a12[i].c, (5 * i + k) MOD 16);
    END;
  END TestArrays;

(*------------------------- Pair: a record value in a field not at a byte *)

TYPE
  S2   = RECORD c1, c2: CHAR END;
  Pair = RECORD
    x : BITS  4 FOR [0 .. 15];
    s : BITS 16 FOR S2;                  (* bit 4 *)
    y : BITS 12 FOR [0 .. 4095];
  END;

PROCEDURE Chars (s: S2): TEXT =         (* a copy of the value (#1629) *)
  BEGIN
    RETURN Fmt.Char (s.c1) & Fmt.Char (s.c2);
  END Chars;

PROCEDURE TestPair (c1, c2: CHAR) =
  VAR p := Pair {x := 16_9, s := S2 {c1, c2}, y := 16_876};
  BEGIN
    Clear ();
    Field (0, 4, 16_9);
    Agg (4, ARRAY OF [0 .. 255] {ORD (c1), ORD (c2)});
    Field (20, 12, 16_876);
    Check ("Pair", ADR (p), BYTESIZE (Pair));
    IF NOT Text.Equal (Chars (p.s), Fmt.Char (c1) & Fmt.Char (c2)) THEN
      INC (failures);
      IO.Put ("Pair.s passed by value = \"" & Chars (p.s) & "\"\n");
    END;
    Same ("Pair.y", p.y, 16_876);
  END TestPair;

(*------------------------------------------ Obj: NEW of an object type *)

TYPE
  Obj = OBJECT
    a : BITS 4 FOR [0 .. 15];
    b : BITS 12 FOR [0 .. 4095];
    c : BITS 16 FOR [0 .. 16_FFFF];
    t : Int32;                           (* not across a 32-bit word *)
  END;

PROCEDURE TestObj () =
  CONST T = 16_0a0b0c0d;
  VAR o := NEW (Obj, a := 16_5, b := 16_ABC, c := 16_DEF0, t := T);
  BEGIN
    Same ("Obj.a", o.a, 16_5);  Same ("Obj.b", o.b, 16_ABC);
    Same ("Obj.c", o.c, 16_DEF0);
    Same ("Obj.t", o.t, T);
  END TestObj;

(*------------- a value seen as a record of its bytes (Swap.FindByteOrder) *)

TYPE Four = RECORD b0, b1, b2, b3: BITS 8 FOR [0 .. 255] END;

PROCEDURE Id (x: Int32): Int32 =
  BEGIN
    RETURN x;
  END Id;

PROCEDURE TestLoophole (v: INTEGER) =
  CONST i: Int32 = 16_01020304;
  VAR x := LOOPHOLE (i, Four);  y := LOOPHOLE (Id (v), Four);
  BEGIN
    Clear ();  Field (0, 32, i);
    Check ("LOOPHOLE (constant, Four)", ADR (x), 4);
    Clear ();  Field (0, 32, v);
    Check ("LOOPHOLE (value, Four)", ADR (y), 4);
  END TestLoophole;

BEGIN
  TestRev ();
  TestTwo (16_A, 16_BCD, 16_1234);
  TestNib (16_A, 16_BCDEF, 16_12, 16_3, 16_4567890);
  TestWide (16_A, Word.Or (Word.Shift (16_BCDEF1, 24), 16_234567), 16_789A);
  TestArrays (3);
  TestPair ('A', 'z');
  TestObj ();
  TestLoophole (16_0a0b0c0d);
  IF failures = 0 THEN IO.Put ("ok\n") ELSE IO.Put ("FAILED\n") END;
END Main.
