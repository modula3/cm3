(* Static initializers whose top bit is set.  A global's initial value, or
   a constant the compiler lays out in memory, is a sequence of integer
   words.  The front end builds the words of a set and of packed fields as
   unsigned values.  When such a word had its top bit set, the llvm back
   end took it to be the value of the integer initializer before it (it
   converted the word to a host INTEGER, which failed, and ignored the
   failure).

   Checked here: sets holding the last element of a word; packed arrays of
   BOOLEAN and of nibbles that fill their words; a record whose set lies
   between two integers; Word.T and LONGINT globals and an array of Word.T
   with the top bit set; the same as constants copied to locals; and, where
   INTEGER has 64 bits, packed fields of 33 to 63 bits (Wide). *)
MODULE Main;
IMPORT IO, Fmt, Word, Long, Check, Wide;
FROM Check IMPORT Chk, LChk;

CONST W = BITSIZE (INTEGER);
CONST Top = Word.LeftShift (1, W - 1);

TYPE
  S64 = SET OF [0 .. 63];
  S128 = SET OF [0 .. 127];
  Bools = ARRAY [0 .. 63] OF BITS 1 FOR BOOLEAN;
  Nibs = ARRAY [0 .. 15] OF BITS 4 FOR [0 .. 15];
  Words = ARRAY [0 .. 2] OF Word.T;
  Mixed = RECORD x: INTEGER;  s: S64;  y: INTEGER END;

CONST
  cs64 = S64 {63};
  cs64b = S64 {0, 31, 32, 63};
  cs128 = S128 {0, 63, 64, 127};
  cbools = Bools {TRUE, ..};
  cnibs = Nibs {16_F, 16_1, 16_2, 16_3, 16_4, 16_5, 16_6, 16_F,
                16_8, 16_9, 16_A, 16_B, 16_C, 16_D, 16_E, 16_F};
  cwords = Words {16_1, Top, 16_2};
  cmixed = Mixed {x := 16_1234, s := S64 {63}, y := 16_5678};

VAR
  top: Word.T := Top;
  allOnes: Word.T := Word.Not (0);
  hi: Word.T := Word.Or (Top, 16_5A);
  ltop := Long.LeftShift (1L, 63);
  lhi := Long.Or (Long.LeftShift (1L, 63), 16_A5L);
  lmin := FIRST (LONGINT);
  llit := 16_8000000000000001L;
  s64 := cs64;
  s64b := cs64b;
  s128 := cs128;
  bools := cbools;
  nibs := cnibs;
  words := cwords;
  mixed := cmixed;

PROCEDURE Set64 (what: TEXT;  READONLY got, want: S64) =
  BEGIN
    FOR i := 0 TO 63 DO
      Chk (what & " " & Fmt.Int (i), ORD (i IN got), ORD (i IN want));
    END;
  END Set64;

PROCEDURE Set128 (what: TEXT;  READONLY got, want: S128) =
  BEGIN
    FOR i := 0 TO 127 DO
      Chk (what & " " & Fmt.Int (i), ORD (i IN got), ORD (i IN want));
    END;
  END Set128;

PROCEDURE Aggregates (what: TEXT;
                      READONLY a: S64;  READONLY b: S64;  READONLY c: S128;
                      READONLY d: Bools;  READONLY e: Nibs;
                      READONLY f: Words;  READONLY g: Mixed) =
  CONST Nib = ARRAY [0 .. 15] OF INTEGER
                {15, 1, 2, 3, 4, 5, 6, 15, 8, 9, 10, 11, 12, 13, 14, 15};
  BEGIN
    Set64 (what & " SET {63}", a, S64 {63});
    Set64 (what & " SET {0, 31, 32, 63}", b, S64 {0, 31, 32, 63});
    Set128 (what & " SET {0, 63, 64, 127}", c, S128 {0, 63, 64, 127});
    FOR i := FIRST (d) TO LAST (d) DO
      Chk (what & " BOOLEAN " & Fmt.Int (i), ORD (d[i]), 1);
    END;
    FOR i := FIRST (e) TO LAST (e) DO
      Chk (what & " nibble " & Fmt.Int (i), e[i], Nib[i]);
    END;
    Chk (what & " Word.T 0", f[0], 1);
    Chk (what & " Word.T 1", f[1], Word.LeftShift (1, W - 1));
    Chk (what & " Word.T 2", f[2], 2);
    Chk (what & " record x", g.x, 16_1234);
    Set64 (what & " record s", g.s, S64 {63});
    Chk (what & " record y", g.y, 16_5678);
  END Aggregates;

PROCEDURE Locals () =
  VAR
    a := cs64;  b := cs64b;  c := cs128;  d := cbools;  e := cnibs;
    f := cwords;  g := cmixed;
  BEGIN
    Aggregates ("local", a, b, c, d, e, f, g);
  END Locals;

PROCEDURE Scalars () =
  VAR one := 1;  lone := 1L;
  BEGIN
    Chk ("Word.T top bit", top, Word.LeftShift (one, W - 1));
    Chk ("Word.T all ones", allOnes, Word.Not (one - one));
    Chk ("Word.T top bit and 16_5A", hi, Word.Or (Word.LeftShift (one, W - 1), 16_5A));
    LChk ("LONGINT top bit", ltop, Long.LeftShift (lone, 63));
    LChk ("LONGINT top bit and 16_A5", lhi, Long.Or (Long.LeftShift (lone, 63), 16_A5L));
    LChk ("FIRST (LONGINT)", lmin, Long.LeftShift (lone, 63));
    LChk ("16_8000000000000001L", llit, Long.Or (Long.LeftShift (lone, 63), lone));
  END Scalars;

BEGIN
  Scalars ();
  Aggregates ("global", s64, s64b, s128, bools, nibs, words, mixed);
  Locals ();
  Wide.Run ();
  IF Check.bad = 0
    THEN IO.Put ("ok\n");
    ELSE IO.Put (Fmt.Int (Check.bad) & " bad\n");
  END;
END Main.
