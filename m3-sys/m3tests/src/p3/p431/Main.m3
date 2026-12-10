(* Record layout against C (p431).  A record whose fields all have C
   counterparts (Ctypes integers, REAL, LONGREAL, addresses, procedures,
   BOOLEAN, CHAR, and records or fixed arrays of these) has the size, alignment and
   field offsets of the corresponding C struct on every target
   (docs/help/cm3/pragmas.html, "Records shared with C").  XL.c reports
   the C compiler's layout of seventeen structs; this compares Modula-3's.
   The output does not depend on the target: one "ok" line per struct,
   or the two layouts where they differ. *)

UNSAFE MODULE Main;
IMPORT XL, IO, Fmt, Ctypes;
FROM Ctypes IMPORT char, short, int, long, long_long, float, double,
                   unsigned_char, unsigned_short, unsigned_int,
                   unsigned_long_long;

TYPE
  S1  = RECORD c: char;  d: double END;
  S2  = RECORD c: char;  l: long_long END;
  S3  = RECORD a: char;  b: short;  c: int;  d: char END;
  S4  = RECORD f: float;  d: double;  c: char END;
  S5  = RECORD p: ADDRESS;  c: char END;
  S6  = RECORD a: ARRAY [0..2] OF char;  i: int END;
  S7  = RECORD s: short;  inner: S1;  c: char END;
  S8  = RECORD x, y, z: float END;
  S9  = RECORD l: long;  c: char END;
  S10 = RECORD f: PROCEDURE (i: int): int;  c: char END;
  S11 = RECORD b: ARRAY [0..4] OF unsigned_char END;
  S12 = RECORD d: double;  i: int END;
  S13 = RECORD c: char;  f: float END;
  S14 = RECORD a: unsigned_char;  b: unsigned_long_long;  c: unsigned_short;
               d: unsigned_int END;
  S15 = RECORD pts: ARRAY [0..1] OF S8;  c: char END;
  S16 = RECORD s: short;  c: char END;
  S17 = RECORD c: char;  b: BOOLEAN;  x: CHAR;  i: int;  e: BOOLEAN END;  (* bool, unsigned char *)

VAR failures := 0;

PROCEDURE Check (which: INTEGER;  size, align: INTEGER;
                 READONLY off: ARRAY OF INTEGER) =
  VAR c: XL.Info;  ok: BOOLEAN;  coff: ARRAY [0..7] OF INTEGER;
  BEGIN
    XL.info (which, c);
    FOR i := 0 TO LAST (coff) DO coff[i] := c.off[i] END;
    ok := c.size = size AND c.align = align AND c.n = NUMBER (off);
    FOR i := 0 TO MIN (c.n, NUMBER (off)) - 1 DO
      ok := ok AND c.off[i] = off[i];
    END;
    IF ok THEN
      IO.Put ("S" & Fmt.Int (which) & " ok\n");
    ELSE
      INC (failures);
      IO.Put ("S" & Fmt.Int (which) & " differs:  C " & Layout (c.size, c.align, SUBARRAY (coff, 0, c.n))
              & "  Modula-3 " & Layout (size, align, off) & "\n");
    END;
  END Check;

PROCEDURE Layout (size, align: INTEGER;  READONLY off: ARRAY OF INTEGER): TEXT =
  VAR t := "size " & Fmt.Int (size) & " align " & Fmt.Int (align) & " offsets";
  BEGIN
    FOR i := FIRST (off) TO LAST (off) DO t := t & " " & Fmt.Int (off[i]) END;
    RETURN t;
  END Layout;

(* The offset of field "f" of record "r", as ADR (r.f) - ADR (r). *)

VAR
  r1: S1;  r2: S2;  r3: S3;  r4: S4;  r5: S5;  r6: S6;  r7: S7;  r8: S8;
  r9: S9;  r10: S10;  r11: S11;  r12: S12;  r13: S13;  r14: S14;  r15: S15;
  r16: S16;  r17: S17;
  (* A type's alignment is the offset of a field of that type after a char,
     as XL.c's ALIGN measures it. *)
  a1: RECORD c: char;  t: S1 END;    a2: RECORD c: char;  t: S2 END;
  a3: RECORD c: char;  t: S3 END;    a4: RECORD c: char;  t: S4 END;
  a5: RECORD c: char;  t: S5 END;    a6: RECORD c: char;  t: S6 END;
  a7: RECORD c: char;  t: S7 END;    a8: RECORD c: char;  t: S8 END;
  a9: RECORD c: char;  t: S9 END;    a10: RECORD c: char;  t: S10 END;
  a11: RECORD c: char;  t: S11 END;  a12: RECORD c: char;  t: S12 END;
  a13: RECORD c: char;  t: S13 END;  a14: RECORD c: char;  t: S14 END;
  a15: RECORD c: char;  t: S15 END;  a16: RECORD c: char;  t: S16 END;
  a17: RECORD c: char;  t: S17 END;

BEGIN
  Check (1, BYTESIZE (S1), ADR (a1.t) - ADR (a1),
         ARRAY OF INTEGER {ADR (r1.c) - ADR (r1), ADR (r1.d) - ADR (r1)});
  Check (2, BYTESIZE (S2), ADR (a2.t) - ADR (a2),
         ARRAY OF INTEGER {ADR (r2.c) - ADR (r2), ADR (r2.l) - ADR (r2)});
  Check (3, BYTESIZE (S3), ADR (a3.t) - ADR (a3),
         ARRAY OF INTEGER {ADR (r3.a) - ADR (r3), ADR (r3.b) - ADR (r3),
                           ADR (r3.c) - ADR (r3), ADR (r3.d) - ADR (r3)});
  Check (4, BYTESIZE (S4), ADR (a4.t) - ADR (a4),
         ARRAY OF INTEGER {ADR (r4.f) - ADR (r4), ADR (r4.d) - ADR (r4),
                           ADR (r4.c) - ADR (r4)});
  Check (5, BYTESIZE (S5), ADR (a5.t) - ADR (a5),
         ARRAY OF INTEGER {ADR (r5.p) - ADR (r5), ADR (r5.c) - ADR (r5)});
  Check (6, BYTESIZE (S6), ADR (a6.t) - ADR (a6),
         ARRAY OF INTEGER {ADR (r6.a) - ADR (r6), ADR (r6.i) - ADR (r6)});
  Check (7, BYTESIZE (S7), ADR (a7.t) - ADR (a7),
         ARRAY OF INTEGER {ADR (r7.s) - ADR (r7), ADR (r7.inner) - ADR (r7),
                           ADR (r7.c) - ADR (r7)});
  Check (8, BYTESIZE (S8), ADR (a8.t) - ADR (a8),
         ARRAY OF INTEGER {ADR (r8.x) - ADR (r8), ADR (r8.y) - ADR (r8),
                           ADR (r8.z) - ADR (r8)});
  Check (9, BYTESIZE (S9), ADR (a9.t) - ADR (a9),
         ARRAY OF INTEGER {ADR (r9.l) - ADR (r9), ADR (r9.c) - ADR (r9)});
  Check (10, BYTESIZE (S10), ADR (a10.t) - ADR (a10),
         ARRAY OF INTEGER {ADR (r10.f) - ADR (r10), ADR (r10.c) - ADR (r10)});
  Check (11, BYTESIZE (S11), ADR (a11.t) - ADR (a11),
         ARRAY OF INTEGER {ADR (r11.b) - ADR (r11)});
  Check (12, BYTESIZE (S12), ADR (a12.t) - ADR (a12),
         ARRAY OF INTEGER {ADR (r12.d) - ADR (r12), ADR (r12.i) - ADR (r12)});
  Check (13, BYTESIZE (S13), ADR (a13.t) - ADR (a13),
         ARRAY OF INTEGER {ADR (r13.c) - ADR (r13), ADR (r13.f) - ADR (r13)});
  Check (14, BYTESIZE (S14), ADR (a14.t) - ADR (a14),
         ARRAY OF INTEGER {ADR (r14.a) - ADR (r14), ADR (r14.b) - ADR (r14),
                           ADR (r14.c) - ADR (r14), ADR (r14.d) - ADR (r14)});
  Check (15, BYTESIZE (S15), ADR (a15.t) - ADR (a15),
         ARRAY OF INTEGER {ADR (r15.pts) - ADR (r15), ADR (r15.c) - ADR (r15)});
  Check (16, BYTESIZE (S16), ADR (a16.t) - ADR (a16),
         ARRAY OF INTEGER {ADR (r16.s) - ADR (r16), ADR (r16.c) - ADR (r16)});
  Check (17, BYTESIZE (S17), ADR (a17.t) - ADR (a17),
         ARRAY OF INTEGER {ADR (r17.c) - ADR (r17), ADR (r17.b) - ADR (r17),
                           ADR (r17.x) - ADR (r17), ADR (r17.i) - ADR (r17),
                           ADR (r17.e) - ADR (r17)});
  IF failures = 0 THEN IO.Put ("all 17 match\n") END;
END Main.
