(* Copyright (C) 2026, the CM3 contributors. *)
(* All rights reserved.                       *)
(* See the file COPYRIGHT for a full description. *)

(* Copies of values whose size is not a multiple of 4 bytes.  An x86 back
   end that copies them a byte at a time must move each byte through a
   register with a byte form (EAX, EBX, ECX or EDX): through ESI or EDI the
   instruction's encoding names DH or BH, so the wrong byte is stored.  The
   copies follow stores that leave values cached in EAX..EDX, so that a
   register allocator preferring free, uncached registers picks ESI or
   EDI. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  R3 = ARRAY [0 .. 2] OF CHAR;
  R5 = ARRAY [0 .. 4] OF CHAR;
  R6 = ARRAY [0 .. 5] OF CHAR;
  R7 = ARRAY [0 .. 6] OF CHAR;
  Rec = RECORD a: R6;  b: R3;  c: R7;  d: R5 END;

VAR
  w, x, y, z: INTEGER;
  bad := 0;

PROCEDURE Busy (n: INTEGER) =
  BEGIN
    w := n;  x := n + 1;  y := n + 2;  z := n + 3;
  END Busy;

PROCEDURE C3 (VAR d: R3;  READONLY s: R3) = BEGIN Busy (3); d := s END C3;
PROCEDURE C5 (VAR d: R5;  READONLY s: R5) = BEGIN Busy (5); d := s END C5;
PROCEDURE C6 (VAR d: R6;  READONLY s: R6) = BEGIN Busy (6); d := s END C6;
PROCEDURE C7 (VAR d: R7;  READONLY s: R7) = BEGIN Busy (7); d := s END C7;

PROCEDURE Check (READONLY got, want: ARRAY OF CHAR;  what: TEXT) =
  VAR g := "";
  BEGIN
    FOR i := FIRST (got) TO LAST (got) DO g := g & Fmt.Char (got[i]) END;
    FOR i := FIRST (got) TO LAST (got) DO
      IF got[i] # want[i] THEN
        IO.Put ("FAILED " & what & ": " & g & "\n");  INC (bad);  RETURN;
      END;
    END;
  END Check;

VAR
  s3 := R3 {'a', 'b', 'c'};
  s5 := R5 {'a', 'b', 'c', 'd', 'e'};
  s6 := R6 {'a', 'b', 'c', 'd', 'e', 'f'};
  s7 := R7 {'a', 'b', 'c', 'd', 'e', 'f', 'g'};
  d3: R3;  d5: R5;  d6: R6;  d7: R7;
  arr: ARRAY [0 .. 3] OF R6;
  src, dst: Rec;
  i, j: INTEGER;

BEGIN
  C3 (d3, s3);  Check (d3, s3, "3 bytes");
  C5 (d5, s5);  Check (d5, s5, "5 bytes");
  C6 (d6, s6);  Check (d6, s6, "6 bytes");
  C7 (d7, s7);  Check (d7, s7, "7 bytes");

  i := 1;  j := 2;
  FOR k := FIRST (arr) TO LAST (arr) DO arr[k] := R6 {'-', ..} END;
  arr[i] := s6;
  Busy (i + j);  arr[j] := arr[i];
  Check (arr[j], s6, "array element");

  src := Rec {s6, s3, s7, s5};
  Busy (j);  dst := src;
  Check (dst.a, s6, "record field a");  Check (dst.b, s3, "record field b");
  Check (dst.c, s7, "record field c");  Check (dst.d, s5, "record field d");
  Busy (i);  dst.c := src.c;  dst.b := src.b;
  Check (dst.c, s7, "field copy c");  Check (dst.b, s3, "field copy b");

  IF bad = 0 THEN IO.Put ("OK\n") END;
END Main.
