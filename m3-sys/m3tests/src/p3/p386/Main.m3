(* Locals of record and array types that the C back end must declare at
   their full size: a record with a field packed into three bytes (BITS 24
   FOR CHAR, as RTPacking.IsLazy has), an array of elements twelve bits
   wide, and a record packed into more bits than it has.  M3C declared the
   first as a struct smaller than the record, and a store to the whole
   local ran past it; MSVC refused the C ("reference to variable exceeds
   its storage space") and other compilers did not.  M3C's own check on
   each struct's size now refuses it everywhere. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  Inner = RECORD F: BITS 24 FOR CHAR END;
  Outer = RECORD A: CHAR;  B: Inner END;
  Wide  = BITS 64 FOR RECORD a, b: CHAR END;
  Hold  = RECORD w: Wide;  n: INTEGER END;
  A12   = ARRAY [0 .. 1] OF BITS 12 FOR [0 .. 4095];
  E24   = RECORD x: BITS 8 FOR [0 .. 255];  e: BITS 24 FOR BOOLEAN END;

PROCEDURE P (k: INTEGER): INTEGER =
  VAR v: Outer;  w: Wide;  h: Hold;  a: A12;  e: E24;  v2: Outer;
  BEGIN
    v.A := 'a';  v.B.F := VAL (k, CHAR);
    w.a := 'x';  w.b := 'y';
    h.w := w;  h.n := k;
    a[0] := k * 10;  a[1] := k;
    e.x := k;  e.e := k > 3;
    v2 := v;
    RETURN ORD (v2.A) + ORD (v2.B.F) + ORD (h.w.a) + ORD (h.w.b) + h.n
           + a[0] + a[1] + e.x + ORD (e.e) * 1000;
  END P;

BEGIN
  IO.Put (Fmt.Int (P (7)) & " " & Fmt.Int (P (2)) & "\n");
END Main.
