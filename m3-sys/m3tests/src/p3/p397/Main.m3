(* Arrays of no elements, of elements larger than a word: a variable, a
   field, a formal and a comparison.  M3C declared the array as a struct of
   an array of none of its element type.  clang refuses such a struct (it
   has no size in C and one byte in C++), and after #1497 so did the check
   that a struct is as large as M3C takes its type to be, for every C
   compiler: M3C takes a type of no size to be a word. *)
MODULE Main;
IMPORT IO, Fmt;

TYPE
  R  = RECORD c: CHAR;  i: INTEGER;  j: INTEGER END;
  Z  = ARRAY [1 .. 0] OF R;
  ZC = ARRAY [1 .. 0] OF CHAR;
  H  = RECORD before: INTEGER;  z: Z;  zc: ZC;  after: INTEGER END;

VAR a, b: Z;  h, k: H;

PROCEDURE N (READONLY x: Z;  y: Z;  READONLY o: ARRAY OF R): INTEGER =
  BEGIN
    RETURN NUMBER (x) + NUMBER (y) + NUMBER (o);
  END N;

BEGIN
  h.before := 1;  h.after := 2;  k := h;  k.z := a;
  IO.Put (Fmt.Bool (a = b) & " " & Fmt.Bool (a # b) & " " & Fmt.Bool (h = k)
          & " " & Fmt.Int (N (a, b, a)) & " " & Fmt.Int (NUMBER (h.z) + NUMBER (h.zc))
          & " " & Fmt.Int (k.before * 10 + k.after) & " " & Fmt.Int (BYTESIZE (Z)) & "\n");
END Main.
