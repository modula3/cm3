(* NUMBER and LAST of an array constructor of an open array type.  Such a
   constructor's length is known, so it is represented as a fixed array,
   with no dope; NUMBER and LAST read a dope all the same, and returned
   one of the elements. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  V = ARRAY OF INTEGER;
  M = ARRAY OF V;
  Pair = ARRAY [0..1] OF INTEGER;

CONST
  C = V {10, 20, 30, 40};

VAR
  x := 5;
  r := NEW (REF V, 7);
  calls := 0;

PROCEDURE F (): INTEGER = BEGIN INC (calls);  RETURN 100 END F;

PROCEDURE P (name: TEXT;  n: INTEGER) =
  BEGIN
    IO.Put (name & " = " & Fmt.Int (n) & "\n");
  END P;

PROCEDURE Len (READONLY a: V): INTEGER = BEGIN RETURN NUMBER (a) END Len;

BEGIN
  P ("NUMBER {x, x+1, x+2}", NUMBER (V {x, x + 1, x + 2}));
  P ("LAST {x, x+1, x+2}", LAST (V {x, x + 1, x + 2}));
  P ("FIRST {x, x+1, x+2}", FIRST (V {x, x + 1, x + 2}));
  P ("NUMBER {x}", NUMBER (V {x}));
  P ("LAST {x}", LAST (V {x}));
  P ("NUMBER {9, x, 9, x, 9}", NUMBER (V {9, x, 9, x, 9}));
  P ("NUMBER of pairs", NUMBER (ARRAY OF Pair {Pair {x, 1}, Pair {2, x}, Pair {x, x}}));
  P ("LAST of pairs", LAST (ARRAY OF Pair {Pair {x, 1}, Pair {2, x}, Pair {x, x}}));
  P ("NUMBER of rows", NUMBER (M {V {x, 1}, V {2, x}, V {x, x}}));
  P ("LAST of rows", LAST (M {V {x, 1}, V {2, x}, V {x, x}}));
  P ("NUMBER C", NUMBER (C));
  P ("LAST C", LAST (C));
  P ("NUMBER r^", NUMBER (r^));
  P ("LAST r^", LAST (r^));
  P ("as an argument", Len (V {x, x + 1, x + 2}));
  P ("NUMBER {F (), F ()}", NUMBER (V {F (), F ()}));
END Main.
