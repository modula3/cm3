(* Math.cabs, the absolute value of a complex number, takes a record by
   value.  On Windows it was declared <*EXTERNAL "_cabs"*>, and a unit
   that called it did not compile with Visual C++ under the C back end.
   Nothing in the tree calls it, so nothing showed.  (Klaus Preschern.) *)
MODULE Main;
IMPORT Math, IO, Fmt;

VAR
  z := Math.Complex {3.0d0, 4.0d0};
  n := 0.0d0;

BEGIN
  IO.Put (Fmt.LongReal (Math.cabs (z)) & "\n");
  z.x := 5.0d0 + n;  z.y := -12.0d0;
  IO.Put (Fmt.LongReal (Math.cabs (z)) & "\n");
  IO.Put (Fmt.LongReal (Math.cabs (Math.Complex {n, n})) & "\n");
  IO.Put (Fmt.LongReal (Math.hypot (8.0d0, 15.0d0 + n)) & "\n");
END Main.
