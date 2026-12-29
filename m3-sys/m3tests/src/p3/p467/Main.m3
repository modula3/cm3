(* A NaN is not less than, equal to or greater than anything, so x < y,
   x <= y, x > y and x >= y are all FALSE when x or y is a NaN.  To branch
   when a comparison is FALSE the compiler branched on the opposite one,
   x >= y for x < y, which a NaN makes FALSE as well: IF x < y THEN took
   the branch, though the value of x < y was FALSE.

   Checked here, for the three floating-point types: the four orderings,
   of a NaN and of ordinary numbers, as values and as the conditions of IF,
   ELSIF, WHILE, REPEAT, IF THEN EXIT and ASSERT, plain and under NOT, AND
   and OR.  (p408 is the same for = and #.) *)
MODULE Main;
IMPORT RealOrders, LongrealOrders, ExtendedOrders;
FROM Help IMPORT Done;

CONST
  None = "";  Less = "< <= ";  Equal = "<= >= ";  Greater = "> >= ";

VAR
  r0 := 0.0;    r1 := 1.0;    r2 := 2.0;    rn: REAL;
  l0 := 0.0d0;  l1 := 1.0d0;  l2 := 2.0d0;  ln: LONGREAL;
  e0 := 0.0x0;  e1 := 1.0x0;  e2 := 2.0x0;  en: EXTENDED;

BEGIN
  rn := r0 / r0;  ln := l0 / l0;  en := e0 / e0;

  RealOrders.Test ("REAL", r1, r2, Less);
  RealOrders.Test ("REAL", r1, r1, Equal);
  RealOrders.Test ("REAL", r2, r1, Greater);
  RealOrders.TestOne ("REAL", r0, Less);
  RealOrders.TestOne ("REAL", r1, Equal);
  RealOrders.TestOne ("REAL", r2, Greater);
  Done ("REAL, numbers");
  RealOrders.Test ("REAL NaN, 1", rn, r1, None);
  RealOrders.Test ("REAL 1, NaN", r1, rn, None);
  RealOrders.Test ("REAL NaN, NaN", rn, rn, None);
  RealOrders.TestOne ("REAL NaN", rn, None);
  Done ("REAL, NaN");

  LongrealOrders.Test ("LONGREAL", l1, l2, Less);
  LongrealOrders.Test ("LONGREAL", l1, l1, Equal);
  LongrealOrders.Test ("LONGREAL", l2, l1, Greater);
  LongrealOrders.TestOne ("LONGREAL", l0, Less);
  LongrealOrders.TestOne ("LONGREAL", l1, Equal);
  LongrealOrders.TestOne ("LONGREAL", l2, Greater);
  Done ("LONGREAL, numbers");
  LongrealOrders.Test ("LONGREAL NaN, 1", ln, l1, None);
  LongrealOrders.Test ("LONGREAL 1, NaN", l1, ln, None);
  LongrealOrders.Test ("LONGREAL NaN, NaN", ln, ln, None);
  LongrealOrders.TestOne ("LONGREAL NaN", ln, None);
  Done ("LONGREAL, NaN");

  ExtendedOrders.Test ("EXTENDED", e1, e2, Less);
  ExtendedOrders.Test ("EXTENDED", e1, e1, Equal);
  ExtendedOrders.Test ("EXTENDED", e2, e1, Greater);
  ExtendedOrders.TestOne ("EXTENDED", e0, Less);
  ExtendedOrders.TestOne ("EXTENDED", e1, Equal);
  ExtendedOrders.TestOne ("EXTENDED", e2, Greater);
  Done ("EXTENDED, numbers");
  ExtendedOrders.Test ("EXTENDED NaN, 1", en, e1, None);
  ExtendedOrders.Test ("EXTENDED 1, NaN", e1, en, None);
  ExtendedOrders.Test ("EXTENDED NaN, NaN", en, en, None);
  ExtendedOrders.TestOne ("EXTENDED NaN", en, None);
  Done ("EXTENDED, NaN");
END Main.
