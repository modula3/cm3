(* For floating-point x and y, x MOD y is x - y * FLOOR (x / y) (report,
   2.6.10).  The compiler took the floor by converting the quotient to an
   INTEGER and back, so a quotient too large for one gave nonsense:
   1.0d30 MOD 7.0d0 was 9.999999999354364d29.

   The operands here are such that every operation of the formula is exact,
   or the check allows for rounding. *)
MODULE Main;
IMPORT RealMod, LongrealMod, ExtendedMod;

BEGIN
  RealMod.Test ("REAL", 24);
  LongrealMod.Test ("LONGREAL", 53);
  ExtendedMod.Test ("EXTENDED", 113);
END Main.
