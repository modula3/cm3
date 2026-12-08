(* ADDRESS arithmetic is modulo the word: an address near the top of the
   address space plus a small offset is a small address.  Written as a
   pointer sum in C, "hi + 32 < hi" is FALSE to gcc, which takes a pointer
   sum not to wrap. *)
UNSAFE MODULE Main;
IMPORT IO;

VAR
  hi := LOOPHOLE (-16, ADDRESS);
  lo := LOOPHOLE (16, ADDRESS);
  n  := 32;

PROCEDURE Y (v: BOOLEAN) =
  BEGIN
    IF v THEN IO.Put ("T") ELSE IO.Put ("F") END;
  END Y;

PROCEDURE Stepped () =
  VAR a := hi;  b := lo;
  BEGIN
    INC (a, 32);  Y (a < hi);
    DEC (b, n);   Y (b > lo);
    INC (a, n);   Y (a > lo);
    DEC (a, 64);  Y (a = hi);
  END Stepped;

BEGIN
  Y (hi + 32 < hi);  Y (lo - 32 > lo);  Y (hi + n < hi);  Y (lo - n > lo);
  IO.Put (" ");
  Y (hi + 8 > hi);  Y (lo - 8 < lo);  Y (lo + n > lo);  Y (hi - n < hi);
  IO.Put (" ");
  Y (LOOPHOLE (hi + 32, INTEGER) = 16);  Y (LOOPHOLE (lo - n, INTEGER) = -16);
  Y (hi + 32 = lo);  Y ((hi + n) - lo = 0);
  IO.Put (" ");
  Stepped ();
  IO.Put ("\n");
END Main.
