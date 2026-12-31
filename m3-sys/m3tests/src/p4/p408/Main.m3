(* x # y is NOT (x = y).  A NaN equals nothing, itself included, so x # y
   is TRUE when either is a NaN, and x # x is the test for one.  The LLVM
   back ends compared with "ordered and not equal", which is FALSE for a
   NaN: nan # nan was FALSE, and so was nan = nan. *)
MODULE Main;
IMPORT IO, Fmt;

VAR
  z := 0.0d0;  zr := 0.0;  ze := 0.0x0;
  one := 1.0d0;
  nan: LONGREAL;  nanr: REAL;  nane: EXTENDED;

PROCEDURE B (v: BOOLEAN) =
  BEGIN
    IO.Put (Fmt.Bool (v) & " ");
  END B;

PROCEDURE Branch (v: BOOLEAN) =
  BEGIN
    IF v THEN IO.Put ("yes ") ELSE IO.Put ("no ") END;
  END Branch;

BEGIN
  nan := z / z;  nanr := zr / zr;  nane := ze / ze;

  IO.Put ("#:  ");
  B (nan # nan);  B (nan # one);  B (one # nan);  B (nanr # nanr);
  B (nane # nane);  B (one # one);  B (one # z);
  IO.Put ("\n");

  IO.Put ("=:  ");
  B (nan = nan);  B (nan = one);  B (one = nan);  B (nanr = nanr);
  B (nane = nane);  B (one = one);  B (one = z);
  IO.Put ("\n");

  IO.Put ("IF: ");
  IF nan # nan THEN Branch (TRUE) ELSE Branch (FALSE) END;
  IF nan = nan THEN Branch (TRUE) ELSE Branch (FALSE) END;
  IF NOT (nan = nan) THEN Branch (TRUE) ELSE Branch (FALSE) END;
  IF nanr # nanr THEN Branch (TRUE) ELSE Branch (FALSE) END;
  IF one # one THEN Branch (TRUE) ELSE Branch (FALSE) END;
  IO.Put ("\n");

  IO.Put ("<:  ");
  B (nan < one);  B (one < nan);  B (nan <= nan);  B (nan >= one);  B (nan > nan);
  IO.Put ("\n");
END Main.
