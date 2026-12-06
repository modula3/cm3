(* Word.Extract, Word.Insert, Long.Extract and Long.Insert with constant
   bit positions that pass the end of the word: the compiler warns at
   each call, naming the interface.  The calls would fail at run time,
   so they are never executed. *)

MODULE Main;

IMPORT IO, Long, Word;

CONST
  W = BITSIZE (Word.T);
  L = BITSIZE (Long.T);

VAR
  x: Word.T := 5;
  y: Long.T := 5L;
  never := FALSE;

BEGIN
  IF never THEN
    EVAL Word.Extract (x, W - 4, 8);
    x := Word.Insert (x, 1, W - 4, 8);
    EVAL Long.Extract (y, L - 4, 8);
    y := Long.Insert (y, 1L, L - 4, 8);
  END;
  IO.Put ("OK\n");
END Main.
