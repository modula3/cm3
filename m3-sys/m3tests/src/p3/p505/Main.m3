(* Word.Plus, Minus and Times, and Long's, are modulo 2^Word.Size (Word.i3),
   also in optimized code.

   The LLVM back end built them as "add nuw" and so on, which say that the
   unsigned result does not wrap.  So LLVM's optimizer took 0 - i to be 0, and
   a + b < a, the usual test for a carry, to be FALSE.

   The operands come from the command line, so that nothing folds them. *)

MODULE Main;
IMPORT Long, Params, Word;
FROM Test IMPORT check, checkI, checkN, done;

PROCEDURE Negate (i: INTEGER): INTEGER =
  BEGIN RETURN Word.Minus (0, i) END Negate;

PROCEDURE NegateL (i: LONGINT): LONGINT =
  BEGIN RETURN Long.Minus (0L, i) END NegateL;

PROCEDURE Carry (a, b: Word.T): BOOLEAN =
  BEGIN RETURN Word.LT (Word.Plus (a, b), a) END Carry;

PROCEDURE CarryL (a, b: Long.T): BOOLEAN =
  BEGIN RETURN Long.LT (Long.Plus (a, b), a) END CarryL;

PROCEDURE Borrow (a, b: Word.T): BOOLEAN =
  BEGIN RETURN Word.GT (Word.Minus (a, b), a) END Borrow;

PROCEDURE BorrowL (a, b: Long.T): BOOLEAN =
  BEGIN RETURN Long.GT (Long.Minus (a, b), a) END BorrowL;

PROCEDURE TimesDivide (a, b: Word.T): Word.T =
  (* a, only if the product does not wrap *)
  BEGIN RETURN Word.Divide (Word.Times (a, b), b) END TimesDivide;

PROCEDURE TimesDivideL (a, b: Long.T): Long.T =
  BEGIN RETURN Long.Divide (Long.Times (a, b), b) END TimesDivideL;

VAR
  one  := Params.Count;             (* 1: the program's name *)
  oneL := VAL (Params.Count, LONGINT);
BEGIN
  checkI (one, 1);
  checkI (Negate (one), -1);
  checkI (Negate (-one), 1);
  checkN (NegateL (oneL), -1L);
  checkN (NegateL (-oneL), 1L);

  check (Carry (-one, one));
  check (NOT Carry (one, one));
  check (CarryL (-oneL, oneL));
  check (NOT CarryL (oneL, oneL));

  check (Borrow (0, one));
  check (NOT Borrow (one, one));
  check (BorrowL (0L, oneL));
  check (NOT BorrowL (oneL, oneL));

  (* 2^(Word.Size-1) * 2 wraps to 0 *)
  checkI (TimesDivide (FIRST (INTEGER), one + one), 0);
  checkN (TimesDivideL (FIRST (LONGINT), oneL + oneL), 0L);
  done ();
END Main.
