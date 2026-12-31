(* The result of an operation, used directly as the operand of a
   conversion or another operation, is the whole operation's.  The C back
   end wrote LOOPHOLE (Long.RightShift (a, b), INTEGER) as
   (INT64)((UINT64)(a))>>b: the cast bound to the shift's left operand,
   and the shift became arithmetic.  Through a variable it was right.
   (Peter McKinna, #1521.)  Only constants of 32 bits and shifts that
   keep the result in range are used, so the output is the same on
   32-bit targets. *)
MODULE Main;
IMPORT IO, Fmt, Long, Word;

VAR
  l: Long.T;
  a := -4213236346435261589L;
  b := 60;
  w: Word.T := -16;
  k := 28;

BEGIN
  l := Long.RightShift (a, b);
  IO.Put (Fmt.Int (VAL (l, INTEGER)) & "\n");
  IO.Put (Fmt.Int (VAL (Long.RightShift (a, b), INTEGER)) & "\n");
  IO.Put (Fmt.Int (VAL (Long.Shift (a, -b), INTEGER)) & "\n");
  IO.Put (Fmt.Int (Word.RightShift (w, k) MOD 16) & "\n");
  IO.Put (Fmt.Int (VAL (Long.And (Long.RightShift (a, b), 16_FL), INTEGER)) & "\n");
END Main.
