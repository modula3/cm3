(* SUBARRAY of an array of elements that are not whole bytes has to start
   at a whole byte: the subarray is an open array, and its dope holds the
   address of a byte.  A constant start that is not at one is refused
   here; p406 has the starts that are, and those checked when the program
   runs. *)
MODULE Main;

TYPE
  Nib = BITS 4 FOR [0 .. 15];
  Bit = BITS 1 FOR BOOLEAN;

VAR
  a: ARRAY [0 .. 7] OF Nib;
  bits: ARRAY [0 .. 31] OF Bit;
  r := NEW (REF ARRAY OF Nib, 8);

PROCEDURE P (<*UNUSED*> READONLY x: ARRAY OF Nib) = BEGIN END P;
PROCEDURE Q (<*UNUSED*> READONLY x: ARRAY OF Bit) = BEGIN END Q;

BEGIN
  P (SUBARRAY (a, 3, 2));
  P (SUBARRAY (r^, 1, 4));
  Q (SUBARRAY (bits, 12, 4));
  SUBARRAY (a, 1, 2) := SUBARRAY (a, 4, 2);

  (* legal *)
  P (SUBARRAY (a, 2, 2));  P (SUBARRAY (r^, 0, 3));  Q (SUBARRAY (bits, 16, 3));
END Main.
