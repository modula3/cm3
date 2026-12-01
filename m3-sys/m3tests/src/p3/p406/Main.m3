(* SUBARRAY of an array of elements that are not whole bytes (BITS 4 FOR
   [0 .. 15], BITS 1 FOR BOOLEAN).  The subarray is an open array, whose
   dope holds the address of a byte, so its first element has to be at
   one: four-bit elements from an even index, one-bit elements from a
   multiple of eight.  A start that is a constant and is not at a byte is
   a compile-time error (e046); one that is not a constant is checked
   when the program runs.

   The CG walk compiled only the constant starts, and failed an assertion
   on any other; MSIR refused them all. *)
MODULE Main;
IMPORT IO, Fmt, RuntimeError;

TYPE
  Nib = BITS 4 FOR [0 .. 15];
  Bit = BITS 1 FOR BOOLEAN;

VAR
  a, b: ARRAY [0 .. 7] OF Nib;
  bits: ARRAY [0 .. 31] OF Bit;
  r := NEW (REF ARRAY OF Nib, 8);
  two := 2;  three := 3;  eight := 8;

PROCEDURE Fold (READONLY x: ARRAY OF Nib): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (x) DO s := s * 16 + x[i] END;
    RETURN s;
  END Fold;

PROCEDURE FoldBits (READONLY x: ARRAY OF Bit): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (x) DO s := s * 2 + ORD (x[i]) END;
    RETURN s;
  END FoldBits;

PROCEDURE Poke (VAR x: ARRAY OF Nib) =
  BEGIN
    x[LAST (x)] := 15;
  END Poke;

PROCEDURE H (t: TEXT;  v: INTEGER) =
  BEGIN
    IO.Put (t & " " & Fmt.Unsigned (v) & "\n");
  END H;

BEGIN
  FOR i := 0 TO 7 DO a[i] := i + 1;  r[i] := i + 1;  b[i] := 0 END;
  FOR i := 0 TO 31 DO bits[i] := i MOD 3 = 0 END;

  H ("constant start 0", Fold (SUBARRAY (a, 0, 4)));
  H ("constant start 2", Fold (SUBARRAY (a, 2, 4)));
  H ("variable start", Fold (SUBARRAY (a, two, 4)));
  H ("variable start and length", Fold (SUBARRAY (a, two + two, three)));
  H ("of an open array", Fold (SUBARRAY (r^, two, 4)));
  H ("of a subarray", Fold (SUBARRAY (SUBARRAY (a, two, 6), two, three)));
  H ("bits, constant", FoldBits (SUBARRAY (bits, 8, 8)));
  H ("bits, variable", FoldBits (SUBARRAY (bits, eight + eight, 12)));

  SUBARRAY (b, 0, 4) := SUBARRAY (a, 4, 4);
  H ("assigned", Fold (b));
  SUBARRAY (b, two + two, two) := SUBARRAY (a, two, two);
  H ("assigned, variable", Fold (b));

  Poke (SUBARRAY (a, two, two));
  H ("by VAR", Fold (a));

  TRY
    H ("an odd start", Fold (SUBARRAY (a, three, 2)));
  EXCEPT RuntimeError.E =>
    IO.Put ("an odd start: not at a byte\n");
  END;
  TRY
    H ("bits from 12", FoldBits (SUBARRAY (bits, eight + two + two, 4)));
  EXCEPT RuntimeError.E =>
    IO.Put ("bits from 12: not at a byte\n");
  END;
END Main.
