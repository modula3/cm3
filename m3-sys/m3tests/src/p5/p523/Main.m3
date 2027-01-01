MODULE Main;

(* An open array constructor whose elements are rows of four bits, elements
   of an array and so not all at a byte's first bit. *)

IMPORT Test;

TYPE
  Bit = BITS 1 FOR BOOLEAN;
  Nib = BITS 4 FOR ARRAY [0..3] OF Bit;
  Two = BITS 4 FOR ARRAY [0..1] OF BITS 2 FOR [0..3];

VAR
  o: ARRAY [0..7] OF Nib;
  t: ARRAY [0..7] OF Two;
  i := 2;

PROCEDURE Bits (READONLY m: ARRAY OF ARRAY OF Bit): INTEGER =
  VAR n := 1;
  BEGIN
    FOR j := 0 TO LAST (m) DO
      FOR k := 0 TO 3 DO n := 2 * n + ORD (m[j, k]) END;
    END;
    RETURN n;
  END Bits;

PROCEDURE Twos (READONLY m: ARRAY OF ARRAY OF BITS 2 FOR [0..3]): INTEGER =
  VAR n := 1;
  BEGIN
    FOR j := 0 TO LAST (m) DO
      FOR k := 0 TO 1 DO n := 10 * n + m[j, k] END;
    END;
    RETURN n;
  END Twos;

PROCEDURE P () =
  BEGIN
    Test.checkI (Bits (ARRAY OF ARRAY OF Bit {o[i], o[i + 1]}), 2_101001000);
    Test.checkI (Bits (ARRAY OF ARRAY OF Bit {o[i + 1], o[i], o[i + 1]}),
                 2_1100001001000);
    Test.checkI (Twos (ARRAY OF ARRAY OF BITS 2 FOR [0..3]
                         {t[i + 1], t[i], t[i - 1], t[i + 2]}), 120313213);
  END P;

BEGIN
  FOR j := 0 TO 7 DO
    FOR k := 0 TO 3 DO o[j][k] := FALSE END;
    t[j][0] := 0;  t[j][1] := 0;
  END;
  o[2][1] := TRUE;  o[3][0] := TRUE;
  t[3][0] := 2;  t[3][1] := 0;  t[2][0] := 3;  t[2][1] := 1;
  t[1][0] := 3;  t[1][1] := 2;  t[4][0] := 1;  t[4][1] := 3;
  P ();
  Test.done ();
END Main.
