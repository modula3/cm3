(* A procedure with a TRY, called from C, must leave the registers that a
   called procedure has to preserve as they were.  The C function is compiled
   with optimization, so that it keeps variables in them across the call.

   I386_NT's integrated back end restored EBX, ESI and EDI from the wrong
   place on the stack in a procedure that calls alloca, for the jmp_buf of
   its TRY. *)

MODULE Main;
IMPORT Ctypes;
FROM P507 IMPORT Sum;
FROM Test IMPORT checkI, done;

EXCEPTION E;
VAR count := 0;

PROCEDURE Finally (i: Ctypes.int): Ctypes.int =
  VAR x := i;
  BEGIN
    TRY INC (x, count - count);  FINALLY INC (count) END;
    RETURN x;
  END Finally;

PROCEDURE Except (i: Ctypes.int): Ctypes.int =
  VAR x := 0;
  BEGIN
    TRY
      IF i MOD 2 = 0 THEN RAISE E END;
      x := i;
    EXCEPT E => x := i;  INC (count);
    END;
    RETURN x;
  END Except;

PROCEDURE Aligned (i: Ctypes.int): Ctypes.int =
  VAR x := FLOAT (i, LONGREAL);
  BEGIN
    TRY x := x + 0.0d0;  FINALLY INC (count) END;
    RETURN ROUND (x);
  END Aligned;

PROCEDURE Plain (i: Ctypes.int): Ctypes.int =
  BEGIN
    INC (count);
    RETURN i;
  END Plain;

CONST Want = 10 * (3 + 2 * 5 + 3 * 7) + 45;

BEGIN
  checkI (Sum (Plain, 3, 5, 7, 10), Want);
  checkI (Sum (Finally, 3, 5, 7, 10), Want);
  checkI (Sum (Except, 3, 5, 7, 10), Want);
  checkI (Sum (Aligned, 3, 5, 7, 10), Want);
  checkI (count, 35);
  done ();
END Main.
