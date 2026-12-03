(* The fingerprint of a type that has a floating-point default value: the
   same on every target, and what it has been since SRC Modula-3.

   A default value is part of a procedure type (2.2.8), so it is part of
   the type's fingerprint, which names the type in every pickle and gives
   it its type UID.  The compiler writes a floating-point default into the
   fingerprint as text: as an EXTENDED to 13 digits, whatever its type.

   For a while it wrote a REAL, a LONGREAL and an EXTENDED each its own
   way, the last to 36 digits.  That gave every such type another
   fingerprint, and to 36 digits a value that is not exact (0.1x0) is
   written differently by a compiler whose own EXTENDED has 128 bits and
   one whose has 64, so the type had one fingerprint on AMD64_LINUX and
   another everywhere else.

   The expected output is the same file for every target. *)
MODULE Main;
IMPORT IO, Fmt, RTTypeFP;

TYPE
  R1 = OBJECT METHODS m (x: REAL := 1.0) END;
  R2 = OBJECT METHODS m (x: REAL := 0.1) END;
  R3 = OBJECT METHODS m (x: REAL := -2.5e10) END;
  L1 = OBJECT METHODS m (x: LONGREAL := 1.0d0) END;
  L2 = OBJECT METHODS m (x: LONGREAL := 0.1d0) END;
  L3 = OBJECT METHODS m (x: LONGREAL := -1.0d-300) END;
  X1 = OBJECT METHODS m (x: EXTENDED := 1.0x0) END;
  X2 = OBJECT METHODS m (x: EXTENDED := 0.1x0) END;
  X3 = OBJECT METHODS m (x: EXTENDED := 1.0x0 / 3.0x0) END;
  P1 = REF PROCEDURE (x := 0.1;  y := 0.1d0;  z := 0.1x0);
  (* no floating-point default: these must not move either *)
  N1 = OBJECT METHODS m (x: REAL) END;
  N2 = OBJECT METHODS m (i: INTEGER := 3;  t: TEXT := "abc") END;

PROCEDURE Show (name: TEXT;  tc: CARDINAL) =
  VAR fp := RTTypeFP.ToFingerprint (tc);
  BEGIN
    IO.Put (name & " ");
    FOR i := FIRST (fp.byte) TO LAST (fp.byte) DO
      IO.Put (Fmt.Pad (Fmt.Unsigned (fp.byte[i], 16), 2, '0'));
    END;
    IO.Put ("\n");
  END Show;

BEGIN
  Show ("R1", TYPECODE (R1));  Show ("R2", TYPECODE (R2));  Show ("R3", TYPECODE (R3));
  Show ("L1", TYPECODE (L1));  Show ("L2", TYPECODE (L2));  Show ("L3", TYPECODE (L3));
  Show ("X1", TYPECODE (X1));  Show ("X2", TYPECODE (X2));  Show ("X3", TYPECODE (X3));
  Show ("P1", TYPECODE (P1));
  Show ("N1", TYPECODE (N1));  Show ("N2", TYPECODE (N2));
END Main.
