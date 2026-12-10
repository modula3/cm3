(* What the diagnostics of #1655 (m3tests e049, e050 and p433) leave
   alone: direct calls of EXTERNAL procedures that pass and return records
   by value, as in p411, with or without a language in the pragma, or
   through a constant; EXTERNAL procedures with no record by value used as
   procedure values, called through them and handed to C; C calling back
   Modula-3 procedures that take no record by value; a procedure type
   with a pragma and no record by value; EXTERNAL procedures and
   procedure types with a pragma that take a fixed array or a set by
   value, which C takes by address too; and procedure types with no pragma
   that pass and return records, holding Modula-3 procedures.  All of it
   compiles, with no warning.  The calls that pass records, arrays or sets
   to C by value are not executed, so that the test does not depend on the
   back end passing them as C does (p411). *)

MODULE Main;
IMPORT XC, IO, Fmt, Ctypes;

CONST S4 = XC.sum4;

TYPE
  M3Rec = PROCEDURE (p: XC.P4): XC.P4;

PROCEDURE Swap (p: XC.P4): XC.P4 =
  BEGIN
    RETURN XC.P4 {p.y, p.x};
  END Swap;

PROCEDURE Twice (n: Ctypes.long): Ctypes.long =
  BEGIN
    RETURN n + n + 1;
  END Twice;

PROCEDURE SumA (a: XC.A4): Ctypes.long =
  BEGIN
    RETURN a[3];
  END SumA;

PROCEDURE Sum (VAR p: XC.P4): Ctypes.long =
  BEGIN
    RETURN p.x * 10 + p.y;
  END Sum;

VAR
  p := XC.P4 {5, 6};
  r: XC.P4;
  sc: XC.Scalar := XC.scalar;
  br: XC.ByRef := XC.byref;
  m: M3Rec := Swap;
  sa: XC.ArrCB := XC.suma;
  ss: XC.SetCB := XC.sums;
  never := FALSE;
BEGIN
  IF never THEN
    r := XC.mk4 (10, 11);
    IO.Put (Fmt.Int (XC.sum4 (7, p)) & " " & Fmt.Int (XC.sum4c (7, p)) & " "
            & Fmt.Int (S4 (8, p)) & " "
            & Fmt.Int (r.x) & "," & Fmt.Int (r.y) & "\n");
    IO.Put (Fmt.Int (sa (XC.A4 {1, 2, 3, 4})) & " "
            & Fmt.Int (ss (XC.S2 {1, 3})) & " "
            & Fmt.Int (XC.callback_arr (SumA)) & "\n");
  END;
  r := m (p);
  IO.Put (Fmt.Int (sc (21)) & " " & Fmt.Int (br (p)) & " "
          & Fmt.Int (r.x) & "," & Fmt.Int (r.y) & "\n");
  IO.Put (Fmt.Int (XC.callback (XC.scalar)) & " " & Fmt.Int (XC.callback (Twice))
          & " " & Fmt.Int (XC.callback_ref (Sum)) & "\n");
END Main.
