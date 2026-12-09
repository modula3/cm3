(* An EXTERNAL procedure with a record passed or returned by value, used
   as a procedure value: assigned, passed or compared.  A procedure type
   does not say EXTERNAL, so a call through the value from Modula-3 would
   use the Modula-3 convention, not C's; the compiler warns at each such
   use.  Calls of the procedures, and EXTERNAL procedures with only
   scalars, VAR records or arrays, used as values, draw no warning: C
   takes an array by address, as Modula-3 does (#1655), so a call through
   such a value is right.  The direct calls with records are never
   executed, so the test does not depend on the back end passing records
   to C as C does (p411). *)

MODULE Main;
IMPORT XC, IO, Fmt, Ctypes;

TYPE
  ByVal = PROCEDURE (p: XC.P4): Ctypes.int;
  Mk = PROCEDURE (x: Ctypes.int): XC.P4;
  ByRef = PROCEDURE (VAR p: XC.P4): Ctypes.int;
  Scalar = PROCEDURE (x: Ctypes.int): Ctypes.int;
  Sum4 = PROCEDURE (a: XC.A4): Ctypes.int;

PROCEDURE Given (f: ByVal): BOOLEAN =
  BEGIN
    RETURN f # NIL;
  END Given;

VAR
  p := XC.P4 {3, 4};
  bv: ByVal;
  mk: Mk;
  br: ByRef := XC.byref;
  sc: Scalar := XC.scalar;
  s4: Sum4 := XC.sum4;
  never := FALSE;
BEGIN
  bv := XC.byval;
  mk := XC.mk;
  IO.Put (Fmt.Bool (Given (XC.byval)) & " " & Fmt.Bool (mk = XC.mk)
          & " " & Fmt.Bool (bv # NIL) & "\n");
  IF never THEN
    IO.Put (Fmt.Int (XC.byval (p)) & " " & Fmt.Int (XC.mk (5).y) & "\n");
  END;
  IO.Put (Fmt.Int (br (p)) & " " & Fmt.Int (sc (6)) & " "
          & Fmt.Int (s4 (XC.A4 {1, 2, 3, 4})) & "\n");
END Main.
