(* An EXTERNAL procedure, a C function, with a record as a VALUE parameter
   or as its result, used as a procedure value, not called: assigned,
   passed, compared, put in a constructor, a variable's initial value or a
   constant, or made a method default or override.  C passes and returns
   the record by value; only a direct call of the procedure does that, and
   a call through a procedure value passes it by address and takes the
   result through a hidden pointer (#1655).  The value is legal, and handed
   back to C it is called as C calls it, so each use is a warning, not an
   error (the same as msir-cc's G7 warning, p427 there).  The front end
   finds these as it generates code, except for the methods, which it finds
   as it checks types.  EXTERNAL procedures that take a fixed array, a set
   or a record by VAR, used as values, draw no warning: C takes those by
   address too.  Nothing is called through the values, so the test does
   not depend on the back end. *)

MODULE Main;
IMPORT XC, Ctypes, IO, Fmt;

TYPE
  Sum4 = PROCEDURE (k: Ctypes.long; p: XC.P4): Ctypes.long;
  Mk4  = PROCEDURE (x, y: Ctypes.int): XC.P4;
  SumA = PROCEDURE (a: XC.A4): Ctypes.long;
  SumS = PROCEDURE (s: XC.S2): Ctypes.long;
  R    = RECORD f: Sum4 END;
  O    = OBJECT METHODS
           m (p: XC.P4): Ctypes.long := XC.meth;
           n (VAR p: XC.P4): Ctypes.long := XC.methok;
         END;
  O2   = O OBJECT OVERRIDES m := XC.meth END;

CONST
  C = XC.sum4;
  K = R {XC.sum4};

PROCEDURE Given (f: Sum4): BOOLEAN =
  BEGIN
    RETURN f # NIL;
  END Given;

VAR
  s4: Sum4;
  m4: Mk4;
  sa: SumA := XC.suma;
  ss: SumS := XC.sums;
  r : R;
  g : Sum4 := XC.sum4;
  c : Sum4 := C;
  k := K;
  o := NEW (O, m := XC.meth);
  o2 := NEW (O2);
BEGIN
  s4 := XC.sum4;
  m4 := XC.mk4;
  r := R {XC.sum4};
  IO.Put (Fmt.Bool (Given (XC.sum4)) & " " & Fmt.Bool (s4 = XC.sum4) & " "
          & Fmt.Bool (m4 # NIL) & " " & Fmt.Bool (r.f = g) & " "
          & Fmt.Bool (c = k.f) & "\n");
  IO.Put (Fmt.Bool (sa = XC.suma) & " " & Fmt.Bool (ss = XC.sums) & " "
          & Fmt.Bool (o # NIL AND o2 # NIL) & "\n");
END Main.
