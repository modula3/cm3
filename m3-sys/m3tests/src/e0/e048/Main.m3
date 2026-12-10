(* An EXTERNAL procedure, a C function, with a record, a fixed array or
   a set wider than a word as a VALUE parameter or as its result, used as
   a procedure value, not called: assigned, passed, compared, or put in a
   constructor, a variable's initial value or a constant.  C passes and returns such
   a value by value; only a direct call of the procedure does that, and a
   call through a procedure value passes it by address and takes a record
   result through a hidden pointer (#1655).  Each use is an error.  The
   front end finds these as it generates code, after type checking, so a
   method default (e051) is reported first, and alone. *)

MODULE Main;
IMPORT XC, Ctypes;

TYPE
  Sum4 = PROCEDURE (k: Ctypes.long; p: XC.P4): Ctypes.long;
  Mk4  = PROCEDURE (x, y: Ctypes.int): XC.P4;
  SumA = PROCEDURE (a: XC.A4): Ctypes.long;
  SumS = PROCEDURE (s: XC.S2): Ctypes.long;
  R    = RECORD f: Sum4 END;

CONST
  C = XC.sum4;
  K = R {XC.sum4};

PROCEDURE Take (f: Sum4): BOOLEAN =
  BEGIN
    RETURN f # NIL;
  END Take;

VAR
  s4: Sum4;
  m4: Mk4;
  sa: SumA;
  ss: SumS;
  r : R;
  g : Sum4 := XC.sum4;
  c : Sum4 := C;
  k := K;
BEGIN
  s4 := XC.sum4;
  m4 := XC.mk4;
  sa := XC.suma;
  ss := XC.sums;
  EVAL Take (XC.sum4);
  IF s4 = XC.sum4 THEN END;
  r := R {XC.sum4};
  EVAL g;  EVAL c;  EVAL k;
END Main.
