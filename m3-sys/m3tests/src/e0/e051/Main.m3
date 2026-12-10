(* An EXTERNAL procedure, a C function, with a record as a VALUE
   parameter, made a method: a method default or an override.  A method
   is called through the method list, as a procedure value, which passes
   the record by address where C takes it by value (#1655).  Each is an
   error.  One that takes the record by VAR is not. *)

MODULE Main;
IMPORT XC, Ctypes;

TYPE
  O = OBJECT METHODS
        m (p: XC.P4): Ctypes.long := XC.meth;
        n (VAR p: XC.P4): Ctypes.long := XC.methok;
      END;
  O2 = O OBJECT OVERRIDES m := XC.meth END;

VAR o := NEW (O, m := XC.meth);  o2 := NEW (O2);
BEGIN
  EVAL o;  EVAL o2;
END Main.
