(* A field's default value is part of its record or object type (2.2.4,
   2.2), so record and object types that differ only in a default are
   different types: one is not assignable to the other, a reference to one
   is not a reference to the other, and one cannot be passed for a VAR
   formal of the other.  Each statement marked "error" is one. *)
MODULE Main;

TYPE
  R0 = RECORD f: INTEGER END;
  R1 = RECORD f: INTEGER := 0 END;
  R2 = RECORD f: INTEGER := 1 END;
  R3 = RECORD f: INTEGER := 2 - 2 END;   (* R1 *)
  O1 = OBJECT f: INTEGER := 0 END;
  O2 = OBJECT f: INTEGER := 1 END;

PROCEDURE V (VAR x: R1) =
  BEGIN
    x.f := 1;
  END V;

VAR
  a: R1;  b: R2;  c: R0;  d: R3;
  pa: REF R1;  pb: REF R2;  pd: REF R3;
  oa: O1;  ob: O2;

BEGIN
  a := d;  pa := pd;  V (d);            (* the same type *)
  a := b;                               (* error *)
  a := c;                               (* error *)
  pa := pb;                             (* error *)
  V (b);                                (* error *)
  oa := ob;                             (* error *)
END Main.
