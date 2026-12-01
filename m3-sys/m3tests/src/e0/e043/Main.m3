(* BITS FOR cannot be applied to a type that is or contains a traced
   reference: a CM3 restriction, and a static error (2.2.5 leaves the
   legality of a packed type to the implementation).  Each declaration
   marked "error" is refused; the others are legal: untraced references
   and procedures are not traced, and a record may hold a traced reference
   beside its packed fields. *)
MODULE Main;

TYPE
  W   = [0 .. BITSIZE (ADDRESS) - 1];   (* to name the size of a word *)
  R   = REF INTEGER;
  O   = OBJECT END;
  Op <: REFANY;
  Rec = RECORD r: REFANY;  n: INTEGER END;
  U   = UNTRACED REF INTEGER;

  P1 = BITS NUMBER (W) FOR REFANY;                       (* error *)
  P2 = BITS 2 * NUMBER (W) FOR R;                        (* error *)
  P3 = BITS NUMBER (W) FOR TEXT;                         (* error *)
  P4 = BITS NUMBER (W) FOR O;                            (* error *)
  P5 = BITS NUMBER (W) FOR Op;                           (* error *)
  P6 = BITS BITSIZE (Rec) FOR Rec;                       (* error *)
  P7 = BITS 2 * NUMBER (W) + 8 FOR ARRAY [0 .. 1] OF R;  (* error *)
  P8 = RECORD a: BITS NUMBER (W) FOR MUTEX END;          (* error *)
  P9 = ARRAY [0 .. 3] OF BITS NUMBER (W) FOR REFANY;     (* error *)
  L  = REF RECORD tail: BITS NUMBER (W) FOR L END;       (* error *)

  Q1 = BITS NUMBER (W) FOR U;
  Q2 = BITS NUMBER (W) FOR ADDRESS;
  Q3 = BITS NUMBER (W) FOR PROCEDURE ();
  Q4 = RECORD b: BITS 8 FOR [0 .. 255];  r: REFANY;  c: BITS 4 FOR [0 .. 15] END;
  Q5 = BITS 2 * NUMBER (W) + 8 FOR RECORD a: ADDRESS;  u: U END;

REVEAL Op = BRANDED REF INTEGER;

VAR
  p1: P1;  p2: P2;  p3: P3;  p4: P4;  p5: P5;  p6: P6;  p7: P7;  p8: P8;
  p9: P9;  l: L;
  q1: Q1;  q2: Q2;  q3: Q3;  q4: Q4;  q5: Q5;

BEGIN
  EVAL p1;  EVAL p2;  EVAL p3;  EVAL p4;  EVAL p5;  EVAL p6;  EVAL p7;
  EVAL p8;  EVAL p9;  EVAL l;
  EVAL q1;  EVAL q2;  EVAL q3;  EVAL q4;  EVAL q5;
END Main.
