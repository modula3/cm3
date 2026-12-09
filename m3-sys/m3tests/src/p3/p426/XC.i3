INTERFACE XC;
IMPORT Ctypes;
TYPE
  F3 = RECORD a, b, c: REAL END;                     (* 12: <2 x float>, float / an HFA *)
  F4 = RECORD a, b, c, d: REAL END;                  (* 16: two <2 x float> / an HFA *)
  LD = RECORD a: Ctypes.long;  d: LONGREAL END;      (* 16: an integer and an SSE eightbyte *)
  FI = RECORD f: REAL;  i: Ctypes.int END;           (* 8: one integer eightbyte *)
  C3 = RECORD a, b, c: Ctypes.char END;              (* 3 *)
  DF = RECORD d: LONGREAL;  f: REAL END;             (* 16: a double, a float and padding *)
  C2 = RECORD re, im: LONGREAL END;                  (* 16: two doubles *)
  L3 = RECORD a, b, c: Ctypes.long END;              (* 24: in memory / by a copy's address *)
<*EXTERNAL XC_all*>
PROCEDURE all (x: F3;  y: LD;  z: FI;  w: C3;  v: DF;  u: F4): LONGREAL;
<*EXTERNAL XC_ld*> PROCEDURE ld (a: Ctypes.long;  d: LONGREAL): LD;
<*EXTERNAL XC_c3*> PROCEDURE c3 (a: Ctypes.int): C3;
<*EXTERNAL XC_df*> PROCEDURE df (d: LONGREAL): DF;
<*EXTERNAL XC_f3*> PROCEDURE f3 (a: REAL): F3;
<*EXTERNAL XC_f4*> PROCEDURE f4 (a: REAL): F4;
(* five integer registers taken: LD's two eightbytes no longer fit *)
<*EXTERNAL XC_ints*>
PROCEDURE ints (a, b, c, d, e: Ctypes.long;  y: LD): Ctypes.long;
(* seven SSE registers taken: C2's two no longer fit *)
<*EXTERNAL XC_dbls*>
PROCEDURE dbls (a, b, c, d, e, f, g: LONGREAL;  z: C2;  h: LONGREAL): LONGREAL;
<*EXTERNAL XC_l3*> PROCEDURE l3 (x: L3;  k: Ctypes.long): L3;
<*EXTERNAL XC_check*> PROCEDURE check (x: L3): Ctypes.int;
END XC.
