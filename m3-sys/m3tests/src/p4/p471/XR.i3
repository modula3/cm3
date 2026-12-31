INTERFACE XR;
IMPORT Ctypes;
TYPE
  C = Ctypes.char;
  R1 = RECORD a: C END;                              (* 1: an integer *)
  R2 = RECORD a: Ctypes.short END;                   (* 2: an integer *)
  R3 = RECORD a, b, c: C END;                        (* 3: by reference *)
  R4 = RECORD a: Ctypes.int END;                     (* 4: an integer *)
  R5 = RECORD a: ARRAY [0 .. 4] OF C END;            (* 5: by reference *)
  R6 = RECORD a, b, c: Ctypes.short END;             (* 6: by reference *)
  R8 = RECORD a, b: Ctypes.int END;                  (* 8: an integer *)
  RF = RECORD f: REAL END;                           (* a float *)
  RD = RECORD d: LONGREAL END;                       (* a double *)
  RN = RECORD x: RF END;                             (* a float, nested *)
  RA = RECORD a: ARRAY [0 .. 0] OF REAL END;         (* an integer: an array *)
  FF = RECORD a, b: REAL END;                        (* 8: an integer *)
  FC = RECORD f: REAL;  c: C END;                    (* 8: an integer *)
  R16 = RECORD a, b: Ctypes.long END;                (* 16: by reference *)
<*EXTERNAL XR_r1*> PROCEDURE r1 (x: R1;  k: Ctypes.int): R1;
<*EXTERNAL XR_r2*> PROCEDURE r2 (x: R2;  k: Ctypes.int): R2;
<*EXTERNAL XR_r3*> PROCEDURE r3 (x: R3;  k: Ctypes.int): R3;
<*EXTERNAL XR_r4*> PROCEDURE r4 (x: R4;  k: Ctypes.int): R4;
<*EXTERNAL XR_r5*> PROCEDURE r5 (x: R5;  k: Ctypes.int): R5;
<*EXTERNAL XR_r6*> PROCEDURE r6 (x: R6;  k: Ctypes.int): R6;
<*EXTERNAL XR_r8*> PROCEDURE r8 (x: R8;  k: Ctypes.int): R8;
<*EXTERNAL XR_rf*> PROCEDURE rf (x: RF;  k: Ctypes.int): RF;
<*EXTERNAL XR_rd*> PROCEDURE rd (x: RD;  k: Ctypes.int): RD;
<*EXTERNAL XR_rn*> PROCEDURE rn (x: RN;  k: Ctypes.int): RN;
<*EXTERNAL XR_ra*> PROCEDURE ra (x: RA;  k: Ctypes.int): RA;
<*EXTERNAL XR_ff*> PROCEDURE ff (x: FF;  k: Ctypes.int): FF;
<*EXTERNAL XR_fc*> PROCEDURE fc (x: FC;  k: Ctypes.int): FC;
<*EXTERNAL XR_r16*> PROCEDURE r16 (x: R16;  k: Ctypes.int): R16;
(* more records than there are argument registers, of every class, with
   scalars between them *)
<*EXTERNAL XR_many*>
PROCEDURE many (a: R1;  b: R2;  i: Ctypes.signed_char;  c: R3;  d: R4;
                e: R5;  x: LONGREAL;  f: R6;  g: R8;  h: RF;  j: RD;
                u: Ctypes.unsigned_short;  l: RN;  m: RA;  n: FF;  o: FC;
                y: REAL;  p: R16): LONGREAL;
END XR.
