INTERFACE XC;
IMPORT Ctypes;
TYPE
  P2 = RECORD x, y: Ctypes.short END;
  P4 = RECORD x, y: Ctypes.int END;
  C2 = RECORD re, im: LONGREAL END;
  Q4 = RECORD a, b, c, d: Ctypes.long END;
<*EXTERNAL XC_sum2*> PROCEDURE sum2 (p: P2; k: Ctypes.long): Ctypes.long;
<*EXTERNAL XC_sum4*> PROCEDURE sum4 (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_abs2*> PROCEDURE abs2 (z: C2): LONGREAL;
<*EXTERNAL XC_sumq*> PROCEDURE sumq (q: Q4): Ctypes.long;
<*EXTERNAL XC_mk2*> PROCEDURE mk2 (x, y: Ctypes.short): P2;
<*EXTERNAL XC_mk4*> PROCEDURE mk4 (x, y: Ctypes.int): P4;
<*EXTERNAL XC_mkc*> PROCEDURE mkc (re, im: LONGREAL): C2;
<*EXTERNAL XC_mkq*> PROCEDURE mkq (a: Ctypes.long): Q4;
END XC.
