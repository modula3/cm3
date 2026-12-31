INTERFACE XC;
IMPORT Ctypes;
TYPE
  P4 = RECORD x, y: Ctypes.int END;
  A4 = ARRAY [0..3] OF Ctypes.int;
  S2 = SET OF [0..127];
<*EXTERNAL XC_sum4*>   PROCEDURE sum4 (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_mk4*>    PROCEDURE mk4 (x, y: Ctypes.int): P4;
<*EXTERNAL XC_suma*>   PROCEDURE suma (a: A4): Ctypes.long;
<*EXTERNAL XC_sums*>   PROCEDURE sums (s: S2): Ctypes.long;
<*EXTERNAL XC_meth*>   PROCEDURE meth (self: ROOT; p: P4): Ctypes.long;
<*EXTERNAL XC_methok*> PROCEDURE methok (self: ROOT; VAR p: P4): Ctypes.long;
END XC.
