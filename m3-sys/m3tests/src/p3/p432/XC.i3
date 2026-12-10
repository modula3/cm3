INTERFACE XC;
IMPORT Ctypes;
TYPE
  A4  = ARRAY [0..3] OF Ctypes.int;
  A4S = RECORD e: A4 END;
  S   = SET OF [0..127];
<*EXTERNAL XC_suma*>   PROCEDURE suma (a: A4): Ctypes.long;
<*EXTERNAL XC_suma*>   PROCEDURE sumaro (READONLY a: A4): Ctypes.long;
<*EXTERNAL XC_sumas*>  PROCEDURE sumas (a: A4S): Ctypes.long;
<*EXTERNAL XC_sumset*> PROCEDURE sumset (s: S): Ctypes.long;
END XC.
