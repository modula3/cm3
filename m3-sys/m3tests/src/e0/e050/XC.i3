INTERFACE XC;
IMPORT Ctypes;
TYPE
  P4  = RECORD x, y: Ctypes.int END;
  CB  = PROCEDURE (p: P4): Ctypes.long;
  CBR = PROCEDURE (n: Ctypes.int): P4;
  CBV = PROCEDURE (n: Ctypes.int; VAR p: P4): Ctypes.long;
  A4  = ARRAY [0..3] OF Ctypes.int;
  CBA = PROCEDURE (a: A4): Ctypes.long;
<*EXTERNAL XC_callback*>     PROCEDURE callback (f: CB): Ctypes.long;
<*EXTERNAL XC_callback_res*> PROCEDURE callback_res (n: Ctypes.int; f: CBR): Ctypes.long;
<*EXTERNAL XC_getcb*>        PROCEDURE getcb (VAR f: CB);
<*EXTERNAL XC_retcb*>        PROCEDURE retcb (): CBR;
<*EXTERNAL XC_ok*>           PROCEDURE ok (f: CBV): Ctypes.long;
<*EXTERNAL XC_oka*>          PROCEDURE oka (f: CBA): Ctypes.long;
END XC.
