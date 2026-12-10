INTERFACE XC;
IMPORT Ctypes;
TYPE P4 = RECORD x, y: Ctypes.int END;
<*EXTERNAL XC_meth*>   PROCEDURE meth (self: ROOT; p: P4): Ctypes.long;
<*EXTERNAL XC_methok*> PROCEDURE methok (self: ROOT; VAR p: P4): Ctypes.long;
END XC.
