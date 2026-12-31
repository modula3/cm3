INTERFACE XC;
IMPORT Ctypes;
TYPE P4 = RECORD x, y: Ctypes.int END;
     A4 = ARRAY [0 .. 3] OF Ctypes.int;
<*EXTERNAL XC_byval*> PROCEDURE byval (p: P4): Ctypes.int;
<*EXTERNAL XC_mk*> PROCEDURE mk (x: Ctypes.int): P4;
<*EXTERNAL XC_byref*> PROCEDURE byref (VAR p: P4): Ctypes.int;
<*EXTERNAL XC_scalar*> PROCEDURE scalar (x: Ctypes.int): Ctypes.int;
<*EXTERNAL XC_sum4*> PROCEDURE sum4 (a: A4): Ctypes.int;
END XC.
