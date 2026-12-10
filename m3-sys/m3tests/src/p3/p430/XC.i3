INTERFACE XC;
IMPORT Ctypes;
TYPE
  P4 = RECORD x, y: Ctypes.int END;
  Scalar = <*C*> PROCEDURE (n: Ctypes.long): Ctypes.long;
  ByRef  = PROCEDURE (VAR p: P4): Ctypes.long;
<*EXTERNAL XC_sum4*>   PROCEDURE sum4 (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_mk4*>    PROCEDURE mk4 (x, y: Ctypes.int): P4;
<*EXTERNAL XC_sum4c:C*> PROCEDURE sum4c (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_scalar*> PROCEDURE scalar (n: Ctypes.long): Ctypes.long;
<*EXTERNAL XC_byref*>  PROCEDURE byref (VAR p: P4): Ctypes.long;
<*EXTERNAL XC_callback*> PROCEDURE callback (f: Scalar): Ctypes.long;
<*EXTERNAL XC_callback_ref*> PROCEDURE callback_ref (f: ByRef): Ctypes.long;
END XC.
