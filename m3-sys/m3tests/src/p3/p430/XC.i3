INTERFACE XC;
IMPORT Ctypes;
TYPE
  P4 = RECORD x, y: Ctypes.int END;
  Scalar = <*C*> PROCEDURE (n: Ctypes.long): Ctypes.long;
  ByRef  = PROCEDURE (VAR p: P4): Ctypes.long;
  A4 = ARRAY [0..3] OF Ctypes.int;
  S2 = SET OF [0..127];
  ArrCB  = <*C*> PROCEDURE (a: A4): Ctypes.long;
  SetCB  = <*C*> PROCEDURE (s: S2): Ctypes.long;
<*EXTERNAL XC_sum4*>   PROCEDURE sum4 (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_mk4*>    PROCEDURE mk4 (x, y: Ctypes.int): P4;
<*EXTERNAL XC_sum4c:C*> PROCEDURE sum4c (k: Ctypes.long; p: P4): Ctypes.long;
<*EXTERNAL XC_scalar*> PROCEDURE scalar (n: Ctypes.long): Ctypes.long;
<*EXTERNAL XC_byref*>  PROCEDURE byref (VAR p: P4): Ctypes.long;
<*EXTERNAL XC_callback*> PROCEDURE callback (f: Scalar): Ctypes.long;
<*EXTERNAL XC_callback_ref*> PROCEDURE callback_ref (f: ByRef): Ctypes.long;
<*EXTERNAL XC_suma*>  PROCEDURE suma (a: A4): Ctypes.long;
<*EXTERNAL XC_sums*>  PROCEDURE sums (s: S2): Ctypes.long;
<*EXTERNAL XC_callback_arr*> PROCEDURE callback_arr (f: ArrCB): Ctypes.long;
END XC.
