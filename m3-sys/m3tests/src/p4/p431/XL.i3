INTERFACE XL;
IMPORT Ctypes;
TYPE Info = RECORD size, align, n: Ctypes.int;  off: ARRAY [0..7] OF Ctypes.int END;
<*EXTERNAL XL_info*> PROCEDURE info (which: Ctypes.int;  VAR out: Info);
END XL.
