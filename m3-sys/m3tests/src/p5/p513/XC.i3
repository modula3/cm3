INTERFACE XC;
IMPORT Ctypes;
TYPE
  Byte = [0 .. 255];
  B8 = BITS 8 FOR Byte;
  B16 = BITS 16 FOR [0 .. 16_FFFF];
  B12 = BITS 12 FOR [0 .. 16_FFF];

  (* 16-bit integers at odd bytes *)
  P = RECORD a: B8;  x: B16;  b, c: B8;  y: B16;  d: B8 END;

  (* fields that are not whole bytes, and no more *)
  Q = RECORD a, b: B12;  c: B8;  d, e: B12;  f: B8 END;

  (* one before a field that C aligns *)
  F = RECORD x: LONGREAL;  b: BITS 5 FOR [0 .. 31];  y: LONGREAL END;

  (* and before padding *)
  S = RECORD a, b: B12;  c: B8;  d, e: B12;  f: B8;
             k, l, m: Byte;  r: REAL END;

<*EXTERNAL XC_p*> PROCEDURE p (j: Ctypes.int;  p: P;  k: Ctypes.int): Ctypes.int;
<*EXTERNAL XC_f*> PROCEDURE f (j: Ctypes.int;  f, g: F;  k: Ctypes.int): LONGREAL;
<*EXTERNAL XC_s*> PROCEDURE s (j: Ctypes.int;  s: S;  k: Ctypes.int): Ctypes.int;
<*EXTERNAL XC_swap*> PROCEDURE swap (p: P;  k: Ctypes.int): P;
<*EXTERNAL XC_same*> PROCEDURE same (q: Q;  k: Ctypes.int): Q;
END XC.
