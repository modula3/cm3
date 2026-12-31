INTERFACE XC;
IMPORT Ctypes;
TYPE
  B3 = BITS 3 FOR [0 .. 7];
  B5 = BITS 5 FOR [0 .. 31];
  B8 = BITS 8 FOR [0 .. 255];

  (* a double, then bits: a floating-point register and a general one *)
  D = RECORD x: LONGREAL;  b: B5 END;

  (* bits first *)
  E = RECORD b: B5;  x: LONGREAL END;

  (* bits between two that C aligns, where C would have padding *)
  G = RECORD r: REAL;  b: B3;  x: LONGREAL END;

  (* bits only: fewer bytes than a register, and an odd number of them *)
  H = RECORD a: B3;  b: B5;  c, d: B8;  e: B3 END;

  (* a record like those in another, and in an array *)
  N = RECORD n: Ctypes.int;  h: G END;
  I = RECORD k: B8;  l: B3;  r: REAL END;
  A = RECORD a: ARRAY [0 .. 1] OF I END;

<*EXTERNAL XC_d*> PROCEDURE d (d: D;  k: Ctypes.int;  z: LONGREAL): LONGREAL;
<*EXTERNAL XC_e*> PROCEDURE e (k: Ctypes.int;  e: E;  z: LONGREAL): LONGREAL;
<*EXTERNAL XC_g*> PROCEDURE g (g: G;  k: Ctypes.int;  z: LONGREAL): LONGREAL;
<*EXTERNAL XC_h*> PROCEDURE h (h: H;  k: Ctypes.int): Ctypes.int;
<*EXTERNAL XC_n*> PROCEDURE n (n: N;  k: Ctypes.int): LONGREAL;
<*EXTERNAL XC_a*> PROCEDURE a (a: A;  k: Ctypes.int): LONGREAL;
<*EXTERNAL XC_many*> PROCEDURE many (a, b, c, d: D;  e: D): LONGREAL;

<*EXTERNAL XC_mkd*> PROCEDURE mkd (x: LONGREAL;  b: Ctypes.int): D;
<*EXTERNAL XC_mke*> PROCEDURE mke (x: LONGREAL;  b: Ctypes.int): E;
<*EXTERNAL XC_mkg*> PROCEDURE mkg (x: LONGREAL;  b: Ctypes.int): G;
<*EXTERNAL XC_mkh*> PROCEDURE mkh (h: H;  b: Ctypes.int): H;
<*EXTERNAL XC_mka*> PROCEDURE mka (a: A): A;
END XC.
