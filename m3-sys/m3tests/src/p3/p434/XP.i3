INTERFACE XP;
(* C's rules for records passed to and returned from EXTERNAL procedures,
   with __cdecl and __stdcall: each size of record result (1, 2, 3, 4, 6
   and 8 bytes, and 8 bytes of floating point), results used directly and
   passed straight back to C, and fixed arrays and sets, which C takes by
   address.  The comments give where MSVC's i386 rules put each result;
   off Windows, __stdcall is the default convention. *)
IMPORT Ctypes;
TYPE
  B1 = RECORD a: Ctypes.unsigned_char END;                      (* 1: AL *)
  B2 = RECORD a, b: Ctypes.unsigned_char END;                   (* 2: AX *)
  B3 = RECORD a, b, c: Ctypes.unsigned_char END;                (* 3: hidden pointer *)
  S6 = RECORD a, b, c: Ctypes.short END;                        (* 6: hidden pointer *)
  P2 = RECORD x, y: Ctypes.short END;                           (* 4: EAX *)
  P4 = RECORD x, y: Ctypes.int END;                             (* 8: EDX:EAX *)
  D1 = RECORD d: LONGREAL END;                                  (* 8, a double: EDX:EAX *)
  F2 = RECORD a, b: REAL END;                                   (* 8, two floats: EDX:EAX *)
  ID = RECORD i, j: Ctypes.int; d: LONGREAL END;                (* 16, same layout aligned 4 or 8 *)
  A4 = ARRAY [0..3] OF Ctypes.int;
  S  = SET OF [0..127];
<*EXTERNAL XP_mk1*>  PROCEDURE mk1 (a: Ctypes.int): B1;
<*EXTERNAL XP_mk2*>  PROCEDURE mk2 (a, b: Ctypes.int): B2;
<*EXTERNAL XP_mk3*>  PROCEDURE mk3 (a: Ctypes.int): B3;
<*EXTERNAL XP_mk6*>  PROCEDURE mk6 (a: Ctypes.int): S6;
<*EXTERNAL XP_mkp2*> PROCEDURE mkp2 (x, y: Ctypes.int): P2;
<*EXTERNAL XP_mkp4*> PROCEDURE mkp4 (x, y: Ctypes.int): P4;
<*EXTERNAL XP_mkd*>  PROCEDURE mkd (d: LONGREAL): D1;
<*EXTERNAL XP_mkf*>  PROCEDURE mkf (a, b: REAL): F2;
<*EXTERNAL XP_mkid*> PROCEDURE mkid (i: Ctypes.int; d: LONGREAL): ID;
<*EXTERNAL XP_small*> PROCEDURE small (a: B1; b: B2; c: B3; d: S6; k: Ctypes.int): Ctypes.long;
<*EXTERNAL XP_sumid*> PROCEDURE sumid (k: Ctypes.int; r: ID; m: Ctypes.int): LONGREAL;
<*EXTERNAL XP_sumd*>  PROCEDURE sumd (a: D1; b: F2): LONGREAL;
<*EXTERNAL XP_sump4*> PROCEDURE sump4 (p: P4): Ctypes.long;
<*EXTERNAL XP_suma*>  PROCEDURE suma (k: Ctypes.int; a: A4; s: S): Ctypes.long;
(* __stdcall: the callee pops, and the name says how many bytes ("@n") *)
<*EXTERNAL XP_mkp4s:WINAPI*> PROCEDURE mkp4s (x, y: Ctypes.int): P4;
<*EXTERNAL XP_mk1s:WINAPI*>  PROCEDURE mk1s (a: Ctypes.int): B1;
<*EXTERNAL XP_sumas:WINAPI*> PROCEDURE sumas (a: A4; k: Ctypes.int): Ctypes.long;
<*EXTERNAL XP_sump4s:WINAPI*> PROCEDURE sump4s (k: Ctypes.int; p: P4): Ctypes.long;
END XP.
