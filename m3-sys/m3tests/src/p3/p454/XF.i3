(* C functions taking and returning by value records that hold floats in
   arrays, which the C conventions place in floating-point registers. *)

INTERFACE XF;

TYPE
  V2 = RECORD n: INTEGER;  v: ARRAY [0 .. 1] OF REAL END;      (* an integer and two floats *)
  F4 = RECORD v: ARRAY [0 .. 3] OF REAL END;                   (* four floats *)
  AB = RECORD a, b: REAL END;
  PA = RECORD p: ARRAY [0 .. 1] OF AB END;                     (* floats in an array of records *)
  D2 = RECORD d: ARRAY [0 .. 1] OF LONGREAL END;              (* two doubles *)

<*EXTERNAL XF_sumv2*> PROCEDURE sumv2 (a: V2): LONGREAL;
<*EXTERNAL XF_mkv2*> PROCEDURE mkv2 (n: INTEGER;  x: REAL): V2;
<*EXTERNAL XF_sumf4*> PROCEDURE sumf4 (a: F4): REAL;
<*EXTERNAL XF_scalepa*> PROCEDURE scalepa (a: PA;  k: REAL): PA;
<*EXTERNAL XF_swapd2*> PROCEDURE swapd2 (a: D2): D2;
<*EXTERNAL XF_roundtrip*> PROCEDURE roundtrip (a: V2;  b: F4;  c: PA): F4;
  (* the three records, through a C function that passes them on to a
     C function of its own, by value both ways *)

END XF.
