(* C functions taking and returning records with padding by value. *)

INTERFACE XC;

TYPE
  DF = RECORD d: LONGREAL;  f: REAL END;    (* 16: tail padding *)
  FD = RECORD f: REAL;  d: LONGREAL END;    (* 16: padding inside *)
  N  = RECORD a: DF END;                     (* 16: DF's tail padding *)
  CD = RECORD c: CHAR;  d: LONGREAL END;    (* 16: padding inside *)

<*EXTERNAL XC_sum*> PROCEDURE sum (a: DF;  b: FD;  n: N;  c: CD): LONGREAL;
<*EXTERNAL XC_mkdf*> PROCEDURE mkdf (d: LONGREAL): DF;
<*EXTERNAL XC_mkfd*> PROCEDURE mkfd (d: LONGREAL): FD;
<*EXTERNAL XC_mkn*> PROCEDURE mkn (d: LONGREAL): N;
<*EXTERNAL XC_mkcd*> PROCEDURE mkcd (d: LONGREAL): CD;

END XC.
