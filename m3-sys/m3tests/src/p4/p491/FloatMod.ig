GENERIC INTERFACE FloatMod (Real);

PROCEDURE Test (type: TEXT;  bits: INTEGER);
(* Check MOD of Real.T, which has at most 'bits' bits of precision. *)

PROCEDURE Mod (x, y: Real.T): Real.T;
(* x MOD y, computed at run time *)

END FloatMod.
