INTERFACE RTStackGrows;

(* -1 for typical grow down, +1 for unusual grow up. *)

<*EXTERNAL RTStackGrows__Get*> PROCEDURE Get(): INTEGER;
PROCEDURE Downward(): BOOLEAN;

END RTStackGrows.
