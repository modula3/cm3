INTERFACE Check;

VAR bad := 0;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER);
(* Count and report got # want. *)

PROCEDURE Size (n, u, s, cu, cs, uval, sval: INTEGER);
(* Check the variables of a size n's unsigned and signed packed types:
   u and s from fields, cu and cs from constants. *)

END Check.
