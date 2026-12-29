GENERIC INTERFACE Orders (Real);
(* Real.T is a floating-point type. *)

PROCEDURE Test (type: TEXT;  a, b: Real.T;  want: TEXT);
(* Check that exactly the orderings a op b that want lists, from
   "< <= > >= ", hold: as values, and as conditions of every kind. *)

PROCEDURE TestOne (type: TEXT;  a: Real.T;  want: TEXT);
(* The same with the constant one for b. *)

END Orders.
