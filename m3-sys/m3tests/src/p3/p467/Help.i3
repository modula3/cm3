INTERFACE Help;

PROCEDURE Chk (type, how, got, want: TEXT);
(* Print a line if got and want differ. *)

PROCEDURE Done (what: TEXT);
(* Print what, and how many of the Chks since the last Done failed. *)

PROCEDURE Yes (): BOOLEAN;
PROCEDURE No (): BOOLEAN;
(* TRUE and FALSE, but not constants. *)

END Help.
