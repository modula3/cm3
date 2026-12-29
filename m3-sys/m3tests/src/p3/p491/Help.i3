INTERFACE Help;

PROCEDURE Chk (type, what: TEXT;  ok: BOOLEAN;  got: LONGREAL);
(* Report the check if it is not ok. *)

PROCEDURE Done (group: TEXT);
(* Print "group: ok", or that some check since the last Done failed. *)

END Help.
