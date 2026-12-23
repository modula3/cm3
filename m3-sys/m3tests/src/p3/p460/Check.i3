INTERFACE Check;

VAR bad := 0;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER);
(* Count and report got # want. *)

PROCEDURE LChk (what: TEXT;  got, want: LONGINT);
(* Count and report got # want. *)

END Check.
