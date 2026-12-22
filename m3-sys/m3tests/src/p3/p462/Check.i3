INTERFACE Check;

VAR bad := 0;

PROCEDURE Chk (what: TEXT;  got, want: INTEGER);
(* Count and report got # want. *)

PROCEDURE Chk8 (what: TEXT;  a, b, c, d, e, f, g, h: INTEGER;
                READONLY want: ARRAY OF INTEGER);
(* Chk each of a .. h against want[0 .. 7]: eight INTEGER arguments, so
   that on targets that pass arguments in registers some of them go on the
   stack. *)

PROCEDURE Junk (a, b, c, d, e, f: INTEGER);
(* Does nothing that matters; called with all-ones arguments so that the
   argument registers hold all ones when the next call's arguments are
   built. *)

END Check.
