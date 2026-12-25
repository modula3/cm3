INTERFACE Help;
(* Out of line, in a unit of their own, so that the optimizer cannot see
   what they do. *)

VAR fails := 0;

PROCEDURE Junk (): INTEGER;
(* Leave non-zero values in a frame that the next call's frame overlaps,
   and return one. *)

PROCEDURE Use (i: INTEGER);
(* Do something with i. *)

PROCEDURE Chk (what: TEXT;  ok: BOOLEAN;  v: INTEGER);
(* Report what, with v, unless ok. *)

END Help.
