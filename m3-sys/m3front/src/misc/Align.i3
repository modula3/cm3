(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

INTERFACE Align;

PROCEDURE GCD (a, b: INTEGER): INTEGER;
(* The greatest x that divides both a and b: the alignment that two
   alignments, or an alignment and an offset, have in common. *)

END Align.
