(*| Copyright (C) 1990, Digital Equipment Corporation           *)
(*| All rights reserved.                                        *)
(*| See the file COPYRIGHT for a full description.              *)

(* "RTMisc" is a private interface. *)

INTERFACE RTMisc;

(* This interface provides access to miscellaneous runtime routines. *)

(*------------------------------- byte copying ------------------------------*)

<*EXTERNAL RTMisc__Copy*>
PROCEDURE Copy (src, dest: ADDRESS; len: INTEGER);
(* copy len bytes from src to dest, in pieces of any size: if another thread
   may be writing src, and it holds references, use RTHooks.CopyElements *)

<*EXTERNAL RTMisc__CopyElements*>
PROCEDURE CopyElements (src, dest: ADDRESS; len: INTEGER);
(* Copy len bytes from src to dest, which may overlap, never moving part of
   an element that is aligned to its size (1, 2 or 4 bytes, or a word).  The
   compiler calls it to copy records and arrays whose elements a race must
   not mix. *)

<*EXTERNAL RTMisc__ZeroElements*>
PROCEDURE ZeroElements (dest: ADDRESS; len: INTEGER);
(* Zero len bytes at dest in the same way. *)

<*EXTERNAL RTMisc__Zero*>
PROCEDURE Zero (dest: ADDRESS; len: INTEGER);
(* zero len bytes begining at dest *)

(*------------------------------- rounded arithmetic ------------------------*)

<*EXTERNAL RTMisc__Align*>
PROCEDURE Align (a: ADDRESS; y: INTEGER): ADDRESS;
(* same as Upper but casting INTEGER <=> ADDRESS *)

PROCEDURE Upper (x, y: INTEGER): INTEGER;
(* return the smallest integer greater or equal to x that is a multiple of y *)

END RTMisc.
