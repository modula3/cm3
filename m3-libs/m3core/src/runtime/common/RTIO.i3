(* Copyright (C) 1994, Digital Equipment Corporation.       *)
(* All rights reserved.                                     *)
(* See the file COPYRIGHT for a full description.           *)
(*                                                          *)
(* Last modified on Fri Nov 18 15:37:18 PST 1994 by kalsow  *)
(*      modified on Sat Oct  6 02:01:36 1990 by muller      *)

(* RTIO is a simple low-level interface for I/O used by the
   runtime.  None of its routines do any locking or require
   any memory allocation.  Output is buffered internally
   until "Flush" is called or the internal buffer overflows.
   All of it is written by "Write", which writes to stderr unless a
   client changes it.

   Clients beware, this interface may change at any time.
*)

INTERFACE RTIO;
IMPORT RTOS;

VAR Write := RTOS.Write;

PROCEDURE PutChar (c: CHAR);
(* Write "c". *)

PROCEDURE PutChars (a: ADDRESS;  n: INTEGER);
(* Write characters "a[0..n-1]". *)

PROCEDURE PutString (s: ADDRESS);
(* Write the null terminated string beginning at "s". *)

PROCEDURE PutText (t: TEXT);
(* Write text "t". *)

PROCEDURE PutInt (i: INTEGER;  width := 0);
(* Convert integer "i" to decimal digits and write it right-justified
   in a field of "width" characters. *)

(* These violate the comment about no allocation. *)
PROCEDURE FmtHex (i: INTEGER): TEXT;
PROCEDURE FmtRef (a: REFANY): TEXT;
PROCEDURE FmtAddr (a: ADDRESS): TEXT;

PROCEDURE PutHex (i: INTEGER;  width := 0);
(* Convert unsigned integer "i" to hexidecimal digits with a "0x" prefix
   and write it right-justified in a field of "width" characters. *)

PROCEDURE PutAddr (a: ADDRESS;  width := 0);
(* == PutHex (LOOPHOLE (a, INTEGER), width) *)

PROCEDURE PutRef (a: REFANY);
(* == PutAddr (LOOPHOLE (a, ADDRESS)) *)

PROCEDURE PutBytes (a: ADDRESS;  count: INTEGER);
(* Write the "count" bytes at "a", each as two uppercase hexadecimal digits. *)

PROCEDURE PutLong (i: LONGINT);
(* Convert "i" to decimal digits and write it. *)

PROCEDURE PutLongHex (i: LONGINT);
(* Convert unsigned "i" to hexadecimal digits with a "0x" prefix and
   write it. *)

(* These three are written in C, and are not available on Windows. *)
<* EXTERNAL RTIO__PutE *>
PROCEDURE PutE (a: LONGREAL);
(* Write "a" as C's printf does for "%e". *)

<* EXTERNAL RTIO__PutF *>
PROCEDURE PutF (a: LONGREAL);
(* Write "a" as C's printf does for "%f". *)

<* EXTERNAL RTIO__PutG *>
PROCEDURE PutG (a: LONGREAL);
(* Write "a" as C's printf does for "%g". *)

PROCEDURE Flush ();
(* Flush any buffered characters to the operating system. *)

END RTIO.
