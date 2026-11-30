(* Copyright (C) 2026, the CM3 contributors. *)
(* All rights reserved.                       *)
(* See the file COPYRIGHT for a full description. *)

(* Procedures whose frames are a page or more.  Windows commits a thread's
   stack a page at a time, through its guard page, so a back end must
   touch such a frame a page at a time before using it, as MSVC's
   __chkstk does; a single "sub esp, frame" leaves the first store below
   the guard page, which faults. *)

MODULE Main;
IMPORT IO, Fmt;

PROCEDURE Big (n: INTEGER): INTEGER =
  VAR <*NOWARN*> a: ARRAY [0 .. 99999] OF INTEGER;  (* 400 KB on a 32-bit target *)
  BEGIN
    FOR i := FIRST (a) TO LAST (a) DO a[i] := i + n END;
    RETURN a[FIRST (a)] + a[LAST (a)];
  END Big;

PROCEDURE Deeper (n: INTEGER): INTEGER =
  VAR b: ARRAY [0 .. 4999] OF CHAR;  (* just over a page *)
  BEGIN
    b[FIRST (b)] := 'x';  b[LAST (b)] := 'y';
    RETURN Big (n) + ORD (b[FIRST (b)]) - ORD (b[LAST (b)]);
  END Deeper;

BEGIN
  IO.Put (Fmt.Int (Deeper (1)) & "\n");
END Main.
