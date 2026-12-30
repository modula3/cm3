(* Copyright (C) 1994, Digital Equipment Corporation               *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT for a full description.                  *)
(*                                                                 *)
(* Last modified on Mon Nov 21 16:42:26 PST 1994 by kalsow         *)
(*      modified on Tue Oct  4 10:34:00 PDT 1994 by isard          *)

(* Most CONTEXT uses should be in C for portability, to avoid duplicating
 * Windows.h in *.i3 and easier ifdef, especially the CPU-specific parts. *)

INTERFACE ThreadContext;

TYPE PCONTEXT = UNTRACED REF RECORD END;

END ThreadContext.
