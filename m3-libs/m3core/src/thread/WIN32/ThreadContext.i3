(* Copyright (C) 1994, Digital Equipment Corporation               *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT for a full description.                  *)
(*                                                                 *)
(* Last modified on Mon Nov 21 16:42:26 PST 1994 by kalsow         *)
(*      modified on Tue Oct  4 10:34:00 PDT 1994 by isard          *)

INTERFACE ThreadContext;

(* Context size and layout is known only to C/C++ that includes windows.h *)
TYPE
  CONTEXT = RECORD END;
  PCONTEXT = UNTRACED REF CONTEXT;

END ThreadContext.
