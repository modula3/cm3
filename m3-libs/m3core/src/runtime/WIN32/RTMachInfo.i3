(* Copyright 1996-2000, Critical Mass, Inc.   All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

UNSAFE INTERFACE RTMachInfo;

PROCEDURE DumpStack (context: ADDRESS);
(* Produce a stack trace for current thread, or optionally provided context. *)

END RTMachInfo.
