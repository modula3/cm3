(* Copyright (C) 1995, Digital Equipment Corporation         *)
(* All rights reserved.                                      *)
(* See the file COPYRIGHT for a full description.            *)
(*                                                           *)
(*| Last modified on Thu May  4 16:25:48 PDT 1995 by kalsow  *)
(*|      modified on Mon Mar  6 23:49:50 PST 1995 by detlefs *)

UNSAFE INTERFACE RTAllocStatsInternal;
IMPORT RTStack;

(* Internals exposed and test hooks added, to test RTStack vs. RTUnwind. *)

(* How to GetSite, RTStack or RTUnwind, esp. for test/debug purposes. *)

VAR StackWalkConfig := RTStack.ConfigType.Auto;

(* Detailed tracing to ensure RTStack and RTUnwind work the same.
* It is possible sp varies between them, sp at call site vs. "canonical frame address".
* Pc should be the same, return addresses.
*)
PROCEDURE GetSiteFrameNoOp (index, pc, sp: INTEGER);
VAR GetSiteFrame := GetSiteFrameNoOp;

END RTAllocStatsInternal.

