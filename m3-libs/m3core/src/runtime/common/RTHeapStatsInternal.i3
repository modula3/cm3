(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Thu May  5 08:10:43 PDT 1994 by kalsow     *)

UNSAFE INTERFACE RTHeapStatsInternal;
IMPORT RTStack;

(* Internals exposed and test hooks added, to test RTStack vs. RTUnwind. *)

VAR StackWalkConfig := RTStack.ConfigType.Auto;

PROCEDURE ReportReachableInternal (onlyDumpCurrentStack: BOOLEAN);

END RTHeapStatsInternal.
