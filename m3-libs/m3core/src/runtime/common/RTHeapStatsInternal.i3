(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Thu May  5 08:10:43 PDT 1994 by kalsow     *)

INTERFACE RTHeapStatsInternal;

(* Internals exposed and test hooks added, to test RTStack vs. RTUnwind. *)

PROCEDURE ReportReachableInternal (onlyDumpCurrentStack: BOOLEAN);

END RTHeapStatsInternal.
