(* Copyright (C) 2026 The Critical Mass Modula-3 project.   *)
(* See the file COPYRIGHT for a full description.          *)

(* Coverage counts of units compiled with -Z (RTHooks.RegisterCoverage). *)

INTERFACE RTCoverage;

(* The C side: append one table's counts to the coverage database.
   Begin opens the database (FALSE if it cannot), Table appends the table
   at t, End closes it. *)
<*EXTERNAL RTCoverage__Begin*> PROCEDURE Begin (): BOOLEAN;
<*EXTERNAL RTCoverage__Table*> PROCEDURE Table (t: ADDRESS);
<*EXTERNAL RTCoverage__End*>   PROCEDURE End ();

END RTCoverage.
