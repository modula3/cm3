(* Copyright (C) 2026, the CM3 contributors.                   *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* The check of the compiler's copy of the runtime's layouts.

   The runtime's data structures are declared in Modula-3: in RT0, and,
   for the exception frames of the ex_frame runtime, in RTExFrame.  M3RT
   (m3middle) is the compiler's copy of their layouts, which it needs for
   every unit, including units that never import RT0 (MSIR-design.md,
   D24 as amended).

   When the front end type-checks one of those units, compiling it or
   loading RT0 as an import, "Unit" compares the layout the front end
   computes for the unit's runtime records, as the code generators lay
   them out for the current target, with M3RT: each field's offset and
   size and each record's size, in bits, and the enumerations and
   constants that M3RT copies.  A difference is a compile-time error that
   names the record and field, M3RT's value and the computed one.  So
   building m3core fails on any drift, and a compiler whose M3RT has
   changed rejects an RT0 that has not.  The table of what is checked,
   and of what is not and why, is in M3RTCheck.m3. *)

INTERFACE M3RTCheck;

IMPORT M3ID, Scope;

PROCEDURE Unit (name: M3ID.T;  interface: BOOLEAN;  scope: Scope.T);
(* If the unit called "name" (an interface if "interface") declares
   runtime structures that M3RT copies, check its declarations, the
   values in "scope", against M3RT.  Otherwise do nothing.  Called once
   per type-check of the unit, after its declarations are checked
   without error. *)

END M3RTCheck.
