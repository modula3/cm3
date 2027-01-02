(* Copyright 1996-2000, Critical Mass, Inc.  All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

(* A "WindowsCriticalSectionPointer.T" is a "WinBase.PCRITICAL_SECTION".  This interface is intended to be
   used as an actual interface for generic interfaces and modules such
   as "Table". *)

INTERFACE WindowsCriticalSectionPointer;
IMPORT WinBase;

TYPE T = WinBase.PCRITICAL_SECTION;

END WindowsCriticalSectionPointer.
