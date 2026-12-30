(* Copyright 1996-2000, Critical Mass, Inc.  All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

(* A "WindowsSrwLockPointer.T" is a "WinBase.PSRWLOCK".  This interface is intended to be
   used as an actual interface for generic interfaces and modules such
   as "Atomic". *)

INTERFACE WindowsSrwLockPointer;
IMPORT WinBase;

TYPE T = WinBase.PSRWLOCK;

END WindowsSrwLockPointer.
