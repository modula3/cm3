(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

UNSAFE INTERFACE RTExceptionInternal;
IMPORT RTStack;

PROCEDURE PrintStack (uid: INTEGER);

VAR StackWalkConfig := RTStack.ConfigType.Auto;

END RTExceptionInternal.
