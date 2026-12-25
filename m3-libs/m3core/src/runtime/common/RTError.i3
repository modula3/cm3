(* Copyright 1996-2000, Critical Mass, Inc.  All rights reserved. *)
(* See file COPYRIGHT-CMASS for details. *)

(* Runtime error reporting and crashes.... *)

INTERFACE RTError;

PROCEDURE Msg (file: TEXT; line: INTEGER; a, b, c: TEXT := NIL);
(* report an error *)

PROCEDURE MsgS (context: ADDRESS (* Windows PCONTEXT *); file: ADDRESS; line: INTEGER; a, b, c: TEXT := NIL);
(* report an error (file = C-style null-terminated string)  *)

PROCEDURE MsgI (file: TEXT; line: INTEGER; msg: TEXT := NIL; i: INTEGER);
(* report an error with an integer argument *)

PROCEDURE MsgPC (context: ADDRESS (* Windows PCONTEXT *); pc: INTEGER; a, b, c: TEXT := NIL);
(* report an error at the given PC and crash *)

PROCEDURE ReportPC (context: ADDRESS (* Windows PCONTEXT *); pc: INTEGER; a, b, c: TEXT := NIL);
(* report an error at the given PC, but don't crash *)

END RTError.

