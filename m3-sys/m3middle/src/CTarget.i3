(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* CTarget -- what a back end that writes C knows about C compilers and the
   target: the names a C unit must not declare, the preamble every unit
   starts with, how EXTENDED is spelled, C's float literals, and the helpers
   whose C depends on the compiler (setjmp, atomics, conversions of
   EXTENDED).  Target knowledge only, no code generation: that is M3C's. *)

INTERFACE CTarget;

IMPORT M3ID, M3CG, Target;

PROCEDURE ReplaceName (VAR id: M3ID.T);
(* If id is a name a C unit must not declare (C's keywords and common
   macros, the compilers' and system headers' names, the preamble's own),
   replace it with "m3_" & id. *)

PROCEDURE Prefix (): REF ARRAY OF TEXT;
(* The preamble's lines, without newlines, which every unit starts with,
   before ExtendedTypedef.  Read-only. *)

PROCEDURE Suffix (): REF ARRAY OF TEXT;
(* The lines that end every unit.  Read-only. *)

PROCEDURE ExtendedTypedef (): REF ARRAY OF TEXT;
(* The declarations of EXTENDED (Target.Extended), each ending in a
   newline.  Read-only. *)

PROCEDURE CvtIntHelper (op: M3CG.ConvertOp): TEXT;
(* The helper function (m3_round, m3_trunc, m3_floor, m3_ceil) that
   converts an EXTENDED to INT64 by op, guarded so that it is defined once
   per unit. *)

PROCEDURE SetjmpLines (): TEXT;
(* The C that declares setjmp (#include <setjmp.h>) and defines
   m3_setjmp (env), the setjmp that ex_frame calls, per C library (see
   m3core's CsetjmpC.c), each line ending in a newline. *)

PROCEDURE AtomicsHelper (): REF ARRAY OF TEXT;
(* The lines that define the m3_atomic_* and m3_fence macros.  Read-only. *)

PROCEDURE FloatLiteral (READONLY float: Target.Float): TEXT;
(* float as a C literal of its C type. *)

END CTarget.
