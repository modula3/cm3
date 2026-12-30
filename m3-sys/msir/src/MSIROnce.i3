(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* A value that is tested and then used must be one value, even if another
   thread writes the variable it came from (docs/notes/memory-model.md, "Use
   the value it checked").  It is one value in MSIR.  But C and LLVM may load
   an ordinary variable again instead of keeping its value, and then the test
   and the use could see different ones.

   Mark finds the loads this matters for (MSIR.InsnOnce).  The loads stay
   ordinary; a lowering whose output is optimised makes the loaded value
   opaque, so that it can't be had by loading it again. *)

INTERFACE MSIROnce;

IMPORT MSIR;

PROCEDURE Mark (m: MSIR.Module);
(* Set InsnOnce of each load in m of an integer or a reference, from memory
   that another thread could write, that is tested, by itself or in a
   computation, and used again.  For when m's checks and barriers have been
   expanded. *)

END MSIROnce.
