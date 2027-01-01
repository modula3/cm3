(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* A value that is tested and then used must be one value, even if another
   thread writes the variable it came from (docs/notes/memory-model.md, "Use
   the value it checked").  It is one value in MSIR.  But C and LLVM may load
   an ordinary variable again instead of keeping its value, and then the test
   and the use could see different ones.

   Mark finds where this matters (MSIR.InsnOnce): loads, and copies to a
   variable of the frame.  They stay ordinary; a lowering whose output is
   optimised makes the value loaded, or the copy, opaque, so that it can't be
   had by loading it again.

   Since C and LLVM may compile a procedure in line, a value is followed
   through the whole module: through variables of the frame, whole records and
   arrays too, from a formal to the actuals of its calls, and from a call to
   the results of its procedure.  A procedure called through a variable or as
   a method may be any that has as many parameters, of the same modes.  This
   is M3CG_Once for MSIR. *)

INTERFACE MSIROnce;

IMPORT MSIR;

PROCEDURE Mark (m: MSIR.Module);
(* Set InsnOnce of each instruction in m that takes a value from memory that
   another thread could write, if the value is tested, by itself or in a
   computation, and used again: a load; or a store or a call of memcpy or
   memmove that copies a record or an array to a variable of the frame.  For
   when m's checks and barriers have been expanded. *)

END MSIROnce.
