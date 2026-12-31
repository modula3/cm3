(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* A copy of a record or an array moves each reference in it whole, and each
   scalar that a mixture of two values could spoil (MSIR-design O28): another
   thread may be writing them.

   A type says whether its values need this (MSIR.TypeWhole).  Expand makes
   it so for every load and store of such a type that is of memory another
   thread could write: it becomes loads and stores of units of the type's
   alignment, or, if there are many, a call of RTMisc.CopyElements.  A
   lowering may then copy what records and arrays are left in any way, as
   they are all between variables of the frame. *)

INTERFACE MSIRWhole;

IMPORT MSIR;

TYPE
  Procs = OBJECT METHODS
    copy (): MSIR.Proc;  (* RTMisc.CopyElements (src, dest, len) *)
    zero (): MSIR.Proc;  (* RTMisc.ZeroElements (dest, len) *)
  END;

PROCEDURE Expand (m: MSIR.Module;  procs: Procs);
(* For when m's barriers have been decided, and before its NIL checks are:
   the copies' own accesses may make some of those. *)

PROCEDURE Copy (b: MSIR.Block;  dst, src: MSIR.Value;  bytes, unit: INTEGER;
                procs: Procs);
(* Add to b a copy of bytes from src to dst, both aligned to unit, 1, 2, 4 or
   a word's bytes.  They may overlap. *)

END MSIRWhole.
