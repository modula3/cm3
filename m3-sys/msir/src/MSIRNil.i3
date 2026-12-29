(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRNil -- which NIL checks need code (MSIR-design B113).

   A dereference of NIL is a checked runtime error (2.6.3), whether or not
   anything uses the value it reaches, or is even read.  The front end
   therefore states every dereference as a nil_check, with what it needs
   (MSIR.NilNeed).  A test costs time and space, and where an access through
   the reference follows, within the unreadable page at NIL, the hardware
   makes the check.  But only if the access is made: every back end, and
   the C or LLVM optimiser behind it, omits a load whose value nothing uses.
   Resolve decides, once and for all the lowerings, which of the checks are
   to be tests, and removes the others; the lowerings test every one that is
   left. *)

INTERFACE MSIRNil;

IMPORT MSIR;

TYPE Policy = {
  None,      (* only the checks that need a test (Always) *)
  Loads,     (* and those of a reference whose only accesses are loads of
                values that are not used on every path *)
  Derefs,    (* and those of a dereference that forms an address (a WITH
                designator, a VAR or READONLY actual, an ADR) and accesses
                nothing before something the program could observe *)
  All };     (* every one *)

PROCEDURE Resolve (m: MSIR.Module;  policy := Policy.Derefs);
(* Loads and Derefs judge a procedure by itself: they do not foresee what an
   optimiser finds unused by inlining a call or propagating a constant, nor
   a store that a later one overwrites.  All does not depend on that. *)

END MSIRNil.
