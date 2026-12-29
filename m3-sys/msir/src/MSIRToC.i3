(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRToC -- lowering a whole MSIR unit to C (MSIR-design O24).

   Pipeline: m3front -> MSIR -> MSIRRuntime.Expand -> MSIRToC -> a C unit
   -> the C compiler.  The C counterpart of MSIRToM3CG + M3C: C that is
   correct under C's own rules, typed from MSIR's types.  During
   development the driver selects it with @M3msirc in the C backend mode
   (O24 decision 4): a unit Lowerable takes is written by Lower, and any
   other unit falls back, whole, to MSIRToM3CG and M3C.  With
   @M3msircstrict a unit Lowerable declines is a fatal error instead
   (O24 step 7a).  Lowerable judges a unit before its runtime ops are
   expanded and leaves it as it was, so a unit that falls back is the one
   MSIRToM3CG would have had; Lower expands it, keeping the checks MSIRToC
   writes as C tests (all nil, subscript and range checks).

   Step 2 of O24 (the skeleton) lowers procedures, their SSA values, blocks
   and calls, typed and untyped loads and stores, and the unit data every
   unit has: RT0.ModuleInfo, the procedure table and names, the source file
   name, the import chain, type links, revelations, exception descriptors,
   GC maps, and user globals with no initial values.  Everything else
   falls back: EH scopes and RAISES checks (step 4), typecells, TEXT
   literals, constant arrays, initialized or large globals (step 3), and
   the ops step 5 covers (sets wider than a word, atomics, TYPECASE,
   overflow tests, odd-width integers).

   What the C looks like:
   - The preamble is CTarget.CPrefix (target knowledge, plain C, also
     valid C++), then the helpers below.  The unit is plain C that also
     compiles as C++, since the C configurations still compile every unit
     with -x c++; under C++ it is in an extern "C" block.
   - Each SSA value is a C local of its MSIR type (INT8 .. INT64, UINT8 ..
     UINT64, REAL, LONGREAL, EXTENDED, ADDRESS for every pointer), declared
     at the top of its function, so that no goto crosses an initialization;
     an alloca is a local of its own type, named after its variable; a
     block is a label, and a branch's arguments are copied to the target's
     parameters, in parallel where they interfere.
   - Memory: a load or store whose address is an alloca of the access's
     type is the local itself; one whose address is a field.addr of a
     field of the access's type, in a record or object type the module does
     not pun, is a member access, base->name, through a pointer to the C
     struct declared for the type from the module's type table (O24
     decision 3):
     these are the accesses O25 tags.  Every other access is untyped,
     through the m3_ld_T and m3_st_T helpers, which copy with memcpy (O24
     decision 2).
   - Arithmetic is free of undefined behaviour: +, - and * in the unsigned
     type of the width, DIV and MOD by helpers that also define
     FIRST (INTEGER) DIV -1, shifts guarded for counts of the width or
     more, address arithmetic in size_t.
   - Calls are to C functions with full prototypes, named as M3C names
     them (MSIRLayout.ProcSymbol, CTarget.ReplaceName), so that lowered
     units and fallen-back units link together.
   - The unit's data is laid out by MSIRLayout, as MSIRToM3CG lays it out,
     each segment one static C struct whose members are its items, with
     explicit padding and a static assertion of each member's offset.

   Not reentrant: it keeps module-level state. *)

INTERFACE MSIRToC;

IMPORT MSIR, Wr;

PROCEDURE Lowerable (m: MSIR.Module;  why: Wr.T := NIL): BOOLEAN;
(* TRUE if Lower can take every part of m.  The caller must have bound
   every hook in MSIRRuntime.Hooks (m).  Lowerable does not change m: it
   judges each runtime op MSIRRuntime.Expand would replace by what its
   expansion needs, so a unit it declines is the unit MSIRToM3CG would
   have lowered.  If why # NIL, the outcome is written there:
   "msir-c: <unit> lowered", or one line "msir-c: <unit> fallback:
   <reason>" per distinct reason, where <unit> is the unit's name and
   ".i3" or ".m3". *)

PROCEDURE UnitName (m: MSIR.Module): TEXT;
(* The unit m as Lowerable names it: "Foo.m3" or "Foo.i3". *)

PROCEDURE Lower (m: MSIR.Module;  wr: Wr.T);
(* Write the unit m as C to wr.  Requires Lowerable (m).  Lower first
   expands m's runtime ops (MSIRRuntime.Expand), keeping every nil_check,
   subscript_check and range_check, which it writes as C tests; the
   expanded unit must pass what Lowerable checked (an assertion). *)

VAR allVolatile := FALSE;
(* If TRUE, Lower makes every local of a procedure that calls setjmp
   volatile, as M3C does, instead of the ones a longjmp could find changed
   (@M3msircallvolatile; for bisecting a miss of that analysis). *)

VAR outlineFinally := FALSE;
(* If TRUE, Lower moves FINALLY code that holds a TRY EXCEPT into a
   procedure of its own (MSIROutline) on every target, as it does on the
   SEH targets (@M3msircoutlinefinally; for testing the outlining under
   ex_frame, where m3tests run on any host). *)

END MSIRToC.
