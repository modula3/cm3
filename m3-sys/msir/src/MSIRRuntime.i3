(* MSIRRuntime -- the runtime ops, expanded for the lowerings.

   The ops through which MSIR states its interactions with the Modula-3
   runtime (D31): checks that may fault (D32), type tests (D33),
   allocation (D34), RAISE (D35), method lookup (D36) and the read barrier
   on a traced reference (gc.load, and an atomic read that has one: O26).
   Each lowering
   runs Expand first, before EH lowering, turning them into ordinary
   compares, branches, loads and calls of the runtime procedures in the
   module's RtHook table; new blocks keep their block's EH scope, so a call
   inside a TRY becomes an invoke there.  Hooks lists every runtime
   procedure a module's lowering calls, for the front end to bind. *)

INTERFACE MSIRRuntime;

IMPORT MSIR;

PROCEDURE IsCheck (op: MSIR.Op): BOOLEAN;
(* Is op a check op (one that may fault)?  Expand replaces these and
   istype. *)

PROCEDURE Expands (i: MSIR.Insn): BOOLEAN;
(* Does Expand write code for i (a check op it is not asked to keep, istype,
   new, openarray.new, raise, method, a coverage op, or a read with the read
   barrier)?  For a lowering that judges a unit before expanding it
   (MSIRToC.Lowerable). *)

PROCEDURE Hooks (m: MSIR.Module): SET OF MSIR.RtHook;
(* Every runtime procedure m's lowering calls: those Expand calls for its
   ops, and those the lowerings call for the write barriers and the read
   barrier on a block, TYPECASE, EH and TEXT literals.  The front end binds each with MSIR.SetModuleRtHook
   before lowering. *)

PROCEDURE HookNameOf (h: MSIR.RtHook): TEXT;
(* h's procedure name in RTHooks, as M3CG's set_runtime_proc names it. *)

PROCEDURE Unbound (m: MSIR.Module): TEXT;
(* The name of a runtime procedure in Hooks (m) that the front end has not
   bound, or NIL if all are.  Each lowering checks this first, before
   Expand: a module with an unbound hook cannot be lowered. *)

TYPE Keep = PROCEDURE (i: MSIR.Insn): BOOLEAN;

PROCEDURE ExpandHooks (i: MSIR.Insn;  keep: Keep := NIL): SET OF MSIR.RtHook;
(* The runtime procedures the code Expand (m, keep) writes for i calls;
   empty if Expand leaves i as it is. *)

PROCEDURE Expand (m: MSIR.Module;  keep: Keep := NIL);
(* keep, if not NIL, names the check ops (nil_check, subscript_check,
   range_check) a lowering emits itself, as its target's own checks
   (MSIRToM3CG's check_nil, check_index, check_range: B57); Expand leaves
   them in place. *)

PROCEDURE Extreme (c: MSIR.Value;  lo, unsigned: BOOLEAN;  w: INTEGER): BOOLEAN;
(* Is constant c the extreme value (lo: least, else greatest) of a w-bit
   integer, signed or unsigned?  A range_check's bound that is omits that
   side of the check. *)
(* Replace each check op in m (nil_check, range_check, subscript_check, shape_check, fault, narrow; istype, D33; new and openarray.new, D34; raise, D35; method, D36) by a compare and a branch to a
   fault block that calls RTHooks.ReportFault (module, line * 32 + code)
   and does not return; the rest of the check's block continues in a new
   block.  New blocks keep the original block's EH scope, so a fault inside
   a TRY is handled as any call there is.  Idempotent: run by each lowering
   before anything else. *)

END MSIRRuntime.
