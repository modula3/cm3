(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Variable.i3                                           *)
(* Last Modified On Tue Dec 20 15:08:50 PST 1994 By kalsow     *)
(*      Modified On Fri Apr 27 03:11:00 1990 By muller         *)

INTERFACE Variable;

IMPORT M3ID, Type, Value,  Scope, Decl, Target, Tracer, MSIR;
IMPORT MSIRBitLoc, MSIRBuilder;

TYPE
  T <: Value.T;

PROCEDURE ParseDecl (READONLY att: Decl.Attributes);

PROCEDURE New (name: M3ID.T;  used: BOOLEAN): T;
(* doesn't insert the object into any scope.... *)

PROCEDURE NewFormal (formal: Value.T;  name: M3ID.T): T;

PROCEDURE BindType (t: T;  type: Type.T;
                    indirect, readonly, open_array_ok, needs_init: BOOLEAN);

PROCEDURE CheckInit (t: T;  VAR cs: Value.CheckState);
(* Checks "t"'s initial value, once the declarations of "t"'s scope have been
   checked.  Value.TypeCheck checks the rest of the declaration. *)

PROCEDURE Split (t: T;  VAR type: Type.T;
                 VAR global, indirect, lhs: BOOLEAN);

PROCEDURE StorageType (t: T): Type.T;
(* The type t is stored as, as Check sizes it: a scalar by its
   representation (its type less any BITS FOR, unless t is an alias of a
   packed field or element, which keeps its bits); a structure by its
   type. *)

PROCEDURE InFrame (t: T): BOOLEAN;
(* TRUE iff t's storage is in a procedure's frame: neither global nor
   indirect (see Expr.LoadNeedsBarrier). *)

PROCEDURE IsFormal   (t: T): BOOLEAN;
PROCEDURE IsUpLevel  (t: T): BOOLEAN;  (* accessed from a nested procedure *)

PROCEDURE GenGlobalMap (s: Scope.T): MSIR.GcMapBytes;
(* The garbage collector's map of the scope's traced globals
   (RT0.ModuleInfo's gc_map and var_map), as bytes; NIL if none. *)

PROCEDURE Load       (t: T): MSIR.Value;
PROCEDURE LoadLValue (t: T;  VAR container: MSIR.Value): MSIR.Value;
(* t's value, and its address.  As master's Load and LoadLValue, each notes
   t used, declares it and stores a deferred default first.  Unlike master's,
   LoadLValue gives only a byte address: it returns NIL for a WITH alias of a
   packed field or element (Expr.BitLoc reaches it), where master's gives a
   location with a bit position.  container is the heap object a WITH alias
   over a heap designator keeps, so a store through it dirties the object.
   Neither adds a read barrier: the expression decides it. *)

PROCEDURE CGVar (t: T): MSIRBuilder.Var;
(* MSIR: t's binding (cg_var), made the first time it is asked for in the
   unit. *)

PROCEDURE BitLoc (t: T;  VAR loc: MSIRBitLoc.T): BOOLEAN;
(* MSIR: TRUE, with t's location in loc, if t is a WITH alias bound to a
   bit location (BindBitField). *)

PROCEDURE BindAddr (t: T;  addr: MSIR.Value;  elemType: MSIR.T;
                    container: MSIR.Value);
PROCEDURE BindBitField (t: T;  READONLY loc: MSIRBitLoc.T;  captured: BOOLEAN);
(* MSIR: bind t, a WITH alias of a designator, to its address addr, of
   elemType's, in the heap object container (or NIL), or to its bit
   location loc, captured if a nested procedure uses it
   (MSIRBuilder.BindAddr, BindBitField). *)

PROCEDURE Reset ();

PROCEDURE BindByValue (t: T);
(* MSIR: t, a WITH alias of a designator that has no address, holds a copy
   of the designator's value: Declare gives it a slot, as it does a local,
   where WithStmt stores the value. *)

PROCEDURE HasClosure (t: T): BOOLEAN;

PROCEDURE NeedsAddress (t: T);

PROCEDURE NoteUpLevelWrite (t: T);
(* A procedure nested in the one that declares t assigns t. *)

PROCEDURE CaptureByRef (t: T): BOOLEAN;
(* A nested procedure that uses t must reach t itself, never a copy of its
   value.  That is so if t's address is needed (ADR, a VAR or READONLY
   actual, a WITH alias, LOOPHOLE as a designator: the type checker's
   NeedsAddress), or if some nested procedure assigns t: then t can change
   while another nested procedure, or a closure of one, holds the copy. *)

PROCEDURE CopyOpenArray (ref: Type.T;  READONLY dims: ARRAY OF MSIR.Value;
                         src, bytes: MSIR.Value;  unit: INTEGER): MSIR.Value;
(* Allocate on the traced heap an open array of ref's referent with shape
   dims, copy 'bytes' bytes of elements to it from src, in units of 'unit'
   (MSIRType.CopyUnit), and return the address of its dope; NIL if
   abandoned. *)

PROCEDURE SetBounds (t: T;  READONLY min, max: Target.Int);
PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int);

PROCEDURE NoteUse (t: T);
(* A use of "t" by name has been checked.  Notes a use within "t"'s own
   initializer, which needs "t"'s default value stored before it runs. *)

PROCEDURE SetRepType (t: T;  rep: Type.T);
(* t, a WITH alias of a packed designator, is represented as the designator
   is (rep, a packed type), not stripped of its packing as other variables
   are: loads and stores through it then cover only the designator's bits. *)

PROCEDURE SetAlignment (t: T;  align: INTEGER);
(* t, a WITH alias of a designator, has the designator's alignment, which can
   be less than its type's. *)

PROCEDURE Alignment (t: T): INTEGER;
(* The alignment SetAlignment gave t, or 0. *)

PROCEDURE NeedGlobalInit (t: T): BOOLEAN;

PROCEDURE ParseTrace (): Tracer.T;
PROCEDURE BindTrace  (t: T;  x: Tracer.T);
PROCEDURE CheckTrace (x: Tracer.T;  VAR cs: Value.CheckState);
PROCEDURE DeclLine (t: T): INTEGER;
(* The source line t is declared on, for debug information. *)

PROCEDURE ScheduleTrace (t: T);

END Variable.
