(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Variable.i3                                           *)
(* Last Modified On Tue Dec 20 15:08:50 PST 1994 By kalsow     *)
(*      Modified On Fri Apr 27 03:11:00 1990 By muller         *)

INTERFACE Variable;

IMPORT M3ID, Type, Value,  Scope, Decl, Target, CG, Tracer;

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

PROCEDURE IsFormal   (t: T): BOOLEAN;
PROCEDURE HasClosure (t: T): BOOLEAN;

PROCEDURE NeedsAddress (t: T);

PROCEDURE CopyOpenArray (tipe: Type.T;  ref: Type.T);
(* PRE: Pointer to array dope is on TOS. *)
(* POST: TOS replaced by pointer to dope of copy. *) 

PROCEDURE SetBounds (t: T;  READONLY min, max: Target.Int);
PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int);

PROCEDURE Load       (t: T);
PROCEDURE LoadLValue (t: T);
PROCEDURE SetLValue  (t: T);

PROCEDURE NoteUse (t: T);
(* A use of "t" by name has been checked.  Notes a use within "t"'s own
   initializer, which needs "t"'s default value stored before it runs. *)

PROCEDURE SetAlignment (t: T;  align: INTEGER);
(* t, a WITH alias of a designator, has the designator's alignment, which can
   be less than its type's. *)

PROCEDURE Alignment (t: T): INTEGER;
(* The alignment SetAlignment gave t, or 0. *)

PROCEDURE SetRepType (t: T;  rep: Type.T);
(* t, a WITH alias of a packed designator, is represented as the designator
   is (rep, a packed type), not stripped of its packing as other variables
   are: loads and stores through it then cover only the designator's bits. *)

PROCEDURE SetBitLValue (t: T;  static_bits, base_align: INTEGER;
                        dynamic_bits: BOOLEAN);
(* After SetLValue: t, a WITH alias, is bound to a bit address: the address
   SetLValue stored (aligned to base_align), plus static_bits bits, plus the
   bits s0.I (popped) when dynamic_bits.  See CG.Split_bit_address.  Load and
   LoadLValue add them back, so the alias reads and writes the packed field
   or element. *)

PROCEDURE LocalCGName (t: T;  VAR unit: CG.Var;  VAR offset: INTEGER);
(* return the back-end address of the non-imported variable 't'. *)

PROCEDURE NeedGlobalInit (t: T): BOOLEAN;
PROCEDURE InitGlobal (t: T);

PROCEDURE GenGlobalMap (s: Scope.T): INTEGER;

PROCEDURE ParseTrace (): Tracer.T;
PROCEDURE BindTrace  (t: T;  x: Tracer.T);
PROCEDURE CheckTrace (x: Tracer.T;  VAR cs: Value.CheckState);
PROCEDURE ScheduleTrace (t: T);

PROCEDURE Reset ();

END Variable.
