(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Module.def                                            *)
(* Last modified on Mon Aug 29 09:53:53 PDT 1994 by kalsow     *)
(*      modified on Sat Mar 16 01:55:39 1991 by muller         *)

INTERFACE Module;

IMPORT M3ID, Type, Value, Scope;

TYPE T <: Value.T;

PROCEDURE Parse (interfaceOnly: BOOLEAN := FALSE): T;

PROCEDURE NewDefn (name: TEXT;  safe: BOOLEAN;  syms: Scope.T): T;
(* Create the builtin interface 'name', with 'syms' as its scope, or with a
   new, empty one if 'syms' is NIL. *)

PROCEDURE BeginDefn (t: T): Value.T;
PROCEDURE EndDefn (t: T;  saved: Value.T);
(* A builtin interface's values are created after NewDefn returns.  The ones
   created between "saved := BeginDefn (t)" and "EndDefn (t, saved)" belong
   to 't', so that MakeCurrent resets their per-unit state (used, declared,
   imported, ...) for each unit that imports 't', as for an interface parsed
   from source. *)

PROCEDURE LookUp (name: M3ID.T;  internal: BOOLEAN): T;

PROCEDURE ImportRevelations (t: T;  source: Value.T);

PROCEDURE TypeCheck (t: T;  main: BOOLEAN;  VAR cs: Value.CheckState);

PROCEDURE Compile (t: T);

PROCEDURE IsSafe (): BOOLEAN;

TYPE PunList = REF RECORD type: Type.T;  next: PunList END;

PROCEDURE NotePun (t: Type.T);
(* In an unsafe module, note that the module views memory of type t as
   another type (O25): t is the source or the target of a LOOPHOLE, the
   type of an ADR's argument, or the reference type an ADDRESS is
   converted to.  Nothing in a safe module, which can do none of these. *)

PROCEDURE Puns (t: T): PunList;
(* The types noted by NotePun while t was the current module. *)
PROCEDURE IsInterface (): BOOLEAN;
PROCEDURE IsExternal (): BOOLEAN;
PROCEDURE LazyAlignmentOn (): BOOLEAN;
PROCEDURE SetLazyAlignment (on: BOOLEAN);

PROCEDURE ExportScope (t: T): Scope.T;

TYPE Declaration = OBJECT next: Declaration := NIL METHODS emit () END;
(* MSIR: what a value's declare method has to emit for it: its global, its
   import, its image or its descriptor; a formal's or local's binding
   (Procedure.DeferDeclaration).  The value's own module implements emit. *)

PROCEDURE DeferDeclaration (d: Declaration);
(* MSIR: emit d with the current unit's declarations, which the unit's
   compilation emits in the order its values were declared, once its
   scopes are entered and its revelations declared; or now, if that is
   past. *)

PROCEDURE Current (): T;
(* The current module. *)

PROCEDURE Name (t: T): M3ID.T;
(* t = NIL => use Current *)

PROCEDURE GetNextCounter (VAR c: ARRAY [0..4] OF CHAR);
(* Return the next counter value for the current module and
   increment the counter. *)

PROCEDURE Allocate (size, align: INTEGER;  is_const: BOOLEAN): INTEGER;
(* allocate 'size' bits of space with the specified alignment
   in the current module's global data or constant segment.  Return the
   bit offset of allocated data. *)

(* PRE: t = Current () OR NOT is_const. *)

PROCEDURE ImportInterface (t: T);
(* generate the structures that force "t" to be imported and initialized at
   link time. *)

PROCEDURE GetTypeInfo (t: T): Type.ModuleInfo;
(* return the global type info for module 't' *)

PROCEDURE VisitImports (v: Visitor);
(* Call 'v(m)' for each interface 'm' imported or exported,
   directly or indirectly, by the current module.  Restrictions:
   'v' must be a top-level procedure and may not call 'VisitImports'
   directly or indirectly.  *)

TYPE Visitor = PROCEDURE (t: T);

PROCEDURE Reset ();
PROCEDURE MakeCurrent (t: T);
(* refresh 't' and its imports for the current compilation *)

END Module.
