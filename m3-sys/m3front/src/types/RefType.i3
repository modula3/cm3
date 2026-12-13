(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: RefType.i3                                            *)
(* Last Modified On Mon Jul 25 08:37:37 PDT 1994 By kalsow     *)

INTERFACE RefType;

IMPORT Type, Brand, MSIR, Typecell;

PROCEDURE Parse (): Type.T;

PROCEDURE New (target: Type.T;  traced: BOOLEAN;  brand: Brand.T): Type.T;

PROCEDURE Is (t: Type.T): BOOLEAN;

PROCEDURE IsBranded (t: Type.T): BOOLEAN;

PROCEDURE Split (t: Type.T;  VAR target: Type.T): BOOLEAN;

PROCEDURE Detail (t: Type.T;  VAR traced: BOOLEAN;  VAR brand: TEXT): BOOLEAN;
(* If t is a REF type: whether it is traced, and its brand (NIL if none),
   as M3CG's declare_pointer takes them. *)

PROCEDURE CellUID (t: Type.T): INTEGER;
(* The GlobalUID of t's typecell: that of t's revealed REF type
   (ReduceToRef) if it has one, so that a type link names the typecell
   InitTypecellMSIR registers; else t's own. *)

PROCEDURE ReduceToRef (t: Type.T): Type.T;
(* Return the underlying revealed REF type: follows opaque revelation chains.
   Returns NIL if t is not a REF type (directly or via revelation). *)

PROCEDURE NoteRefName (t: Type.T;  name: TEXT);
(* record a user name for the ref type 't' *)

PROCEDURE Describe (t: Type.T;  VAR d: Typecell.T);
(* describe the typecell of the REF type 't' (see Typecell) *)

PROCEDURE TypecellAddrMSIR (t: Type.T): MSIR.Value;
(* The typecell of REF type t at a use site (NEW, RAISE).  As CG: when
   another unit owns the cell (Type.IsForeignCell), reach it through a
   TypeLink; otherwise use this module's own descriptor. *)

PROCEDURE TypecellRefMSIR (t: Type.T;  VAR linked: BOOLEAN): MSIR.Value;
(* The typecell of REF type t as a module-level value that any procedure
   may use, for module-level state (an exception's box cell): this module's
   own descriptor or, if linked, the TypeLink whose first word holds the
   cell at run time.  TypecellAddrMSIR is it, loaded when linked. *)

PROCEDURE InitTypecellMSIR (t: Type.T);

END RefType.
