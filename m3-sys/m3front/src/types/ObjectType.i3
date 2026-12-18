(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ObjectType.i3                                         *)
(* Last Modified On Mon Jul 25 08:44:06 PDT 1994 By kalsow     *)
(*      Modified On Fri Oct  5 07:29:44 1990 By muller         *)


INTERFACE ObjectType;

IMPORT M3ID, Type, Scope, Value, Brand, Typecell;

PROCEDURE Parse (super: Type.T;  traced: BOOLEAN;  brand: Brand.T): Type.T;

PROCEDURE New   (super: Type.T;  traced: BOOLEAN;  brand: Brand.T;
                                        fields, methods: Scope.T): Type.T;

PROCEDURE Is (t: Type.T): BOOLEAN;
(* Including (opaque type or revelation) of an object type. *)

PROCEDURE IsBranded (t: Type.T): BOOLEAN;

PROCEDURE LookUp (t: Type.T;  id: M3ID.T;
                      VAR value: Value.T;  VAR visible: Type.T): BOOLEAN;

PROCEDURE MethodOffset (t: Type.T): INTEGER;
(* Returns the bit offset of the methods defined in object type t if
   all of its parents are visible, otherwise returns -1 *)

PROCEDURE GetFieldsOffsetAndAlign (t: Type.T;  VAR offset, align: INTEGER);
(* Sets 'align' to the alignment of 't's fields.  If all the parents of 't'
   are visible, sets 'offset' to the bit offset of 't's fields,
   otherwise sets 'offset' to -1. *)

PROCEDURE Detail (t: Type.T;  VAR super: Type.T;  VAR brand: TEXT;
                  VAR traced: BOOLEAN;
                  VAR fieldSize, fieldOffset, methodOffset: INTEGER): BOOLEAN;
(* If t is an object type, return its supertype, brand (NIL if unbranded),
   tracedness, the size of its own fields and their offset (-1 if a
   supertype is opaque), and its methods' offset. *)

PROCEDURE FieldList (t: Type.T): Value.T;
(* Returns the list of field Values defined directly in t (not inherited).
   Iterate with v.next; call Field.Split(v, info) for each entry. *)

PROCEDURE MethodList (t: Type.T): Value.T;
(* Returns the list of method Values defined directly in t, its new methods
   and its overrides.  Iterate with v.next; call Method.SplitX(v, info) for
   each entry. *)

PROCEDURE FieldAlignment (t: Type.T): INTEGER;
(* Return the alignment of 't's fields. *)

PROCEDURE Super (t: Type.T): Type.T;
(* Returns the super type of 't' if 't' is an object and it
   has been typechecked, otherwise NIL *)

PROCEDURE NoteOffsets (t, u: Type.T);
(* If 'u' is an object type, generate the magic information for the
   field offsets of 'u' under the name of 't'. *)

PROCEDURE NoteRefName (t: Type.T;  name: TEXT);
(* record a user name for the ref type 't' *)

PROCEDURE UserName (t: Type.T): TEXT;
(* Returns the user-visible global name recorded by NoteRefName, e.g.
   "Main__Animal", or NIL if none has been recorded yet. *)

PROCEDURE DescribeTypecell (t: Type.T;  VAR d: Typecell.T);
(* describe the typecell of the object type 't' (see Typecell) *)

PROCEDURE InitTypecell (t: Type.T);

END ObjectType.

