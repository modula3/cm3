(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: RecordType.i3                                         *)
(* Last Modified On Wed Sep  7 15:41:01 PDT 1994 By kalsow     *)
(*      Modified On Sun Sep  9 06:32:29 1990 By muller         *)

INTERFACE RecordType;

IMPORT M3ID, Type, Scope, Value, MSIR;

PROCEDURE InitFieldsMSIR (fields: Scope.T;  container: Type.T;
                          in: MSIR.FieldIn;  base: MSIR.Value;
                          bitOff: INTEGER;  zeroed: BOOLEAN);
(* Initialize fields, the fields that container (a record or object type)
   declares: each gets its declared default, or its type's initial value
   (Type.InitValueMSIR).  Where they are depends on in, as for
   MSIR.BuildFieldAddr: for Record, the record is bitOff bits past base;
   for Object, base is the object and the fields container declares start
   bitOff bits into it; for ObjectData, base is where those fields start
   and bitOff is 0.  A field of whole bytes at a byte offset is reached by
   a field.addr that names it (O25), and its value is initialized from
   there; any other field, by its bit offset from base. *)

PROCEDURE FieldsMSIR (fields: Value.T;  size: INTEGER): REF ARRAY OF MSIR.Field;
(* fields, the fields a record or object type declares, as MSIR fields for
   a type built for the type table (O24): in order, each with its name, MSIR
   type (MSIRType.FieldType), bit offset and bit size.  If size is not
   negative, the record's size in bits, padding (fields named "") fills
   the gaps and the end, as MSIRType's structs have it. *)

PROCEDURE DescribeHeldMSIR (fields: Value.T);
(* Type.DescribeMSIR of each field's type held inline. *)

PROCEDURE HeldInline (t: Type.T): BOOLEAN;
(* t is a record or array type (packed or named or not), whose values a
   field or element holds in place, not by reference. *)

PROCEDURE Parse (): Type.T;
PROCEDURE ParseFieldList ();

PROCEDURE New (fields: Scope.T): Type.T;

PROCEDURE Split (t: Type.T;  VAR fields: Value.T): BOOLEAN;

PROCEDURE LookUp (t: Type.T;  name: M3ID.T;  VAR field: Value.T): BOOLEAN;

PROCEDURE SizeAndAlignment (fields: Scope.T; lazyAligned: BOOLEAN;
                            VAR(*OUT*) minSize, recSize, recAlign: INTEGER;
                            VAR(*OUT*) is_solid: BOOLEAN);

PROCEDURE RoundUp (size, alignment: INTEGER): INTEGER;

END RecordType.
