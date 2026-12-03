(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ArrayType.i3                                          *)
(* Last Modified On Fri Jun 24 09:23:44 PDT 1994 By kalsow     *)
(*      Modified On Sat Nov 10 01:11:37 1990 By muller         *)

INTERFACE ArrayType;

IMPORT Type;

PROCEDURE Parse (): Type.T;

PROCEDURE New (index, element: Type.T): Type.T;

PROCEDURE Is (t: Type.T): BOOLEAN;
(* An array type, open or fixed. *)

PROCEDURE IsFixed (t: Type.T): BOOLEAN;
(* A fixed array type. *)

PROCEDURE Split (array: Type.T; VAR index, element: Type.T): BOOLEAN;
(* If 'array' is a fixed array type, returns TRUE and sets index and
   element to the appropriate types.  If 'array' is an open array type,
   returns TRUE, sets index to NIL, and sets element to the appropriate
   type.  Otherwise, returns FALSE *)

PROCEDURE EltPack (array: Type.T): INTEGER;
(* If 'array' is an array type, returns the packed size in bits of
   its elements.  If 'array' is an open array type, this is for the
   outermost fixed array dimension, if such exists.  If t is not an
   array type, returns 0. *)

PROCEDURE EltAlign (array: Type.T): INTEGER;
(* If 'array' is an array type, returns the bit alignment of its
   elements.  If t is open, returns the nearest non-open or non-array
   alignment. If array is not an array type, returns Target.Byte. *)

PROCEDURE OpenCousin (t: Type.T): Type.T;
(* If 't' is an 'ARRAY I OF X', returns 'ARRAY OF X', otherwise
   returns 't'. *)

PROCEDURE EltsAreBitAddressed (t: Type.T): BOOLEAN;
(* Returns TRUE if the array's elements are not guaranteed to be byte aligned.
   Works on a fixed or open array. *)
(* PRE: t is Checked. *)

PROCEDURE RowsArePadded (t: Type.T;  depth: INTEGER): BOOLEAN;
(* Whether t, an array type, has among its first 'depth' dimensions a row
   that does not fill its place: a fixed array of n elements, itself the
   element of the dimension above, that occupies more than n times its
   own elements' packed size.  ARRAY [0 .. 2] OF BITS 4 FOR [0 .. 15] is
   12 bits of elements and, as an element, 16 bits.  Only rows of elements
   that are not whole bytes can be so.
   PRE: t is Checked. *)

PROCEDURE LayoutsDiffer (a, b: Type.T): BOOLEAN;
(* Whether a and b are array types of which one is open through a
   dimension where the other has padded rows (RowsArePadded).  The
   elements of an open array are side by side through all of its open
   dimensions, so the two are not laid out alike: the open array has the
   second row where the first one's padding is.  One cannot be copied to
   the other as it stands, nor read as the other.
   PRE: a and b are Checked. *)

PROCEDURE PaddedRowsByElement (a, b: Type.T): BOOLEAN;
(* Whether this compilation's code generator compares and copies a and b,
   whose layouts differ (LayoutsDiffer), element by element, each by its
   own layout.  MSIR does (MSIR -> M3CG, or an MSIR mode of the LLVM
   path), where the side with padded rows is a fixed array, whose shape it
   knows; the CG walk copies and compares the bits as they stand.  Then
   '=', assignment and a VALUE parameter are not restricted; a VAR or
   READONLY parameter, which is the actual's own storage seen through the
   formal's layout, still is, as is an open array of padded rows (ARRAY OF
   Row) against an open array of open arrays: each needs a strided dope
   (#1559). *)

PROCEDURE TotalDepth (t: Type.T): INTEGER;
(* Total number of dimensions of t, open + fixed.
   Works on a fixed or open array. *)

PROCEDURE GenIndex (t: Type.T);
(* Given "ADR(a)" and "index" on the stack, generate code to replace them
   by "ADR(a[index])" on the stack.  Beginning and ending "addresses" are
   CG 'ValRec's and may include a 'bits' expression. Generates no bounds
   checks. *)
(* Works for an open array too, but uses elt_pack of the first nonopen element
   type, so, for an open array of depth > 1, 'index' must have been already
   multiplied by the product of element counts of inner open dimensions. *)
(* PRE: t is Checked. *)

END ArrayType.
