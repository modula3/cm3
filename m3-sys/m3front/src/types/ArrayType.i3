(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ArrayType.i3                                          *)
(* Last Modified On Fri Jun 24 09:23:44 PDT 1994 By kalsow     *)
(*      Modified On Sat Nov 10 01:11:37 1990 By muller         *)

INTERFACE ArrayType;

IMPORT Type, MSIR;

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
(* Whether a and b, whose layouts differ (LayoutsDiffer), are compared and
   copied element by element, each by its own layout.  MSIR does so where
   the side with padded rows is a fixed array, whose shape it knows.  Then
   '=', assignment and a VALUE parameter are not restricted; a VAR or
   READONLY parameter, which is the actual's own storage seen through the
   formal's layout, still is, as is an open array of padded rows (ARRAY OF
   Row) against an open array of open arrays: each needs a strided dope
   (#1559). *)

PROCEDURE FlatData (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                    eltPack: INTEGER): MSIR.Value;
(* "flat" is the address of a fixed array of the given sizes, whose elements
   take eltPack bits.  The address of the elements laid out as a dope
   addresses them.  That is "flat", except for elements under a byte in rows
   that do not fill their bytes: seen through a dope such elements lie side
   by side across all the open dimensions, and in a fixed array each row
   starts on a byte.  For those it is the address of a copy with the rows
   side by side.  NIL after Abandon. *)

PROCEDURE UnflatData (dst, src: MSIR.Value;
                      READONLY sizes: ARRAY OF INTEGER;  eltPack: INTEGER);
(* The inverse of FlatData: store into the fixed array at "dst", whose rows
   may each start on a byte, the elements at "src", side by side as a dope
   addresses them, of the given sizes.  Each row's padding is left as it
   was.  Where the rows fill their bytes the two layouts are one and the
   elements are copied as they stand. *)

PROCEDURE TotalDepth (t: Type.T): INTEGER;
(* Total number of dimensions of t, open + fixed.
   Works on a fixed or open array. *)

END ArrayType.
