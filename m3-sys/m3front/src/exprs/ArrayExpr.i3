(* -----------------------------------------------------------------------1- *)
(* File ArrayExpr.i3                                                         *)
(* Modula-3 source code.                                                     *)
(* Copyright 2020, 2021, Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *) 
(* -----------------------------------------------------------------------2- *)

INTERFACE ArrayExpr;
(* An array constructor. *) 

IMPORT Type, Expr, Target, M3CG, Value, MSIR;

TYPE T <: Expr.T;

PROCEDURE New
  (type: Type.T; args: Expr.List; dots: BOOLEAN): Expr.T;
(* PRE: type is a fixed or open array type. *)

PROCEDURE ArrayConstrExpr (expr: Expr.T): T;
(* Look through a ConsExpr for an ArrayExpr.  NIL if not. *)

PROCEDURE NoteNested (constr: T);
(* PRE: constr has not been checked. *)
(* Mark constr as nested (ArrayExpr nested inside an ArrayExpr, directly,
   except for a possible ConsExpr in between.  In particular, must not
   be accessed by the outer ArrayExpr through a named constant. *)

PROCEDURE NoteTargetType (expr: Expr.T; type: Type.T);
(* PRE: If expr is an array constructor, it is top-level.
   If so, arrange for it to be compiled having type 'type'. *)
(* Will look through a ConsExpr. *)

PROCEDURE NoteUseTargetVar (expr: Expr.T);
(* NOOP if expr is not an array constructor.  Otherwise: *)
(* PRE: expr is top-level *)
(* Arrange to use LHS from the CG stack to set nonstatic shape components. *)
(* Will look through a ConsExpr. *)

(* Assigning expr requires a RT array shape check by the assignment: expr
   is not an array constructor that takes care of the shape checks itself. *)
(* Will look through a ConsExpr. *)

PROCEDURE Is (expr: Expr.T): BOOLEAN;
(* Purely syntactic. Will not look through a ConsExpr. *)

PROCEDURE IsAnon (expr: Expr.T): BOOLEAN;
(* expr is an anonymous array constructor. Will look thru' a ConsExpr. *)

PROCEDURE GetBounds
  (expr: Expr.T;  VAR min, max: Target.Int): (* Success *) BOOLEAN;
(* Will look through a ConsExpr. *)

PROCEDURE ConstSubscript (array, index: Expr.T;  VAR expr: Expr.T): BOOLEAN;
(* Will look through a ConsExpr. *)

PROCEDURE CheckStaticRTErrEval
  (expr: Expr.T; VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT);
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when evaluated. *)

PROCEDURE CheckStaticRTErrAssign
  (lhsType: Type.T; expr: Expr.T;
   VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT);
(* PRE: expr has been Checked. *)
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when assigned to a variable
   of lhsType. *)

PROCEDURE PackConst (e: Expr.T;  t: Type.T;  bitOff: INTEGER;
                     bytes: REF ARRAY OF INTEGER): BOOLEAN;
(* As RecordExpr.PackConst, for the array constructor e of the fixed
   array type t: each element at its place, ArrayType.EltPack (t) bits
   apart. *)

PROCEDURE ConstArray (key: Value.T;  constExpr: Expr.T): MSIR.Value;
(* The named CONST array 'key', whose value is the array constructor
   constExpr (possibly under a ConsExpr), as a private constant global of
   the current MSIR unit; one global per CONST and unit.  Returns a pointer
   to it, suitable as an lvalue, or NIL after Abandon. *)

PROCEDURE ConstDope (key: Value.T;  constExpr: Expr.T): MSIR.Value;
(* For a one-dimensional open-array constant: a constant global holding its
   dope {ADR(elements), NUMBER}, as CG lays out the constant's contents;
   NIL if it has no MSIR form. *)

PROCEDURE IsFlat (lv: MSIR.Value): BOOLEAN;
(* lv is the address of an MSIR fixed array.  A constructor or constant of
   open array type whose shape is static is laid out so: flat, with no
   dope. *)

PROCEDURE FlatSizes (flat: MSIR.Value;  e: Expr.T;  skip, eltPack: INTEGER;
                     VAR sizes: ARRAY OF INTEGER): BOOLEAN;
(* e is an expression of open array type laid out flat, and "flat" the
   address of its value (or the value itself), or, with skip > 0, of an
   element "skip" dimensions down.  Set sizes to the numbers of elements of the NUMBER (sizes)
   dimensions from there: those of e's constructor or concrete type, else
   the MSIR lengths ("eltPack" is the open type's element pack, for
   elements under a byte).  FALSE after Abandon if the storage has fewer
   dimensions.  A dope takes the address FlatData gives, not "flat". *)

PROCEDURE FlatData (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                    eltPack: INTEGER): MSIR.Value;
(* The address of the elements at "flat", of the sizes FlatSizes found,
   laid out as a dope addresses them.  That is "flat", except for elements
   under a byte in rows that do not fill their bytes: seen through a dope
   such elements lie side by side across all the open dimensions, and laid
   out flat each row starts on a byte.  For those it is the address of a
   copy with the rows side by side.  NIL after Abandon. *)

PROCEDURE UnflatData (dst, src: MSIR.Value;
                      READONLY sizes: ARRAY OF INTEGER;  eltPack: INTEGER);
(* The inverse of FlatData: store into "dst", an array laid out flat
   whose rows may each start on a byte, the elements at "src", side by side
   as a dope addresses them, of the given sizes.  Each row's padding is
   left as it was.  Where the rows fill their bytes the two layouts are one
   and the elements are copied as they stand. *)

PROCEDURE DopeOverFlat (flat: MSIR.Value;  e: Expr.T;
                        skip, depth, eltPack: INTEGER;
                        static := FALSE): MSIR.Value;
(* Build a dope of "depth" dimensions over the value at "flat", with the
   sizes FlatSizes finds, and return the dope's address.  "static" gives
   the dope a home in the module, for a named constant.  NIL after
   Abandon. *)

PROCEDURE OpenLValue (e: Expr.T;  VAR container: MSIR.Value): MSIR.Value;
(* The address of the dope of e, an expression of open array type: e's own
   lvalue, or a new dope over it if e is laid out flat.  NIL if e has no
   lvalue. *)

PROCEDURE FlatLength (e: Expr.T;  flat: MSIR.Value;
                      eltPack: INTEGER): INTEGER;
(* The number of elements of e, laid out flat at "flat". *)

PROCEDURE OpenSize (e: Expr.T;  v: MSIR.Value;  dim: INTEGER): MSIR.Value;
(* v is the value of e, an expression of open array type: the number of
   elements of its dimension "dim", from v if v is a dope, else as FlatSizes
   finds it (never v's MSIR length, which for elements under a byte is a
   number of bytes).  NIL after Abandon. *)

END ArrayExpr.
