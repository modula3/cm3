(* -----------------------------------------------------------------------1- *)
(* File ArrayExpr.i3                                                         *)
(* Modula-3 source code.                                                     *)
(* Copyright 2020, 2021, Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *) 
(* -----------------------------------------------------------------------2- *)

INTERFACE ArrayExpr;
(* An array constructor. *) 

IMPORT Type, Expr, Target, M3CG, MSIR;

PROCEDURE New
  (type: Type.T; args: Expr.List; dots: BOOLEAN): Expr.T;
(* PRE: type is a fixed or open array type. *)

PROCEDURE NoteNested (constr: Expr.T);
(* PRE: constr is an array constructor that has not been checked. *)
(* Mark constr as nested (ArrayExpr nested inside an ArrayExpr, directly,
   except for a possible ConsExpr in between.  In particular, must not
   be accessed by the outer ArrayExpr through a named constant. *)

PROCEDURE NoteTargetType (expr: Expr.T; type: Type.T);
(* PRE: If expr is an array constructor, it is top-level.
   If so, arrange for it to be compiled having type 'type'. *)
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

PROCEDURE ConstArray (constExpr: Expr.T): MSIR.Value;
(* A new private constant global of the current MSIR unit that holds the
   constant constExpr, an array constructor (possibly under a ConsExpr).
   Returns a pointer to it, suitable as an lvalue, or NIL after Abandon.
   Constant keeps one for each named constant. *)

PROCEDURE ConstDope (constExpr: Expr.T;  type: Type.T;
                     image: MSIR.Value): MSIR.Value;
(* For a constant of the open array type "type", with the value constExpr,
   whose elements are at image (ConstArray's):
   the address of a dope {elements, NUMBER ...} over them, a new one each
   time.  It is constant data, as are the elements, unless these are under a
   byte in rows that must be repacked, as ArrayType.FlatData does. *)

END ArrayExpr.
