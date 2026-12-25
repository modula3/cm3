(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: UserProc.i3                                           *)
(* Last Modified On Fri Jul 20 11:35:15 1990 By muller         *)
(*      Modified On Wed Jun 28 12:54:58 1989 By kalsow         *)

INTERFACE UserProc;

IMPORT CallExpr, CG, Expr, Value;

VAR (*READONLY*) Methods: CallExpr.MethodList;

PROCEDURE Initialize ();
PROCEDURE IsProcedureLiteral (e: Expr.T;  VAR proc: Value.T): BOOLEAN;

(* Closures.  A nested procedure passed as an actual is a closure, and a
   closure may be passed on but not assigned (2.3.1) nor LOOPHOLEd to a
   type that is not a procedure type: either is a checked runtime error. *)

PROCEDURE ClosureSource (e: Expr.T): Expr.T;
(* e, a value of a procedure type, less every LOOPHOLE around it to a
   procedure type of an operand of a procedure type: such a LOOPHOLE
   carries a closure as it is. *)

PROCEDURE IsNestedConstant (e: Expr.T;  VAR proc: Value.T): BOOLEAN;
(* TRUE iff ClosureSource (e) names a nested procedure, returned in proc:
   a closure where one is refused is then a static warning, and a fault. *)

TYPE ClosureCheck = {None, Conditional, Fail};

PROCEDURE ClosureCheckKind (e: Expr.T): ClosureCheck;
(* The check e, a value of a procedure type, needs where a closure is
   refused: Fail if it is a nested procedure (IsNestedConstant),
   Conditional if it could hold a closure (ClosureSource (e) is a value
   formal of procedure type, Variable.HasClosure), else None.  None too
   when narrow checks are off (Host.doNarrowChk). *)

PROCEDURE EmitClosureFault (v: CG.Val);
(* Fault with CG.RuntimeError.NarrowFailed if the procedure value v is a
   closure.  PRE: the CG stack is empty. *)

END UserProc.
