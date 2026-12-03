(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: AssignStmt.i3                                         *)
(* Last Modified On Tue Jun 20 15:23:26 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 11:26:34 PDT 1995 By ericv      *)
(*      Modified On Tue Mar 20 01:30:09 1990 By muller         *)

INTERFACE AssignStmt;

IMPORT Expr, Stmt, Target, Type, CG, MSIR;

PROCEDURE Parse (): Stmt.T;

PROCEDURE Check
  (tlhs: Type.T;  rhs: Expr.T;  VAR cs: Stmt.CheckState; IsError := FALSE);
(* Check that rhs is assignable to a variable of type tlhs. *)
(* Assignable types but Non-assignable value emits a warning, unless IsError. *)

PROCEDURE CheckStaticRTErrExec
  (tlhs: Type.T;  rhsExpr: Expr.T;  VAR cs: Stmt.CheckState;
   VAR Code: CG.RuntimeError; VAR Msg: TEXT; IsError := FALSE);
(* Like Check, but if a warning is produced for a runtime error that is
   statically inevitable whenever this code is executed, return the RT error
   Code # CG.RuntimeError.Unknown and a message text in Msg.*)

PROCEDURE PrepForEmit (tlhs: Type.T;  rhs: Expr.T;  initializing: BOOLEAN);
(* An alternative to calling Expr.Prep(rhs) before calling Emit() below,
   that tries to avoid unnecessary structure copying on assignments
   by passing the final destination to operations that can assign
   the result directly.  "initializing" is TRUE if the lhs is
   uninitialized storage (i.e. contains no user data). *)

PROCEDURE DoEmit
  (tlhs: Type.T;  rhs: Expr.T; lhs_align := Target.Byte; initializing: BOOLEAN);
(* tlhs is the repType. *)
(* emit code to assign  (s0.A).tlhs := rhs.
   Note that Emit assumes that TypeOf(rhs) is assignable to tlhs
   and that Expr.Prep(rhs) or preferably PrepForEmit(tlhs,rhs,initializing)
   has been called. *)

PROCEDURE EmitRTCheck (tlhs: Type.T;  rhs: Expr.T);
(* Emit code to evaluate "rhs" and generate any runtime 
   checks that would be needed if it were assigned to
   a value of type 'tlhs'.  Leave the rhs value on the stack.
   PRE: The CG stack is empty.
   PRE: TypeOf(rhs) is assignable to tlhs.
   PRE: Expr.Prep(rhs) has been called.
   PRE: 'tlhs' is not an open array type.  *)

PROCEDURE EmitRTCheckMSIR (tlhs: Type.T;  rhs: Expr.T;
                           rhsVal: MSIR.Value): MSIR.Value;
(* As EmitRTCheck, for MSIR: given rhsVal, the compiled "rhs", emit the
   runtime checks needed to assign it to a value of type 'tlhs' (an ordinal's
   range, a reference's implicit NARROW, a nested procedure's assignability).
   Return the checked value, or NIL if the procedure was abandoned. *)

PROCEDURE EmitShapeChecksMSIR (tlhs: Type.T;  rhs: Expr.T;
                               lhsPtr, rhsVal: MSIR.Value);
(* As the shape checks of an array assignment (GenOpenArrayRTShapeChecks):
   rhsVal, the compiled array "rhs", is assigned to a location of rep type
   'tlhs' at address lhsPtr.  At each level where either is open, fault
   (IncompatibleArrayShape) unless the lengths are equal.  lhsPtr, the dope
   of an open 'tlhs', may be NIL if 'tlhs' is not open. *)

PROCEDURE CopyPaddedMSIR (tlhs, trhs: Type.T;  lhsPtr, rhsVal: MSIR.Value);
(* Copy rhsVal, of type trhs, to lhsPtr, of type tlhs, where one is an open
   array and the other a fixed array whose rows of elements under a byte
   are padded (ArrayType.LayoutsDiffer): each element where its own layout
   puts it.  The shapes are already checked.  MSIR only: the CG walk
   cannot (#1522). *)

PROCEDURE FixedArrayValueMSIR (tlhs: Type.T;  rhs: Expr.T;
                               rhsVal: MSIR.Value): MSIR.Value;
(* rhsVal, the compiled array "rhs", as a value of the fixed array type
   'tlhs' it is assigned to: its shape is checked (EmitShapeChecksMSIR) and,
   if it is an open array, its elements are loaded.  NIL if the procedure
   was abandoned. *)

PROCEDURE DoGenRTAbort (Code: CG.RuntimeError): BOOLEAN;
(* Does Code create runtime errors? *)

END AssignStmt.
