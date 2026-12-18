(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Narrow.m3                                             *)
(* Last Modified On Wed Jun 29 17:29:43 PDT 1994 By kalsow     *)
(*      Modified On Sat Dec  8 00:54:20 1990 By muller         *)

MODULE Narrow;

IMPORT M3CG, CallExpr, Expr, ExprRep, Type, Error, TypeExpr;
IMPORT Procedure, ObjectType, Reff, Null, RefType;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;

PROCEDURE TypeOf (ce: CallExpr.T): Type.T =
  VAR t: Type.T;
  BEGIN
    IF TypeExpr.Split (ce.args[1], t)
      THEN RETURN t;
      ELSE RETURN Expr.TypeOf (ce.args[0]);
    END;
  END TypeOf;

PROCEDURE RepTypeOf (ce: CallExpr.T): Type.T =
  VAR t: Type.T;
  BEGIN
    IF TypeExpr.Split (ce.args[1], t)
      THEN RETURN t;
      ELSE RETURN Expr.RepTypeOf (ce.args[0]);
    END;
  END RepTypeOf;

PROCEDURE Check (ce: CallExpr.T;  <*UNUSED*> VAR cs: Expr.CheckState) =
  VAR dest: Type.T;  src := Expr.TypeOf (ce.args[0]);
  BEGIN
    IF NOT TypeExpr.Split (ce.args[1], dest) THEN
      Error.Msg ("NARROW: second argument must be a type");
      dest := src;
    END;

    IF NOT Type.IsAssignable (dest, src) THEN
      Error.Msg ("NARROW: types must be assignable");
    ELSIF ObjectType.Is (dest) OR Type.IsSubtype (dest, Reff.T) THEN
      (* ok *)
    ELSE (* untraced ref type *)
      Error.Msg ("NARROW: must be a traced reference or object type");
    END;

    ce.type := dest;
  END Check;

PROCEDURE Fold (ce: CallExpr.T): Expr.T =
  BEGIN
    RETURN Expr.ConstValue (ce.args[0]);
  END Fold;

PROCEDURE NoteWrites (ce: CallExpr.T) =
  BEGIN
    Expr.NoteWrite (ce.args[0]);
  END NoteWrites;

PROCEDURE TypeTestArgs (t: Type.T;  VAR cell: MSIR.Value;
                        VAR test: MSIR.TypeTest): BOOLEAN =
  (* t's typecell, and how a reference is tested against t (D33): by its
     typecode for a REF type; also by the runtime for an object or opaque
     type (when T is unrevealed <: REFANY, neither ObjectType.Is nor
     RefType.Is holds). *)
  BEGIN
    IF ObjectType.Is (t) THEN
      cell := MSIRBuilder.TypeLinkValueForObject (Type.GlobalUID (t));
    ELSE
      cell := MSIRBuilder.TypeLinkValueForRef (RefType.CellUID (t));
    END;
    IF cell = NIL THEN
      MSIRBuilder.Abandon ("NARROW: cannot get typecell");  RETURN FALSE;
    END;
    IF RefType.Is (t)
      THEN test := MSIR.TypeTest.Exact;
      ELSE test := MSIR.TypeTest.Subtype;
    END;
    RETURN TRUE;
  END TypeTestArgs;

PROCEDURE TypeTest (refVal: MSIR.Value;  t: Type.T): MSIR.Value =
  VAR cell: MSIR.Value;  test: MSIR.TypeTest;
  BEGIN
    IF NOT TypeTestArgs (t, cell, test) THEN RETURN NIL END;
    RETURN MSIR.BuildIstype (MSIRBuilder.CurrentBlock (), "", refVal, cell,
                             test, Type.GlobalUID (t));
  END TypeTest;

PROCEDURE Emit (refVal: MSIR.Value;  tlhs, trhs: Type.T): MSIR.Value =
  (* NARROW refVal, of type trhs, to tlhs: no check if trhs <: tlhs or tlhs
     has no typecode to test; otherwise fault (NarrowFailed) unless refVal
     is NIL or of type tlhs. *)
  VAR lhs_info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (tlhs, lhs_info);
    IF Type.IsSubtype (trhs, tlhs) THEN RETURN refVal END;
    IF (NOT ObjectType.Is (tlhs)) AND (NOT lhs_info.isTraced)
      AND NOT Type.IsEqual (tlhs, Null.T, NIL) THEN
      (* no typecode to test; but NULL (untraced too) is checked below *)
      RETURN refVal;
    END;
    IF Type.IsEqual (tlhs, Null.T, NIL) THEN
      (* only NIL narrows to NULL *)
      RETURN MSIRBuilder.EmitNarrow (refVal, NIL, MSIR.TypeTest.Null,
                                     Type.GlobalUID (tlhs),
                                     ORD (M3CG.RuntimeError.NarrowFailed),
                                     MSIRType.Translate (tlhs));
    END;
    VAR t := Type.Base (tlhs);  cell: MSIR.Value;  test: MSIR.TypeTest;
    BEGIN
      IF NOT TypeTestArgs (t, cell, test) THEN RETURN NIL END;
      (* the narrowed value has the destination type (D33) *)
      RETURN MSIRBuilder.EmitNarrow (refVal, cell, test, Type.GlobalUID (t),
                                     ORD (M3CG.RuntimeError.NarrowFailed),
                                     MSIRType.Translate (tlhs));
    END;
  END Emit;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    t    : Type.T;
    trhs := Expr.TypeOf (ce.args[0]);
    refVal : MSIR.Value;
  BEGIN
    EVAL TypeExpr.Split (ce.args[1], t);
    Type.Compile (t);
    t := Type.Base (t);
    refVal := Expr.Compile (ce.args[0]);
    IF refVal = NIL THEN RETURN NIL END;
    RETURN Emit (refVal, t, trhs);
  END Compile;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (2, 2, TRUE, FALSE, TRUE, NIL,
                                 TypeOf,
                                 RepTypeOf,
                                 CallExpr.NotAddressable,
                                 Check,
                                 Compile,
                                 NIL,
                                 Fold,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 NoteWrites);
    Procedure.DefinePredefined ("NARROW", Z, TRUE);
  END Initialize;

BEGIN
END Narrow.

