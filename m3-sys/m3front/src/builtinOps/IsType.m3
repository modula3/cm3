(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: IsType.m3                                             *)
(* Last Modified On Tue May  3 16:31:06 PDT 1994 By kalsow     *)
(*      Modified On Sat Dec  8 00:54:22 1990 By muller         *)

MODULE IsType;

IMPORT CallExpr, Expr, ExprRep, Type, Error, TypeExpr, Reff;
IMPORT Procedure, Bool, ObjectType, Null, Target;
IMPORT MSIR, MSIRBuilder, Narrow;

VAR Z: CallExpr.MethodList;

PROCEDURE Check (ce: CallExpr.T;  <*UNUSED*> VAR cs: Expr.CheckState) =
  VAR t, u: Type.T;
  BEGIN
    IF  NOT TypeExpr.Split (ce.args[1], t) THEN
      Error.Msg ("ISTYPE: second argument must be a type");
      t := Expr.TypeOf (ce.args[0]);
    END;
    t := Type.Base (t);
    u := Expr.TypeOf (ce.args[0]);

    IF NOT Type.IsAssignable (t, u) THEN
      Error.Msg ("ISTYPE: types must be assignable");
    ELSIF ObjectType.Is (t) OR Type.IsSubtype (t, Reff.T) THEN
      (* ok *)
    ELSE (* untraced ref type *)
      Error.Msg ("ISTYPE: must be a traced reference or object type");
    END;

    ce.type := Bool.T;
  END Check;

PROCEDURE CompileWide (ce: CallExpr.T): MSIR.Value =
  (* ISTYPE yields a BOOLEAN: widen its i1 to ZType (machine width), as =, #
     and the other BOOLEAN-valued expressions do, so that comparing it with
     another BOOLEAN (an i64) verifies (B46: m3tk M3CExpValue.Eval). *)
  VAR r := Compile (ce);
  BEGIN
    IF r # NIL AND MSIR.Kind (MSIR.ValueType (r)) = MSIR.TypeKind.I1 THEN
      r := MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", r,
                           MSIR.TI (Target.Integer.size));
    END;
    RETURN r;
  END CompileWide;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    e          := ce.args[0];
    t, u       : Type.T;
    refVal     : MSIR.Value;
    blk        : MSIR.Block;
  BEGIN
    IF NOT TypeExpr.Split (ce.args[1], t) THEN t := Expr.TypeOf (e) END;
    Type.Compile (t);
    t := Type.Base (t);
    u := Expr.TypeOf (e);
    refVal := Expr.Compile (e);
    IF refVal = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    IF Type.IsSubtype (u, t) THEN
      RETURN MSIR.ConstInt (MSIR.TI1 (), 1);
    END;
    IF Type.IsEqual (t, Null.T, NIL) THEN
      RETURN MSIR.BuildIstype (blk, "", refVal, NIL, MSIR.TypeTest.Null,
                               Type.GlobalUID (t));
    END;
    RETURN Narrow.TypeTest (refVal, t);
  END Compile;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (2, 2, TRUE, FALSE, TRUE, Bool.T,
                                 NIL, NIL,
                                 CallExpr.NotAddressable,
                                 Check,
                                 CompileWide,
                                 NIL,
                                 CallExpr.NoValue, (* fold *)
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    Procedure.DefinePredefined ("ISTYPE", Z, TRUE);
  END Initialize;

BEGIN
END IsType.
