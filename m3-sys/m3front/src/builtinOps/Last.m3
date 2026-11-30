(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Last.m3                                               *)
(* Last Modified On Mon Sep 26 09:15:29 PDT 1994 By kalsow     *)
(*      Modified On Fri Dec 21 01:34:18 1990 By muller         *)

MODULE Last;

IMPORT CG, CallExpr, Expr, Type, Procedure, First, ArrayType;
IMPORT TypeExpr, IntegerExpr, EnumExpr, Int, LInt, ArrayExpr;
IMPORT Reel, LReel, EReel, ReelExpr, Target, TInt;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;

PROCEDURE Check (ce: CallExpr.T;  <*UNUSED*> VAR cs: Expr.CheckState) =
  BEGIN
    First.DoCheck ("LAST", ce);
  END Check;

(* The index type of the array e as it is represented: NIL if that is an
   open array, whose length is in its dope.  An array constructor of an
   open array type whose length is known is represented as a fixed array,
   with no dope. *)
PROCEDURE RepIndex (e: Expr.T): Type.T =
  VAR index, element: Type.T;
  BEGIN
    IF ArrayType.Split (Expr.RepTypeOf (e), index, element) THEN
      RETURN index;
    END;
    RETURN NIL;
  END RepIndex;

PROCEDURE Prep (ce: CallExpr.T) =
  VAR
    e := ce.args[0];
    t, index, element: Type.T;
  BEGIN
    IF NOT TypeExpr.Split (e, t) THEN t := Expr.TypeOf (e) END;
    Type.Compile (t);
    IF ArrayType.Split (t, index, element) THEN
      t := index;
      IF (t = NIL) THEN t := RepIndex (e) END;
    END;
 
    IF (t = NIL) THEN (* open array *)
      Expr.Prep (e);
    END;
  END Prep;

PROCEDURE Compile (ce: CallExpr.T) =
  VAR
    e := ce.args[0];
    t, index, element: Type.T;
    min, max: Target.Int;
  BEGIN
    IF NOT TypeExpr.Split (e, t) THEN t := Expr.TypeOf (e) END;
    IF ArrayType.Split (t, index, element) THEN
      t := index;
      IF (t = NIL) THEN t := RepIndex (e) END;
    END;
 
    IF (t = NIL) THEN (* open array *)
      Expr.Compile (e);
      CG.Open_size (0);
      CG.Load_integer (Target.Integer.cg_type, TInt.One);
      CG.Subtract (Target.Integer.cg_type);
    ELSIF Type.GetBounds (t, min, max) THEN (* ordinal type *)
      IF Type.IsSubtype (t, LInt.T)
        THEN CG.Load_integer (Target.Longint.cg_type, max);
        ELSE CG.Load_integer (Target.Integer.cg_type, max);
      END;
    ELSIF Type.IsEqual (t, Reel.T, NIL) THEN
      CG.Load_float (Target.Real.max);
    ELSIF Type.IsEqual (t, LReel.T, NIL) THEN
      CG.Load_float (Target.Longreal.max);
    ELSIF Type.IsEqual (t, EReel.T, NIL) THEN
      CG.Load_float (Target.Extended.max);
    ELSE
      <* ASSERT FALSE *>
    END;
  END Compile;

PROCEDURE Fold (ce: CallExpr.T): Expr.T =
  VAR t, index, elem: Type.T;  e: Expr.T;  min, max: Target.Int;
  BEGIN
    e := ce.args[0];
    IF TypeExpr.Split (e, t) THEN RETURN LastOfType (t) END;
    t := Expr.TypeOf (e);
    IF NOT ArrayType.Split (t, index, elem) THEN RETURN NIL END;
    IF (index = NIL) THEN
      (* LAST (open array value) => try for constant open array *)
      e := Expr.ConstValue (e);
      IF (e = NIL) THEN RETURN NIL END;
      IF ArrayExpr.GetBounds (e, min, max) (* Array constructor. *)
        THEN RETURN IntegerExpr.New (Int.T, max);
        ELSE RETURN NIL;
      END;
    END;
    RETURN LastOfType (t);
  END Fold;

PROCEDURE LastOfType (t: Type.T): Expr.T =
  VAR min, max: Target.Int;   elem, t_base: Type.T;
  BEGIN
    IF ArrayType.Split (t, t, elem) AND (t = NIL) THEN
      RETURN NIL;
    END;
    t_base:= Type.Base (t);
    IF Type.GetBounds (t, min, max) THEN
      IF t_base = Int.T OR t_base = LInt.T
        THEN RETURN IntegerExpr.New (t_base, max);
        ELSE RETURN EnumExpr.New (t, max);
      END;
    ELSIF t_base = Reel.T THEN
      RETURN ReelExpr.New (Target.Real.max);
    ELSIF t_base = LReel.T THEN
      RETURN ReelExpr.New (Target.Longreal.max);
    ELSIF t_base = EReel.T THEN
      RETURN ReelExpr.New (Target.Extended.max);
    ELSE
      RETURN NIL;
    END;
  END LastOfType;

PROCEDURE LastMSIR (ce: CallExpr.T): MSIR.Value =
  VAR
    e              := ce.args[0];
    t, index, elt  : Type.T;
    min, max       : Target.Int;
    mt             : MSIR.T;
    oa             : MSIR.Value;
    sz             : MSIR.Value;
    one            : MSIR.Value;
    info           : Type.Info;
  BEGIN
    IF NOT TypeExpr.Split (e, t) THEN t := Expr.TypeOf (e) END;
    IF ArrayType.Split (t, index, elt) THEN t := index END;
    IF t = NIL THEN
      (* open array: LAST = OpenArraySize(oa,0) - 1 *)
      oa := Expr.CompileMSIR (e);
      IF oa = NIL THEN RETURN NIL END;
      mt  := MSIRType.Translate (Int.T);
      IF mt = NIL THEN MSIRBuilder.Abandon ("LAST: cannot translate INTEGER"); RETURN NIL END;
      (* CONST open arrays compile to FixedArray in MSIR (size known at compile time).
         Extract element count from the type; LAST = count - 1. *)
      IF MSIR.Kind (MSIR.ValueType (oa)) = MSIR.TypeKind.FixedArray THEN
        RETURN MSIR.ConstInt (mt, MSIR.FixedArrayLen (MSIR.ValueType (oa)) - 1);
      END;
      sz  := MSIR.BuildOpenArraySize (MSIRBuilder.CurrentBlock (), "", oa, 0);
      one := MSIR.ConstInt (MSIR.ValueType (sz), 1);
      RETURN MSIR.BuildISub (MSIRBuilder.CurrentBlock (), "", sz, one);
    END;
    mt := MSIRType.Translate (Type.Base (t));
    IF mt = NIL THEN MSIRBuilder.Abandon ("LAST: unsupported type"); RETURN NIL END;
    EVAL Type.CheckInfo (Type.Base (t), info);
    CASE info.class OF
    | Type.Class.Real     => RETURN MSIR.ConstFloat (mt, Target.Real.max);
    | Type.Class.Longreal => RETURN MSIR.ConstFloat (mt, Target.Longreal.max);
    | Type.Class.Extended => RETURN MSIR.ConstFloat (mt, Target.Extended.max);
    ELSE (* fall through to ordinal-bounds path *)
    END;
    mt := MSIRType.Translate (Type.Base (t));
    IF mt = NIL THEN MSIRBuilder.Abandon ("LAST: unsupported type"); RETURN NIL END;
    IF NOT Type.GetBounds (t, min, max) THEN
      MSIRBuilder.Abandon ("LAST: cannot get bounds");  RETURN NIL
    END;
    RETURN MSIR.ConstIntT (mt, max);
  END LastMSIR;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (1, 1, TRUE, FALSE, FALSE, NIL,
                                 First.TypeOf,
                                 First.TypeOf,
                                 CallExpr.NotAddressable,
                                 Check,
                                 Prep,
                                 Compile,
                                 CallExpr.NoLValue,
                                 CallExpr.NoLValue,
                                 CallExpr.PrepNoBranch,
                                 CallExpr.NoBranch,
                                 Fold,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    CallExpr.SetMethodMSIR (Z, LastMSIR);
    Procedure.DefinePredefined ("LAST", Z, TRUE);
  END Initialize;

BEGIN
END Last.
