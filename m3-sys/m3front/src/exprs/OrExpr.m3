(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: OrExpr.m3                                             *)
(* Last modified on Fri Jul  8 09:48:43 PDT 1994 by kalsow     *)
(*      modified on Thu Nov 29 03:32:03 1990 by muller         *)

MODULE OrExpr;

IMPORT Expr, ExprRep, Type, Bool, EnumExpr, Target, TInt;
IMPORT MSIR, MSIRBuilder;

TYPE
  P = ExprRep.Tab BRANDED "OrExpr.P" OBJECT
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckAB;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        note_write   := ExprRep.NotWritable;
        exprAlign    := ExprRep.ExprBoolAlign;
        compileMSIR  := CompileMSIR;
      END;

PROCEDURE New (a, b: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a       := a;
    p.b       := b;
    p.type    := Bool.T;
    p.repType := Bool.T;
    RETURN p;
  END New;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR ta, tb: Type.T;
  BEGIN
    Expr.TypeCheck (p.a, cs);
    Expr.TypeCheck (p.b, cs);
    ta := Type.Base (Expr.TypeOf (p.a));
    tb := Type.Base (Expr.TypeOf (p.b));
    IF (ta # Bool.T) OR (tb # Bool.T) THEN
      p.type := Expr.BadOperands ("OR", ta, tb);
    END;
  END Check;

PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2: Expr.T; i1, i2: Target.Int; t1, t2: Type.T;  z1, z2: INTEGER;
  BEGIN
    e1 := Expr.ConstValue (p.a);
    e2 := Expr.ConstValue (p.b);
    IF (e1 = NIL) OR (e2 = NIL)
      OR (NOT EnumExpr.Split (e1, i1, t1))
      OR (NOT EnumExpr.Split (e2, i2, t2))
      OR (Type.Base (t1) # Bool.T)
      OR (Type.Base (t2) # Bool.T)
      OR (NOT TInt.ToInt (i1, z1))
      OR (NOT TInt.ToInt (i2, z2)) THEN
      RETURN NIL;
    ELSE
      RETURN Bool.Map[(ORD (TRUE) = z1) OR (ORD (TRUE) = z2)];
    END;
  END Fold;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR
    condA, condB: MSIR.Value;
    slot:         MSIR.Value;
    rhsBlock:     MSIR.Block;
    mergeBlock:   MSIR.Block;
    boolT:        MSIR.T;
  BEGIN
    boolT    := MSIR.TI (Target.Integer.size);
    slot     := MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", boolT);
    MSIR.BuildStore (MSIRBuilder.CurrentBlock (), MSIR.ConstInt(boolT, 1), slot);
    condA    := Expr.CompileMSIR (p.a);
    IF condA = NIL THEN RETURN NIL END;
    rhsBlock   := MSIRBuilder.NewBlock ("or.rhs");
    mergeBlock := MSIRBuilder.NewBlock ("or.merge");
    MSIR.BuildCondBr (MSIRBuilder.CurrentBlock (), condA,
                      mergeBlock, ARRAY OF MSIR.Value{},
                      rhsBlock,   ARRAY OF MSIR.Value{});
    MSIRBuilder.SetCurrentBlock (rhsBlock);
    condB := Expr.CompileMSIR (p.b);
    IF condB = NIL THEN RETURN NIL END;
    IF NOT MSIR.Equal (MSIR.ValueType (condB), boolT) THEN
      condB := MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", condB, boolT);
    END;
    MSIR.BuildStore (MSIRBuilder.CurrentBlock (), condB, slot);
    MSIR.BuildBr (MSIRBuilder.CurrentBlock (), mergeBlock, ARRAY OF MSIR.Value{});
    MSIRBuilder.SetCurrentBlock (mergeBlock);
    RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", boolT, slot);
  END CompileMSIR;

BEGIN
END OrExpr.
