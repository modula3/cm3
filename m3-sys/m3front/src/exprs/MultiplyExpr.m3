(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: MultiplyExpr.m3                                       *)
(* Last modified on Wed Feb 22 09:07:35 PST 1995 by kalsow     *)
(*      modified on Wed Nov 21 21:55:34 1990 by muller         *)

MODULE MultiplyExpr;

IMPORT Expr, ExprRep, Type, Int, LInt, Reel, EReel;
IMPORT SetExpr, IntegerExpr, ReelExpr, LReel, SetType, ErrType;
IMPORT MSIR, MSIRBuilder;
IMPORT Host, OverflowChk;

CONST
  cINT   = 0;
  cLINT  = 1;
  cREAL  = 2;
  cLONG  = 3;
  cEXTND = 4;
  cSET   = 5;

CONST

TYPE
  P = ExprRep.Tabc BRANDED "MultiplyExpr.T" OBJECT
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := RepTypeOf;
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
        compileMSIR  := CompileMSIR;
      END;

PROCEDURE New (a, b: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a := a;
    p.b := b;
    RETURN p;
  END New;

PROCEDURE TypeOf (p: P): Type.T =
  BEGIN
    RETURN Type.Base (Expr.TypeOf (p.a));
  END TypeOf;

PROCEDURE RepTypeOf (p: P): Type.T =
  BEGIN
    RETURN Type.Base (Expr.RepTypeOf (p.a));
  END RepTypeOf;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR ta, tb, range: Type.T;
  BEGIN
    Expr.TypeCheck (p.a, cs);
    Expr.TypeCheck (p.b, cs);
    ta := Type.Base (Expr.TypeOf (p.a));
    tb := Type.Base (Expr.TypeOf (p.b));
    IF    (tb = Int.T)   AND (ta = Int.T)   THEN
      p.class := cINT;
    ELSIF (tb = LInt.T)  AND (ta = LInt.T)  THEN
      p.class := cLINT;
    ELSIF (tb = Reel.T)  AND (ta = Reel.T)  THEN
      p.class := cREAL;
    ELSIF (tb = LReel.T) AND (ta = LReel.T) THEN
      p.class := cLONG;
    ELSIF (tb = EReel.T) AND (ta = EReel.T) THEN
      p.class := cEXTND;
    ELSIF (ta = ErrType.T) OR (tb = ErrType.T) THEN
      p.class := cINT; (* there's already an error *)
      ta := ErrType.T;
    ELSIF SetType.Split (ta, range) AND Type.IsEqual (ta, tb, NIL) THEN
      p.class := cSET;
    ELSE
      ta := Expr.BadOperands ("\'*\'", ta, tb);
      p.class := cINT;
    END;
    p.type := ta;
    IntegerExpr.CheckOverflow (IntegerExpr.Op.Multiply, p.a, p.b);
  END Check;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR a, b: MSIR.Value;  blk: MSIR.Block;
  BEGIN
    a := Expr.CompileMSIR (p.a);  IF a = NIL THEN RETURN NIL END;
    b := Expr.CompileMSIR (p.b);  IF b = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    CASE p.class OF
    | cINT, cLINT =>
        (* Operands are ZType (machine width); no width reconciliation needed. *)
        IF Host.doOverflowChk THEN
          RETURN OverflowChk.ArithMSIR (MSIR.Op.IMulOvf, a, b);
        END;
        RETURN MSIR.BuildIMul (blk, "", a, b);
    | cREAL, cLONG, cEXTND =>
        RETURN MSIR.BuildFMul (blk, "", a, b);
    | cSET =>
        IF MSIRBuilder.IsWideSet (MSIR.ValueType (a)) THEN
          RETURN MSIR.BuildSetIntersect (blk, "", a, b);
        END;
        RETURN MSIR.BuildIAnd (blk, "", a, b);
    ELSE
      MSIRBuilder.Abandon ("unsupported '*' class");
      RETURN NIL;
    END;
  END CompileMSIR;

PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2, e3: Expr.T;
  BEGIN
    e1 := Expr.ConstValue (p.a);
    e2 := Expr.ConstValue (p.b);
    e3 := NIL;
    IF    (e1 = NIL) OR (e2 = NIL)          THEN
    ELSIF IntegerExpr.Multiply (e1, e2, e3) THEN
    ELSIF ReelExpr.Multiply    (e1, e2, e3) THEN
    ELSIF SetExpr.Intersection (e1, e2, e3) THEN
    END;
    RETURN e3;
  END Fold;

BEGIN
END MultiplyExpr.
