(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: ModExpr.m3                                            *)
(* Last modified on Thu Dec 15 14:01:22 PST 1994 by kalsow     *)
(*      modified on Thu Nov 29 03:31:49 1990 by muller         *)

MODULE ModExpr;

IMPORT Expr, ExprRep, Type, Int, LInt, IntegerExpr, Target;
IMPORT Reel, LReel, EReel, ReelExpr, DivExpr, TInt, TFloat;
IMPORT MSIR, MSIRBuilder;

TYPE
  Class = { cINT, cLINT, cREAL, cLONG, cEXTND, cERR };

CONST
  FloatZero = ARRAY [Class.cREAL .. Class.cEXTND] OF Target.Float {
                TFloat.ZeroR, TFloat.ZeroL, TFloat.ZeroX };

TYPE
  P = ExprRep.Tab BRANDED "ModExpr.P" OBJECT
        class: Class;
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := RepTypeOf;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckAB;
        getBounds    := GetBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        note_write   := ExprRep.NotWritable;
        compile      := Compile;
      END;

PROCEDURE New (a, b: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a       := a;
    p.b       := b;
    p.type    := Int.T (*May be changed by Check.*);
    p.repType := Int.T (*May be changed by Check.*);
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
  VAR ta, tb: Type.T;
  BEGIN
    Expr.TypeCheck (p.a, cs);
    Expr.TypeCheck (p.b, cs);
    ta := Type.Base (Expr.TypeOf (p.a));
    tb := Type.Base (Expr.TypeOf (p.b));
    IF    (ta = Int.T)   AND (tb = Int.T)   THEN
      p.class := Class.cINT;
    ELSIF (ta = LInt.T)  AND (tb = LInt.T)  THEN
      p.class := Class.cLINT;
    ELSIF (ta = Reel.T)  AND (tb = Reel.T)  THEN
      p.class := Class.cREAL;
    ELSIF (ta = LReel.T) AND (tb = LReel.T) THEN
      p.class := Class.cLONG;
    ELSIF (ta = EReel.T) AND (tb = EReel.T) THEN
      p.class := Class.cEXTND;
    ELSE p.class := Class.cERR;  ta := Int.T;
      ta := Expr.BadOperands ("MOD", ta, tb);
    END;
    p.type := ta;
    p.repType := ta;
  END Check;

PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2, e3: Expr.T;
  BEGIN
    e1 := Expr.ConstValue (p.a);
    e2 := Expr.ConstValue (p.b);
    e3 := NIL;
    IF    (e1 = NIL) OR (e2 = NIL)     THEN
    ELSIF IntegerExpr.Mod (e1, e2, e3) THEN
    ELSIF ReelExpr.Mod    (e1, e2, e3) THEN
    END;
    RETURN e3;
  END Fold;

PROCEDURE GetBounds (p: P;  VAR min, max: Target.Int) =
  VAR tmin, tmax, min_b, max_b: Target.Int;
  BEGIN
    IF (p.class = Class.cINT) OR (p.class = Class.cLINT) THEN
      EVAL Type.GetBounds (p.type, tmin, tmax);
      Expr.GetBounds (p.b, min_b, max_b);
      IF TInt.LT (min_b, TInt.Zero) OR TInt.LT (max_b, TInt.Zero) THEN
        ExprRep.NoBounds (p, min, max);
      ELSE
        min := TInt.Zero;
        IF NOT TInt.Subtract (max_b, TInt.One, max)
          OR TInt.LT (max, tmin) OR TInt.LT (tmax, max) THEN
          max := tmax;
        END;
      END;
    ELSE
      ExprRep.NoBounds (p, min, max);
    END;
  END GetBounds;

PROCEDURE Compile (p: P): MSIR.Value =
  VAR a, b: MSIR.Value;  blk: MSIR.Block;
  BEGIN
    a := Expr.Compile (p.a);  IF a = NIL THEN RETURN NIL END;
    b := Expr.Compile (p.b);  IF b = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    (* Operands are ZType/float (uniform width); no width reconciliation needed. *)
    IF (p.class = Class.cINT) OR (p.class = Class.cLINT) THEN
      IF DivExpr.MayOverflow (p.a, p.b, Type.CGType (p.type)) THEN
        (* FIRST MOD -1 is 0 *)
        RETURN DivExpr.CompileWrapped (a, b, div := FALSE);
      END;
      RETURN MSIR.BuildIMod (blk, "", a, b);
    ELSE
      (* Floating point: x MOD y == x - y * FLOOR (x / y).  The floor is
         taken in floating point, so it does not overflow however large the
         quotient.  FLOOR's result is an INTEGER, whose zero has no sign, but
         fpfloor may give -0.0: adding 0.0 makes that 0.0, and changes
         nothing else.  It decides the sign of -0.0 MOD y for a positive y. *)
      VAR q  := MSIR.BuildFDiv (blk, "", a, b);
          fl := MSIR.BuildFAdd (blk, "", MSIR.BuildFPFloor (blk, "", q),
                  MSIR.ConstFloat (MSIR.ValueType (q), FloatZero[p.class]));
          pr := MSIR.BuildFMul (blk, "", b, fl);
      BEGIN
        RETURN MSIR.BuildFSub (blk, "", a, pr);
      END;
    END;
  END Compile;

BEGIN
END ModExpr.

