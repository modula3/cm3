(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: DivExpr.m3                                            *)
(* Last modified on Wed Feb 22 09:01:01 PST 1995 by kalsow     *)
(*      modified on Thu Nov 29 03:31:09 1990 by muller         *)

MODULE DivExpr;

IMPORT M3CG, Expr, ExprRep, Type, Int, LInt, IntegerExpr, TInt, Target;
IMPORT MSIR, MSIRBuilder;
IMPORT Host, OverflowChk;

TYPE
  P = ExprRep.Tab BRANDED "DivExpr.P" OBJECT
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
    p.type := NIL;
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
    IF (ta = Int.T) AND (tb = Int.T) THEN
      p.type := Int.T;
    ELSIF (ta = LInt.T) AND (tb = LInt.T) THEN
      p.type := LInt.T;
    ELSE
      p.type := Expr.BadOperands ("DIV", ta, tb);
    END;
    p.repType := p.type;
    IF IntegerExpr.IsMinusOne (p.b) THEN
      (* x DIV -1 = -x *)
      IntegerExpr.CheckOverflow (IntegerExpr.Op.Negate, p.a, NIL);
    END;
  END Check;

PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2, e3: Expr.T;
  BEGIN
    e1 := Expr.ConstValue (p.a);
    e2 := Expr.ConstValue (p.b);
    e3 := NIL;
    IF IntegerExpr.Div (e1, e2, e3) THEN END;
    RETURN e3;
  END Fold;

PROCEDURE MayOverflow (a, b: Expr.T;  t: M3CG.Type): BOOLEAN =
  VAR first, amin, amax, bmin, bmax: Target.Int;
  BEGIN
    IF    t = Target.Integer.cg_type THEN first := Target.Integer.min;
    ELSIF t = Target.Longint.cg_type THEN first := Target.Longint.min;
    ELSE  RETURN FALSE;
    END;
    Expr.GetBounds (a, amin, amax);
    Expr.GetBounds (b, bmin, bmax);
    RETURN TInt.LE (amin, first)
       AND TInt.LE (bmin, TInt.MOne) AND TInt.LE (TInt.MOne, bmax);
  END MayOverflow;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR a, b: MSIR.Value;  blk: MSIR.Block;
  BEGIN
    IF (p.type # Int.T) AND (p.type # LInt.T) THEN
      MSIRBuilder.Abandon ("non-integer DIV");
      RETURN NIL;
    END;
    a := Expr.CompileMSIR (p.a);  IF a = NIL THEN RETURN NIL END;
    b := Expr.CompileMSIR (p.b);  IF b = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    (* Operands are ZType (machine width); no width reconciliation needed.
       FIRST DIV -1 aborts with -OverflowChk, and otherwise wraps around
       where the bounds allow it. *)
    IF Host.doOverflowChk THEN
      OverflowChk.CheckDivMSIR (a, b);
      blk := MSIRBuilder.CurrentBlock ();
    ELSIF MayOverflow (p.a, p.b, Type.CGType (p.type)) THEN
      RETURN CompileWrappedMSIR (a, b, div := TRUE);
    END;
    RETURN MSIR.BuildIDiv (blk, "", a, b);
  END CompileMSIR;

PROCEDURE CompileWrappedMSIR (a, b: MSIR.Value;  div: BOOLEAN): MSIR.Value =
  (* Divide by b + 2*m, m = ORD (b = -1), which is 1 when b = -1: a MOD 1 =
     0 is then right, and the quotient a DIV 1 = a is negated (wrapping
     around) where m = 1. *)
  VAR
    t   := MSIR.ValueType (a);
    blk := MSIRBuilder.CurrentBlock ();
    m   := MSIR.BuildZExt (blk, "", MSIR.BuildICmp (blk, "", MSIR.CmpPred.Eq,
                                                    b, MSIR.ConstInt (t, -1)), t);
    d   := MSIR.BuildIAdd (blk, "", MSIR.BuildIAdd (blk, "", b, m), m);
  BEGIN
    IF NOT div THEN RETURN MSIR.BuildIMod (blk, "", a, d) END;
    RETURN MSIR.BuildIAdd (blk, "",
             MSIR.BuildIXor (blk, "", MSIR.BuildIDiv (blk, "", a, d),
                             MSIR.BuildISub (blk, "", MSIR.ConstInt (t, 0), m)),
             m);
  END CompileWrappedMSIR;

BEGIN
END DivExpr.
