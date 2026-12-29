(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: ModExpr.m3                                            *)
(* Last modified on Thu Dec 15 14:01:22 PST 1994 by kalsow     *)
(*      modified on Thu Nov 29 03:31:49 1990 by muller         *)

MODULE ModExpr;

IMPORT CG, Expr, ExprRep, Type, Int, LInt, IntegerExpr, Target;
IMPORT Reel, LReel, EReel, ReelExpr, DivExpr, TInt, TFloat;

TYPE
  Class = { cINT, cLINT, cREAL, cLONG, cEXTND, cERR };

CONST
  CGType = ARRAY [Class.cREAL .. Class.cEXTND] OF CG.Type {
             CG.Type.Reel, CG.Type.LReel, CG.Type.XReel};
  Precision = ARRAY [Class.cREAL .. Class.cEXTND] OF Target.Precision {
             Target.Precision.Short, Target.Precision.Long,
             Target.Precision.Extended };

TYPE
  P = ExprRep.Tab BRANDED "ModExpr.P" OBJECT
        class: Class;
        tmp1 : CG.Var;  (* floating point: x *)
        tmp2 : CG.Var;  (* y *)
        tmp3 : CG.Var;  (* FLOOR (x / y) *)
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := RepTypeOf;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        prep         := Prep;
        compile      := Compile;
        prepLV       := ExprRep.NotLValue;
        compileLV    := ExprRep.NotLValueBool;
        prepBR       := ExprRep.NotBoolean;
        compileBR    := ExprRep.NotBoolean;
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckAB;
        getBounds    := GetBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        prepLiteral  := ExprRep.NoPrepLiteral;
        genLiteral   := ExprRep.NoLiteral;
        note_write   := ExprRep.NotWritable;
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
    p.tmp1    := NIL;
    p.tmp2    := NIL;
    p.tmp3    := NIL;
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

PROCEDURE Prep (p: P) =
  VAR cg_type: CG.Type;  sz, align: INTEGER;  info: Type.Info;
  BEGIN
    Expr.Prep (p.a);
    Expr.Prep (p.b);
    IF (p.class # Class.cINT) AND (p.class # Class.cLINT) THEN
      (* floating point: x MOD y == x - y * FLOOR (x / y)  *)
      EVAL Type.CheckInfo (p.a.type, info);
      sz := info.size;
      align := info.alignment;
      cg_type := CGType [p.class];

      Expr.Compile (p.a);
      p.tmp1 := CG.Declare_temp (sz, align, cg_type, in_memory := FALSE);
      CG.Store (p.tmp1, 0, sz, align, cg_type);

      Expr.Compile (p.b);
      p.tmp2 := CG.Declare_temp (sz, align, cg_type, in_memory := FALSE);
      CG.Store (p.tmp2, 0, sz, align, cg_type);

      p.tmp3 := CG.Declare_temp (sz, align, cg_type, in_memory := FALSE);
      CG.Load (p.tmp1, 0, sz, align, info.addr_align, cg_type);
      CG.Load (p.tmp2, 0, sz, align, info.addr_align, cg_type);
      CG.Divide (cg_type);
      CG.Store (p.tmp3, 0, sz, align, cg_type);
      FloorTemp (p.tmp3, sz, align, info.addr_align, p.class);
    END;
  END Prep;

PROCEDURE FloorTemp (q: CG.Var;  sz, align, addr_align: INTEGER;
                     class: [Class.cREAL .. Class.cEXTND]) =
  (* q := FLOOR (q) as a floating-point number, whatever q's magnitude.
     M3CG has only conversions to integers, so convert to a LONGINT and back
     if ABS (q) < 2^63.  Any other REAL, LONGREAL or binary64 EXTENDED is an
     integer already, an infinity or a NaN, and stays as it is.  (Most are
     integers from 2^52, but an x87 may hold q with more bits than its type
     has.)
     A binary128 EXTENDED may have a fraction up to 2^112.  Below that, split
     it at bit 56 into two parts that a LONGINT holds. *)
  CONST Split = 56;
  VAR
    t     := CGType [class];
    int   := Target.Longint.cg_type;
    wide  := (class = Class.cEXTND) AND (Target.Extended.size = 128);
    limit := 63;
    high  : CG.Var := NIL;
    skip  := CG.Next_label ();

  PROCEDURE Load (v: CG.Var) =
    BEGIN
      CG.Load (v, 0, sz, align, addr_align, t);
    END Load;

  PROCEDURE LoadPower (n: INTEGER) =
    BEGIN
      CG.Load_float (PowerOfTwo (n, Precision [class]));
    END LoadPower;

  BEGIN
    IF wide THEN limit := 2 * Split END;
    Load (q);
    CG.Abs (t);
    LoadPower (limit);
    CG.Compare (t, CG.Cmp.LT);   (* FALSE for a NaN *)
    CG.If_false (skip, CG.Never);

    IF wide THEN
      (* high := the multiple of 2^56 next to q towards zero;  q := q - high.
         Both are exact. *)
      high := CG.Declare_temp (sz, align, t, in_memory := FALSE);
      Load (q);
      LoadPower (Split);
      CG.Divide (t);
      CG.Cvt_int (t, int, CG.Cvt.Trunc);
      CG.Cvt_float (int, t);
      LoadPower (Split);
      CG.Multiply (t);
      CG.Store (high, 0, sz, align, t);
      Load (q);
      Load (high);
      CG.Subtract (t);
      CG.Store (q, 0, sz, align, t);
    END;

    Load (q);
    CG.Cvt_int (t, int, CG.Cvt.Floor);
    CG.Cvt_float (int, t);
    IF wide THEN
      Load (high);
      CG.Add (t);
      CG.Free_temp (high);
    END;
    CG.Store (q, 0, sz, align, t);
    CG.Set_label (skip);
  END FloorTemp;

PROCEDURE PowerOfTwo (n: INTEGER;  pre: Target.Precision): Target.Float =
  VAR f: Target.Float;  ok := TFloat.FloatI (TInt.One, pre, f);
  BEGIN
    FOR i := 1 TO n DO  ok := ok AND TFloat.Add (f, f, f);  END;
    <*ASSERT ok*>
    RETURN f;
  END PowerOfTwo;

PROCEDURE Compile (p: P; StaticOnly: BOOLEAN) =
  VAR
    cg_type: CG.Type;
    info: Type.Info;
    sz, align: INTEGER;
    e1, e2, e3: Expr.T;
    divisor, mask: Target.Int;
    log: INTEGER;
    t: Type.T;
  BEGIN
    <* ASSERT NOT StaticOnly *>
    IF (p.class = Class.cINT) OR (p.class = Class.cLINT) THEN
      cg_type := Type.CGType (p.type);
      e1 := Expr.ConstValue (p.a);
      e2 := Expr.ConstValue (p.b);
      e3 := NIL;
      IF (e1 # NIL) AND (e2 # NIL) AND IntegerExpr.Mod (e1, e2, e3) THEN
        Expr.Compile (e3);
      ELSIF (e2 # NIL)
        AND IntegerExpr.Split (e2, divisor, t)
        AND DivExpr.SmallPowerOfTwo (divisor, log) THEN
        IF (e1 = NIL) THEN e1 := p.a; END;
        IF (log = 0) THEN
          (* mod 1 => zero *)
          Expr.Compile (e1);
          CG.Discard (cg_type);
          CG.Load_integer (cg_type, TInt.Zero);
        ELSE
          EVAL TInt.Subtract (divisor, TInt.One, mask);
          Expr.Compile (e1);
          CG.Load_integer (cg_type, mask);
          CG.And (cg_type);
        END;
      ELSE
        IF (e1 = NIL) THEN e1 := p.a; END;
        IF (e2 = NIL) THEN e2 := p.b; END;
        Expr.Compile (e1);
        Expr.Compile (e2);
        IF DivExpr.MayOverflow (e1, e2, cg_type)
          THEN DivExpr.CompileWrapped (cg_type, Expr.GetSign (e1), div := FALSE);
          ELSE CG.Mod (cg_type, Expr.GetSign (e1), Expr.GetSign (e2));
        END;
      END;
    ELSE
      (* floating point: x MOD y == x - y * FLOOR (x / y)  *)
      EVAL Type.CheckInfo (p.a.type, info);
      sz := info.size;
      align := info.alignment;
      cg_type := CGType [p.class];

      CG.Load (p.tmp1, 0, sz, align, info.addr_align, cg_type);
      CG.Load (p.tmp2, 0, sz, align, info.addr_align, cg_type);
      CG.Load (p.tmp3, 0, sz, align, info.addr_align, cg_type);
      CG.Multiply (cg_type);
      CG.Subtract (cg_type);

      CG.Free_temp (p.tmp1);
      CG.Free_temp (p.tmp2);
      CG.Free_temp (p.tmp3);
      p.tmp1 := NIL;
      p.tmp2 := NIL;
      p.tmp3 := NIL;
    END;
  END Compile;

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

BEGIN
END ModExpr.

