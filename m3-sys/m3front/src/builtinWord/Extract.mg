(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

GENERIC MODULE Extract (Rep);

IMPORT CG, CallExpr, Expr, ExprRep, Procedure;
IMPORT IntegerExpr, Type, ProcType, Host, Card;
IMPORT Target, TInt, TWord, Value, Formal, CheckExpr, Error;
IMPORT MSIR, MSIRBuilder;
FROM Rep IMPORT T;
FROM TargetMap IMPORT Word_types;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;
VAR rep: [FIRST (Word_types) .. LAST (Word_types)];
VAR name: TEXT;  (* "Word.Extract" or "Long.Extract" *)

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR i, n: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    ce.type := T;
    IF GetBitIndex (ce.args[1], i) AND GetBitIndex (ce.args[2], n)
      AND (i + n > Word_types[rep].size) THEN
      Error.Warn (2, name & ": i+n value out of range");
    END;
  END Check;

PROCEDURE Compile (ce: CallExpr.T) =
  VAR
    t1, t2: CG.Val;
    max: Target.Int;
    b, x1, x2: BOOLEAN;
    i1, i2: INTEGER;
  BEGIN
    x1 := GetBitIndex (ce.args[1], i1);
    x2 := GetBitIndex (ce.args[2], i2);

    IF x1 AND x2 THEN
      (* we can use the extract_mn operator *)
      IF (i1 + i2 > Word_types[rep].size) THEN
        CG.Load_integer (Target.Integer.cg_type, TInt.One);
        CG.Check_hi (Target.Integer.cg_type, TInt.Zero,
                     CG.RuntimeError.ValueOutOfRange);
      ELSE
        Expr.Compile (ce.args[0]);
        CG.Extract_mn (Word_types[rep].cg_type, FALSE, i1, i2);
      END;

    ELSIF x2 THEN
      (* we can use the extract_n operator *)
      b := TInt.FromInt (Word_types[rep].size - i2, max);  <*ASSERT b*>
      Expr.Compile (ce.args[0]);
      CheckExpr.EmitChecks (ce.args[1], TInt.Zero, max,
                            CG.RuntimeError.ValueOutOfRange);
      CG.Extract_n (Word_types[rep].cg_type, FALSE, i2);

    ELSIF x1 THEN
      (* we need the general purpose extract operator, but can simplify
         the range checking code *)
      b := TInt.FromInt (Word_types[rep].size - i1, max);  <*ASSERT b*>
      Expr.Compile (ce.args[0]);
      CG.ForceStacked ();
      CG.Load_intt (i1);
      CheckExpr.EmitChecks (ce.args[2], TInt.Zero, max,
                            CG.RuntimeError.ValueOutOfRange);
      CG.Extract (Word_types[rep].cg_type, sign := FALSE);

    ELSE
      (* we need the general purpose extract operator *)
      CheckExpr.EmitChecks (ce.args[1], TInt.Zero, Target.Integer.max,
                            CG.RuntimeError.ValueOutOfRange);
      t1 := CG.Pop ();
      CheckExpr.EmitChecks (ce.args[2], TInt.Zero, Target.Integer.max,
                            CG.RuntimeError.ValueOutOfRange);
      t2 := CG.Pop ();
      IF Host.doRangeChk THEN
        b := TInt.FromInt (Word_types[rep].size, max);  <*ASSERT b*>
        CG.Push (t1);
        CG.Push (t2);
        CG.Add (Target.Integer.cg_type);
        CG.Check_hi (Target.Integer.cg_type, max,
                     CG.RuntimeError.ValueOutOfRange);
        CG.Discard (Target.Integer.cg_type);
      END;
      Expr.Compile (ce.args[0]);
      CG.ForceStacked ();
      CG.Push (t1);
      CG.Push (t2);
      CG.Extract (Word_types[rep].cg_type, sign := FALSE);
      CG.Free (t1);
      CG.Free (t2);
    END;
  END Compile;

PROCEDURE GetBitIndex (e: Expr.T;  VAR i: INTEGER): BOOLEAN =
  BEGIN
    e := Expr.ConstValue (e);
    IF (e = NIL) THEN RETURN FALSE END;
    RETURN IntegerExpr.ToInt (e, i)
       AND (0 <= i) AND (i <= Word_types[rep].size);
  END GetBitIndex;

PROCEDURE Fold (ce: CallExpr.T): Expr.T =
  VAR e0: Expr.T;  w0, result: Target.Int;  i1, i2: INTEGER;  t: Type.T;
  BEGIN
    e0 := Expr.ConstValue (ce.args[0]);
    IF   (e0 = NIL)
      OR NOT IntegerExpr.Split (e0, w0, t)
      OR NOT GetBitIndex (ce.args[1], i1)
      OR NOT GetBitIndex (ce.args[2], i2)
      OR i1 + i2 > Word_types[rep].size
      OR NOT TWord.Extract (w0, i1, i2, result) THEN
      RETURN NIL;
    END;
    EVAL TInt.Extend (result, Word_types[rep].bytes, result);
    RETURN IntegerExpr.New (T, result);
  END Fold;

PROCEDURE CheckBitsMSIR (VAR i, n: MSIR.Value;  ie, ne: Expr.T): BOOLEAN =
  (* As Compile: i and n are CARDINALs, and with Host.doRangeChk, i + n is at
     most the word size; ValueOutOfRange otherwise.  FALSE if abandoned. *)
  VAR intT := MSIR.TI (Target.Integer.size);  blk: MSIR.Block;
  BEGIN
    i := CheckExpr.EmitChecksMSIR (i, ie, TInt.Zero, Target.Integer.max,
                                   CG.RuntimeError.ValueOutOfRange);
    IF i = NIL THEN RETURN FALSE END;
    n := CheckExpr.EmitChecksMSIR (n, ne, TInt.Zero, Target.Integer.max,
                                   CG.RuntimeError.ValueOutOfRange);
    IF n = NIL THEN RETURN FALSE END;
    IF Host.doRangeChk THEN
      blk := MSIRBuilder.CurrentBlock ();
      MSIRBuilder.EmitRangeCheck (
        MSIR.BuildIAdd (blk, "", MSIRBuilder.CoerceToMSIR (blk, i, intT),
                                 MSIRBuilder.CoerceToMSIR (blk, n, intT)),
        MSIR.ConstInt (intT, FIRST (INTEGER)),
        MSIR.ConstInt (intT, Word_types[rep].size), FALSE,
        ORD (CG.RuntimeError.ValueOutOfRange));
    END;
    RETURN TRUE;
  END CheckBitsMSIR;

PROCEDURE CompileMSIR (ce: CallExpr.T): MSIR.Value =
  (* Extract(x, i, n): (x >> i) & ((1 << n) - 1)
     Mask computed as lshr(allones, W - n); for n = 0 the shift amount is W,
     which is POISON in LLVM (not 0), so a select forces mask = 0 there.
     All operands are coerced to the canonical word type wt so that LLVM shift
     operands have consistent types and shift amounts stay < W. *)
  VAR
    x  := Expr.CompileMSIR (ce.args[0]);
    i  := Expr.CompileMSIR (ce.args[1]);
    n  := Expr.CompileMSIR (ce.args[2]);
    b  := MSIRBuilder.CurrentBlock ();
    W  := Word_types[rep].size;
    wt := MSIR.TI (W);
    ones, wConst, wMinusN, mask, shifted: MSIR.Value;
    xb, ib, nb : INTEGER;
  BEGIN
    IF x = NIL OR i = NIL OR n = NIL THEN RETURN NIL END;
    IF NOT CheckBitsMSIR (i, n, ce.args[1], ce.args[2]) THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    xb := MSIR.BitWidth (MSIR.ValueType (x));
    ib := MSIR.BitWidth (MSIR.ValueType (i));
    nb := MSIR.BitWidth (MSIR.ValueType (n));
    IF xb > 0 AND xb # W THEN
      IF xb > W THEN x := MSIR.BuildINarrow (b, "", x, wt)
      ELSE            x := MSIR.BuildZExt  (b, "", x, wt) END;
    END;
    IF ib > 0 AND ib # W THEN
      IF ib > W THEN i := MSIR.BuildINarrow (b, "", i, wt)
      ELSE            i := MSIR.BuildZExt  (b, "", i, wt) END;
    END;
    IF nb > 0 AND nb # W THEN
      IF nb > W THEN n := MSIR.BuildINarrow (b, "", n, wt)
      ELSE            n := MSIR.BuildZExt  (b, "", n, wt) END;
    END;
    ones    := MSIR.ConstInt (wt, -1);
    wConst  := MSIR.ConstInt (wt, W);
    wMinusN := MSIR.BuildIAnd  (b, "", MSIR.BuildISub (b, "", wConst, n),
                     MSIR.ConstInt (wt, W - 1));  (* never shift by W *)
    mask    := MSIR.BuildILShr (b, "", ones, wMinusN);
    (* lshr by W (the n = 0 case) is POISON in LLVM, not 0; force mask = 0 so
       Extract(x, i, 0) = 0. *)
    mask    := MSIR.BuildSelect (b, "",
                 MSIR.BuildICmp (b, "", MSIR.CmpPred.Eq, n,
                                 MSIR.ConstInt (wt, 0)),
                 MSIR.ConstInt (wt, 0), mask);
    shifted := MSIR.BuildILShr (b, "", x, i);
    RETURN MSIR.BuildIAnd (b, "", shifted, mask);
  END CompileMSIR;

PROCEDURE GetBounds (ce: CallExpr.T;  VAR min, max: Target.Int) =
  VAR min_bits, max_bits: Target.Int;  i: INTEGER;
  BEGIN
    Expr.GetBounds (ce.args[2], min_bits, max_bits);
    IF TInt.ToInt (max_bits, i) AND 0 <= i AND i < Word_types[rep].size THEN
      IF NOT TWord.Extract (TInt.MOne, 0, i, max) THEN
        EVAL Type.GetBounds (T, min, max);
      END;
      min := TInt.Zero;
    ELSE
      (* possible that we'll preserve all bits *)
      Expr.GetBounds (ce.args[0], min, max);
    END;
  END GetBounds;

PROCEDURE Initialize (r: INTEGER;  intf: TEXT) =
  VAR
    f0 := Formal.NewBuiltin ("x", 0, T);
    f1 := Formal.NewBuiltin ("i", 1, Card.T);
    f2 := Formal.NewBuiltin ("n", 2, Card.T);
    t  := ProcType.New (T, f0, f1, f2);
  BEGIN
    rep := r;
    name := intf & ".Extract";
    Z := CallExpr.NewMethodList (3, 3, TRUE, TRUE, TRUE, T,
                                 NIL, NIL,
                                 CallExpr.NotAddressable,
                                 Check,
                                 CallExpr.PrepArgs,
                                 Compile,
                                 CallExpr.NoLValue,
                                 CallExpr.NoLValue,
                                 CallExpr.NotBoolean,
                                 CallExpr.NotBoolean,
                                 Fold,
                                 GetBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    CallExpr.SetMethodMSIR (Z, CompileMSIR);
    Procedure.DefinePredefined ("Extract", Z, FALSE, t, assignable:=TRUE);
    formals := ProcType.Formals (t);
  END Initialize;

BEGIN
END Extract.
