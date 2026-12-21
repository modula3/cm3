(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

GENERIC MODULE Insert (Rep);

IMPORT M3CG, CallExpr, Expr, ExprRep, Procedure;
IMPORT IntegerExpr, Type, ProcType, Host, Card;
IMPORT Target, TInt, TWord, Value, Formal, CheckExpr, Error;
IMPORT MSIR, MSIRBuilder;
FROM Rep IMPORT T;
FROM TargetMap IMPORT Word_types;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;
VAR rep: [FIRST (Word_types) .. LAST (Word_types)];
VAR name: TEXT;  (* "Word.Insert" or "Long.Insert" *)

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR i, n: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    ce.type := T;
    IF GetBitIndex (ce.args[2], i) AND GetBitIndex (ce.args[3], n)
      AND (i + n > Word_types[rep].size) THEN
      Error.Warn (2, name & ": i+n value out of range");
    END;
  END Check;

PROCEDURE GetBitIndex (e: Expr.T;  VAR i: INTEGER): BOOLEAN =
  BEGIN
    e := Expr.ConstValue (e);
    IF (e = NIL) THEN RETURN FALSE END;
    RETURN IntegerExpr.ToInt (e, i)
       AND (0 <= i) AND (i <= Word_types[rep].size);
  END GetBitIndex;

PROCEDURE CheckBits (VAR i, n: MSIR.Value;  ie, ne: Expr.T): BOOLEAN =
  (* i and n are CARDINALs, and with Host.doRangeChk, i + n is at most the
     word size; ValueOutOfRange otherwise.  FALSE if abandoned. *)
  VAR intT := MSIR.TI (Target.Integer.size);  blk: MSIR.Block;
  BEGIN
    i := CheckExpr.EmitChecks (i, ie, TInt.Zero, Target.Integer.max,
                                   M3CG.RuntimeError.ValueOutOfRange);
    IF i = NIL THEN RETURN FALSE END;
    n := CheckExpr.EmitChecks (n, ne, TInt.Zero, Target.Integer.max,
                                   M3CG.RuntimeError.ValueOutOfRange);
    IF n = NIL THEN RETURN FALSE END;
    IF Host.doRangeChk THEN
      blk := MSIRBuilder.CurrentBlock ();
      MSIRBuilder.EmitRangeCheck (
        MSIR.BuildIAdd (blk, "", MSIRBuilder.CoerceToMSIR (blk, i, intT),
                                 MSIRBuilder.CoerceToMSIR (blk, n, intT)),
        MSIR.ConstIntT (intT, Target.Integer.min),  (* the target's, not the compiler's *)
        MSIR.ConstInt (intT, Word_types[rep].size), FALSE,
        ORD (M3CG.RuntimeError.ValueOutOfRange));
    END;
    RETURN TRUE;
  END CheckBits;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  (* Insert(x, y, i, n): insert n low-order bits of y into x at position i.
     mask         = lshr(allones, W-n)    -- n-bit mask in LSB
     shifted_mask = shl(mask, i)          -- mask at position i
     result = or(and(x, xor(shifted_mask, allones)), shl(and(y, mask), i))
     All operands coerced to canonical word type wt (same pattern as Shift.mg). *)
  VAR
    x  := Expr.Compile (ce.args[0]);
    y  := Expr.Compile (ce.args[1]);
    i  := Expr.Compile (ce.args[2]);
    n  := Expr.Compile (ce.args[3]);
    b  := MSIRBuilder.CurrentBlock ();
    W  := Word_types[rep].size;
    wt := MSIR.TI (W);
    ones, wConst, wMinusN, mask, shiftedMask, invMask,
    xCleared, yBits, yShifted: MSIR.Value;
    xb, yb, ib, nb : INTEGER;
  BEGIN
    IF x = NIL OR y = NIL OR i = NIL OR n = NIL THEN RETURN NIL END;
    IF NOT CheckBits (i, n, ce.args[2], ce.args[3]) THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    xb := MSIR.BitWidth (MSIR.ValueType (x));
    yb := MSIR.BitWidth (MSIR.ValueType (y));
    ib := MSIR.BitWidth (MSIR.ValueType (i));
    nb := MSIR.BitWidth (MSIR.ValueType (n));
    IF xb > 0 AND xb # W THEN
      IF xb > W THEN x := MSIR.BuildINarrow (b, "", x, wt) ELSE x := MSIR.BuildZExt (b, "", x, wt) END;
    END;
    IF yb > 0 AND yb # W THEN
      IF yb > W THEN y := MSIR.BuildINarrow (b, "", y, wt) ELSE y := MSIR.BuildZExt (b, "", y, wt) END;
    END;
    IF ib > 0 AND ib # W THEN
      IF ib > W THEN i := MSIR.BuildINarrow (b, "", i, wt) ELSE i := MSIR.BuildZExt (b, "", i, wt) END;
    END;
    IF nb > 0 AND nb # W THEN
      IF nb > W THEN n := MSIR.BuildINarrow (b, "", n, wt) ELSE n := MSIR.BuildZExt (b, "", n, wt) END;
    END;
    ones        := MSIR.ConstInt (wt, -1);
    wConst      := MSIR.ConstInt (wt, W);
    wMinusN     := MSIR.BuildIAnd  (b, "", MSIR.BuildISub (b, "", wConst, n),
                     MSIR.ConstInt (wt, W - 1));  (* never shift by W *)
    mask        := MSIR.BuildILShr (b, "", ones, wMinusN);
    (* lshr by W (the n = 0 case) yields a POISON value in LLVM, not 0, so the
       mask would be garbage and Insert(x, y, i, 0) would corrupt x instead of
       returning it unchanged (p227).  Force mask = 0 when n = 0. *)
    mask        := MSIR.BuildSelect (b, "",
                     MSIR.BuildICmp (b, "", MSIR.CmpPred.Eq, n,
                                     MSIR.ConstInt (wt, 0)),
                     MSIR.ConstInt (wt, 0), mask);
    (* i + n <= W (CheckBits), so i = W only when n = 0, where the mask is
       0 and the shifts do not matter; a shift by W is poison in MSIR, as
       in LLVM, and undefined in C (p329 at clang -O2): shift by i MOD W *)
    i           := MSIRBuilder.ShiftCount (b, i, W);
    shiftedMask := MSIR.BuildIShl  (b, "", mask, i);
    invMask     := MSIR.BuildIXor  (b, "", shiftedMask, ones);
    xCleared    := MSIR.BuildIAnd  (b, "", x, invMask);
    yBits       := MSIR.BuildIAnd  (b, "", y, mask);
    yShifted    := MSIR.BuildIShl  (b, "", yBits, i);
    RETURN MSIR.BuildIOr (b, "", xCleared, yShifted);
  END Compile;

PROCEDURE Fold (ce: CallExpr.T): Expr.T =
  VAR e0, e1: Expr.T;  w0, w1, result: Target.Int; i2, i3: INTEGER;  t: Type.T;
  BEGIN
    e0 := Expr.ConstValue (ce.args[0]);
    e1 := Expr.ConstValue (ce.args[1]);
    IF   (e0 = NIL) OR (e1 = NIL)
      OR NOT IntegerExpr.Split (e0, w0, t)
      OR NOT IntegerExpr.Split (e1, w1, t)
      OR NOT GetBitIndex (ce.args[2], i2)
      OR NOT GetBitIndex (ce.args[3], i3)
      OR i2 + i3 > Word_types[rep].size
      OR NOT TWord.Insert (w0, w1, i2, i3, result) THEN
      RETURN NIL;
    END;
    EVAL TInt.Extend (result, Word_types[rep].bytes, result);
    RETURN IntegerExpr.New (T, result);
  END Fold;

PROCEDURE Initialize (r: INTEGER;  intf: TEXT) =
  VAR
    f0 := Formal.NewBuiltin ("x", 0, T);
    f1 := Formal.NewBuiltin ("y", 1, T);
    f2 := Formal.NewBuiltin ("i", 2, Card.T);
    f3 := Formal.NewBuiltin ("n", 3, Card.T);
    t  := ProcType.New (T, f0, f1, f2, f3);
  BEGIN
    rep := r;
    name := intf & ".Insert";
    Z := CallExpr.NewMethodList (4, 4, TRUE, TRUE, TRUE, T,
                                 NIL, NIL,
                                 CallExpr.NotAddressable,
                                 Check,
                                 Compile,
                                 NIL,
                                 Fold,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    Procedure.DefinePredefined ("Insert", Z, FALSE, t, assignable:=TRUE);
    formals := ProcType.Formals (t);
  END Initialize;

BEGIN
END Insert.
