(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Subarray.m3                                           *)
(* Last Modified On Wed Jun 29 17:03:23 PDT 1994 By kalsow     *)
(*      Modified On Thu Mar  7 20:18:53 1991 By muller         *)

MODULE Subarray;

IMPORT M3CG, CallExpr, Expr, ExprRep, Type, Procedure, Error, ArrayType, Card;
IMPORT OpenArrayType, CheckExpr, Host, Target, TInt, M3RT, IntegerExpr;
IMPORT ErrType, ArrayExpr;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;

(* Called indirectly through MethodList. *)
PROCEDURE TypeOf (ce: CallExpr.T): Type.T =
  BEGIN
    RETURN ArrayType.OpenCousin (Type.Base (Expr.TypeOf (ce.args[0])));
  END TypeOf;

(* Called indirectly through MethodList. *)
PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR t, u, v, index, elt: Type.T;
  VAR IsOK := TRUE;
  VAR startC: INTEGER;  startT: Target.Int;
  BEGIN
    t := Type.Base (Expr.TypeOf (ce.args[0]));
    u := Expr.TypeOf (ce.args[1]);
    v := Expr.TypeOf (ce.args[2]);
    ce.type := ErrType.T; (* May change. *) 
    IF (NOT ArrayType.Split (t, index, elt)) THEN
      Error.Msg ("SUBARRAY: first argument must be an array (2.6.3).");
      IsOK := FALSE;
    END;
    IF (NOT Type.IsAssignable (Card.T, u)) THEN
      Error.Msg ("SUBARRAY: second argument must be assignable to CARDINAL (2.6.3).");
      IsOK := FALSE;
    END;
    IF (NOT Type.IsAssignable (Card.T, v)) THEN
      Error.Msg ("SUBARRAY: third argument must be assignable to CARDINAL (2.6.3).");
      IsOK := FALSE;
    END;
    IF ArrayType.EltAlign (t) MOD Target.Byte # 0 THEN
      Error.Msg ("CM3 restriction: SUBARRAY elements must be byte-aligned (2.2.5).");
      IsOK := FALSE;
    END; 
    IF IsOK AND OpenArrayType.OpenDepth (t) <= 1
       AND ArrayType.EltPack (t) MOD Target.Byte # 0
       AND GetCard (ce.args[1], startC, startT)
       AND (startC * ArrayType.EltPack (t)) MOD Target.Byte # 0 THEN
      (* Elements that are not whole bytes (BITS 4 FOR [0 .. 15]): the
         subarray is addressed by a byte, so it has to start at one.  A
         start that is not a constant is checked when the program runs. *)
      Error.Msg ("CM3 restriction: SUBARRAY of elements that are not "
                 & "byte-aligned must start at a whole byte (2.2.5).");
      IsOK := FALSE;
    END;
    IF IsOK THEN
      ce.args[1] := RTCheckNonNeg (ce.args[1], cs);
      ce.args[2] := RTCheckNonNeg (ce.args[2], cs);
      Expr.NeedsAddress (ce.args[0]);
      IF OpenArrayType.Is (t) AND ArrayExpr.IsAnon (ce.args[0]) THEN
        (* A constructor of open array type whose shape is static is laid
           out with no dope unless told otherwise; PrepLV reads one. *)
        ArrayExpr.NoteTargetType (ce.args[0], t);
      END;
      t := ArrayType.OpenCousin (t);
      ce.type := Type.Check (t);
    END;
  END Check;

PROCEDURE RTCheckNonNeg (e: Expr.T;  VAR cs: Expr.CheckState): Expr.T =
  VAR min, max: Target.Int;
  BEGIN
    IF (e = NIL) THEN RETURN NIL; END;
(* TODO: Warn on statically-detectable negative value. *)
    Expr.GetBounds (e, min, max);
    IF TInt.LT (min, TInt.Zero) OR TInt.LT (max, min) THEN
      e := CheckExpr.NewLower (e, TInt.Zero, M3CG.RuntimeError.ValueOutOfRange);
      Expr.TypeCheck (e, cs);
    END;
    RETURN e;
  END RTCheckNonNeg;

(* Called indirectly through MethodList. *)
PROCEDURE NeedsAddress (<*UNUSED*> ce: CallExpr.T) =
  BEGIN
    (* yes, all subarrays get memory addresses *)
  END NeedsAddress;

(* Called indirectly through MethodList. *)
PROCEDURE SubarrayExprAlign (ce: CallExpr.T): Type.BitAlignT =
(* TODO: Take advantage of static values of ce.args[1] and ce.args[2]. *)
  VAR 
    arrayExpr := ce.args[0];
    arrayType := Type.Base (Expr.TypeOf (arrayExpr));
    eltPack, align, len : INTEGER; 
  BEGIN
    IF OpenArrayType.Is (arrayType) THEN
      align := OpenArrayType.EltAlign (arrayType);
      eltPack := OpenArrayType.EltPack (arrayType);
    ELSE (* Fixed array. *)
      align := Expr.Alignment(arrayExpr);
      IF IntegerExpr.ToInt (Expr.ConstValue(ce.args[2]), len) THEN
        IF len <= 1 THEN RETURN align END;
      END; 
      eltPack  := ArrayType.EltPack (arrayType);
    END;
    RETURN Expr.GCD (align, eltPack);
  END SubarrayExprAlign;

PROCEDURE GetCard (e: Expr.T;  VAR i: INTEGER;  VAR x: Target.Int): BOOLEAN =
  VAR t: Type.T;
  BEGIN
    e := Expr.ConstValue (e);
    IF (e = NIL) THEN RETURN FALSE END;
    RETURN IntegerExpr.Split (e, x, t)
       AND TInt.ToInt (x, i)
       AND (0 <= i);
  END GetCard;

(* Warn, for a fixed array of n_elts elements, of a constant start or
   length, or both, that must fault. *)
PROCEDURE WarnRangeMSIR (READONLY n_elts: Target.Int;  start, len: Expr.T) =
  VAR i_start, i_len: INTEGER;  x_start, x_len, max: Target.Int;
      cStart := GetCard (start, i_start, x_start);
      cLen := GetCard (len, i_len, x_len);
  BEGIN
    IF cStart AND cLen THEN
      IF TInt.Add (x_start, x_len, max) AND TInt.LT (n_elts, max) THEN
        Error.Warn (2, "SUBARRAY start+length out of range (2.6.3).");
      END;
    ELSIF cLen THEN
      IF TInt.Subtract (n_elts, x_len, max) AND TInt.LT (max, TInt.Zero) THEN
        Error.Warn (2, "SUBARRAY length out of range");
      END;
    ELSIF cStart THEN
      IF TInt.Subtract (n_elts, x_start, max) AND TInt.LT (max, TInt.Zero) THEN
        Error.Warn (2, "SUBARRAY initial index out of range");
      END;
    END;
  END WarnRangeMSIR;

PROCEDURE CheckRangeMSIR (start, len: Expr.T;  array: Type.T;
                          dopeAddr, startVal, lenVal: MSIR.Value) =
  (* With Host.doRangeChk, fault (ValueOutOfRange) when
     start + len exceeds the length of the source's first dimension.  Check
     has already made start and len non-negative.  The source's length is
     dimension 0 of its dope, or its index type's number for a fixed
     array. *)
  VAR intT := MSIR.TI (Target.Integer.size);
      blk  := MSIRBuilder.CurrentBlock ();
      index, element: Type.T;
      i_n: INTEGER;
      nVal: MSIR.Value;
  BEGIN
    IF NOT Host.doRangeChk THEN RETURN END;
    IF dopeAddr # NIL THEN
      nVal := MSIR.BuildLoad (blk, "", intT,
                MSIRBuilder.BuildPtrByteOff (blk, "", dopeAddr,
                                             M3RT.OA_sizes DIV Target.Byte));
    ELSE
      EVAL ArrayType.Split (array, index, element);
      WarnRangeMSIR (Type.Number (index), start, len);
      IF NOT TInt.ToInt (Type.Number (index), i_n) THEN RETURN END;
      nVal := MSIR.ConstInt (intT, i_n);
    END;
    blk := MSIRBuilder.CurrentBlock ();
    MSIRBuilder.EmitRangeCheck (MSIR.BuildIAdd (blk, "", startVal, lenVal),
                                MSIR.ConstIntT (intT, Target.Integer.min), nVal,
                                FALSE, ORD (M3CG.RuntimeError.ValueOutOfRange));
  END CheckRangeMSIR;

PROCEDURE LValueMSIR (ce: CallExpr.T;  VAR container: MSIR.Value): MSIR.Value =
  VAR
    base      := ce.args[0];
    start     := ce.args[1];
    len       := ce.args[2];
    array     := Type.Base (Expr.TypeOf (base));
    src_depth := OpenArrayType.OpenDepth (array);
    elt_pack  := ArrayType.EltPack (array);  (* bits of innermost element *)

    ptrT      := MSIR.TPtr (MSIR.TVoid ());
    intT      := MSIR.TI (Target.Integer.size);
    shapeB       := M3RT.OA_sizes DIV Target.Byte;
    intB      := Target.Integer.size DIV Target.Byte;

    blk                        : MSIR.Block;
    basePtr, startVal, lenVal  : MSIR.Value;
    startOff, newEltPtr, dopeA : MSIR.Value;
    dopeAddr                   : MSIR.Value := NIL;
    eltMsirT                   : MSIR.T;
    eltBytes, resultDepth      : INTEGER;
    indexT, eltT               : Type.T;
    bitElts                    : BOOLEAN;
    unit                       : INTEGER;
  BEGIN
    eltBytes := elt_pack DIV Target.Byte;
    IF elt_pack < 0 THEN
      MSIRBuilder.Abandon ("SUBARRAY: elements of unknown size");
      RETURN NIL;
    END;
    (* Elements that are not whole bytes (BITS 4 FOR [0 .. 15]) are
       elt_pack bits apart, and the subarray's dope holds the address of a
       byte: its first element has to be at one.  Check has refused a
       constant start that is not; any other is checked when the program
       runs, as ADR of such an element is (CG.Check_byte_aligned). *)
    bitElts := elt_pack MOD Target.Byte # 0;
    IF bitElts THEN unit := elt_pack ELSE unit := eltBytes END;
    (* Elements of no size are zero bytes apart: the subarray is at the
       array's address, with its own number of them. *)

    startVal := Expr.CompileMSIR (start);
    IF startVal = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    IF MSIR.BitWidth (MSIR.ValueType (startVal)) < Target.Integer.size THEN
      startVal := MSIR.BuildZExt (blk, "", startVal, intT);
    END;

    lenVal := Expr.CompileMSIR (len);
    IF lenVal = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    IF MSIR.BitWidth (MSIR.ValueType (lenVal)) < Target.Integer.size THEN
      lenVal := MSIR.BuildZExt (blk, "", lenVal, intT);
    END;

    IF src_depth = 0 THEN
      (* A fixed array: its lvalue is the address of the elements. *)
      basePtr := Expr.HeapLValueMSIR (base, container);
      IF basePtr = NIL THEN RETURN NIL END;
    ELSE
      (* An open array: the address of its dope {elements, n0, ...}, a new
         one if the array is a constructor or constant laid out flat. *)
      dopeAddr := ArrayExpr.OpenLValueMSIR (base, container);
      IF dopeAddr = NIL THEN RETURN NIL END;
      blk := MSIRBuilder.CurrentBlock ();
      basePtr := MSIR.BuildLoad (blk, "", ptrT,
                   MSIRBuilder.BuildPtrByteOff (blk, "", dopeAddr, 0));
    END;
    CheckRangeMSIR (ce.args[1], ce.args[2], array, dopeAddr, startVal, lenVal);
    blk := MSIRBuilder.CurrentBlock ();

    (* Offset = start * stride, in bytes, or in bits for elements that
       are not whole bytes (unit).
       For rank-1 open or fixed source, stride = unit.
       For rank-N open source (N > 1), stride = size[1]*...*size[N-1]*unit. *)
    IF src_depth > 1 THEN
      VAR stride : MSIR.Value := MSIR.ConstInt (intT, unit);
      BEGIN
        FOR k := 1 TO src_depth - 1 DO
          VAR dimK := MSIR.BuildLoad (blk, "", intT,
                        MSIRBuilder.BuildPtrByteOff (blk, "", dopeAddr,
                                                     shapeB + k * intB));
          BEGIN
            blk := MSIRBuilder.CurrentBlock ();
            stride := MSIR.BuildIMul (blk, "", stride, dimK);
          END;
        END;
        blk := MSIRBuilder.CurrentBlock ();
        startOff := MSIR.BuildIMul (blk, "", startVal, stride);
      END;
    ELSE
      startOff := MSIR.BuildIMul (blk, "", startVal, MSIR.ConstInt (intT, unit));
    END;
    IF bitElts THEN
      (* a count of bits: a fault unless it is whole bytes, then the bytes *)
      blk := MSIRBuilder.CurrentBlock ();
      MSIRBuilder.EmitShapeCheck (
        MSIR.BuildIAnd (blk, "", startOff, MSIR.ConstInt (intT, Target.Byte - 1)),
        MSIR.ConstInt (intT, 0), ORD (M3CG.RuntimeError.UnalignedAddress));
      blk := MSIRBuilder.CurrentBlock ();
      startOff := MSIR.BuildILShr (blk, "", startOff, MSIR.ConstInt (intT, 3));
    END;
    blk := MSIRBuilder.CurrentBlock ();
    newEltPtr := MSIR.BuildPtrAddDyn (blk, "", basePtr, startOff);

    IF src_depth > 0 THEN
      eltT := OpenArrayType.NonopenEltType (array);
    ELSE
      EVAL ArrayType.Split (array, indexT, eltT);
    END;
    eltMsirT := MSIRType.Translate (eltT);
    IF eltMsirT = NIL THEN
      MSIRBuilder.Abandon ("SUBARRAY: unsupported element type");
      RETURN NIL;
    END;

    resultDepth := MAX (1, src_depth);
    blk   := MSIRBuilder.CurrentBlock ();
    dopeA := MSIR.BuildAlloca (blk, "", MSIR.TOpenArray (resultDepth, eltMsirT));
    MSIR.BuildStore (blk, newEltPtr, MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, 0));
    MSIR.BuildStore (blk, lenVal,    MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, shapeB));

    IF src_depth > 1 THEN
      (* Copy inner dimension sizes size[1..N-1] from source dope to result. *)
      FOR k := 1 TO src_depth - 1 DO
        VAR dimK := MSIR.BuildLoad (blk, "", intT,
                      MSIRBuilder.BuildPtrByteOff (blk, "", dopeAddr, shapeB + k * intB));
        BEGIN
          blk := MSIRBuilder.CurrentBlock ();
          MSIR.BuildStore (blk, dimK,
            MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, shapeB + k * intB));
        END;
      END;
    END;

    RETURN dopeA;
  END LValueMSIR;

PROCEDURE CompileMSIR (ce: CallExpr.T): MSIR.Value =
  VAR
    dopeA : MSIR.Value;
    blk   : MSIR.Block;
  BEGIN
    dopeA := Expr.LValueMSIR (ce);
    IF dopeA = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    RETURN MSIR.BuildLoad (blk, "", MSIR.EltType (MSIR.ValueType (dopeA)), dopeA);
  END CompileMSIR;

(* Called indirectly through MethodList. *)
PROCEDURE IsWritable (ce: CallExpr.T;  lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsWritable (ce.args[0], lhs);
  END IsWritable;

(* Called indirectly through MethodList. *)
PROCEDURE IsDesignator (ce: CallExpr.T;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsDesignator (ce.args[0]);
  END IsDesignator;

(* Called indirectly through MethodList. *)
PROCEDURE NoteWrites (ce: CallExpr.T) =
  BEGIN
    Expr.NoteWrite (ce.args[0]);
  END NoteWrites;

(* EXPORTED:*)
PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (3, 3, TRUE, FALSE, TRUE, NIL,
                                 TypeOf,
                                 TypeOf,
                                 NeedsAddress,
                                 Check,
                                 CallExpr.NoValue, (* fold *)
                                 CallExpr.NoBounds,
                                 IsWritable,
                                 IsDesignator,
                                 NoteWrites,
                                 SubarrayExprAlign);
    CallExpr.SetMethodMSIR       (Z, CompileMSIR);
    CallExpr.SetMethodLValueMSIR (Z, LValueMSIR);
    Procedure.DefinePredefined ("SUBARRAY", Z, TRUE);
  END Initialize;

BEGIN
END Subarray.
