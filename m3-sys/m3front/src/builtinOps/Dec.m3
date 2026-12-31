(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Dec.m3                                                *)
(* Last Modified On Tue May 23 15:31:47 PDT 1995 By kalsow     *)
(*      Modified On Tue Apr  2 03:46:13 1991 By muller         *)

MODULE Dec;

IMPORT M3CG, CallExpr, Expr, ExprRep, Type, Procedure, Error, Int, LInt, Module, QualifyExpr;
IMPORT M3ID, Addr, Target, TInt, Host, NamedExpr, MSIR, MSIRBitLoc, MSIRBuilder, MSIRType;
IMPORT CaptureAnalysis, CheckExpr, OverflowChk;

VAR Z: CallExpr.MethodList;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  BEGIN
    DoCheck ("DEC", ce, cs);
  END Check;

PROCEDURE DoCheck (name: TEXT;  ce: CallExpr.T;
                   <*UNUSED*> VAR cs: Expr.CheckState) =
  VAR t: Type.T; e: Expr.T;  nm: M3ID.T;
  BEGIN
    e := ce.args[0];
    t := Type.Base (Expr.TypeOf (e));
    IF NOT Type.IsOrdinal (t) THEN
      IF Type.IsSubtype (t, Addr.T) THEN
        IF Module.IsSafe () THEN Error.Txt (name, "unsafe operation") END;
      ELSE
        Error.Txt (name, "first argument must be of an ordinal type");
      END;
    END;
    IF (NOT Expr.IsDesignator (e)) THEN
      Error.Txt (name, "first argument must be a variable");
    ELSIF (NOT Expr.IsWritable (e, traced := FALSE)) THEN
      Error.Txt (name, "first argument must be writable");
    ELSIF NamedExpr.SplitName (e, nm) THEN
      (* simple scalar => we don't need an explicit address
            -- demanded by Eric Veach 9/17/93 *)
    ELSE
      Expr.NeedsAddress (e);
    END;
    IF (NUMBER (ce.args^) > 1) THEN
      IF Type.IsSubtype (t, LInt.T) THEN
        t := Type.Base (Expr.TypeOf (ce.args[1]));
        IF (t # LInt.T) THEN
          Error.Txt (name, "second argument must be a LONGINT");
        END;
      ELSE
        t := Type.Base (Expr.TypeOf (ce.args[1]));
        IF (t # Int.T) THEN
          Error.Txt (name, "second argument must be an INTEGER");
        END;
      END;
    END;
    ce.type := NIL;
  END DoCheck;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  BEGIN
    RETURN Update (ce, dec := TRUE);
  END Compile;

PROCEDURE Update (ce: CallExpr.T;  dec: BOOLEAN): MSIR.Value =
  (* INC (v, n) is WITH x = v DO x := x + n END, with n evaluated before x
     is read: v is located once, first; then n is evaluated; then the
     variable is loaded.  So what n's evaluation stores in v is kept, and
     what it does to a subscript in v does not move the update. *)
  VAR
    lhsExpr := ce.args[0];
    name    := ARRAY BOOLEAN OF TEXT {"INC", "DEC"}[dec];
    addr, old, delta, updated : MSIR.Value;
    mt      : MSIR.T;
    blk     : MSIR.Block;
    loc     : MSIRBitLoc.T;
  BEGIN
    IF NOT MSIRBuilder.InProc () THEN RETURN NIL END;
    IF Expr.BitLoc (lhsExpr, loc)
       OR NOT MSIRBuilder.IsAbandoned ()
          AND QualifyExpr.UnitLoc (lhsExpr, loc) THEN
      (* Packed sub-byte field or element: read-modify-write at its bit
         location, whose base is evaluated once (B8). *)
      IF NOT Delta (ce, delta) THEN RETURN NIL END;
      old := MSIRType.LoadBitLoc (loc);
      IF old = NIL THEN RETURN NIL END;
      updated := Arith (ce, old, delta, dec);
      IF updated = NIL THEN RETURN NIL END;
      MSIRBuilder.InsertBitLoc (loc, updated);
      Expr.NoteWrite (lhsExpr);
      RETURN NIL;
    END;
    IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
    addr := Expr.CompileLValue (lhsExpr);
    IF addr = NIL THEN
      MSIRBuilder.Abandon (name & ": cannot get lvalue in MSIR");
      RETURN NIL;
    END;
    (* The value is loaded and stored as the designator is represented, as
       an assignment to it stores it: a variable or a referent of a packed
       type as the type less its BITS FOR, a field as it is packed
       (Expr.RepTypeOf; so in the CG walk above). *)
    VAR rep := Expr.RepTypeOf (lhsExpr);
    BEGIN
      IF rep = NIL OR Type.IsStructured (rep) THEN rep := Expr.TypeOf (lhsExpr) END;
      mt := MSIRType.Translate (rep);
    END;
    IF mt = NIL THEN
      MSIRBuilder.Abandon (name & ": unsupported variable type");
      RETURN NIL;
    END;
    (* AddLocal widens ordinal allocas to i64 so loop counters don't wrap.
       Use the actual alloca element type for load/store to match. *)
    VAR addrT := MSIR.ValueType (addr);
    BEGIN
      IF MSIR.Kind (addrT) = MSIR.TypeKind.Ptr THEN
        mt := MSIR.EltType (addrT);
      END;
    END;
    IF NOT Delta (ce, delta) THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();  (* delta may have emitted an invoke *)
    old := MSIR.BuildLoad (blk, "", mt, addr);
    IF MSIR.Kind (mt) = MSIR.TypeKind.Ptr THEN
      (* ADDRESS arithmetic: the delta is a byte count at Integer width (so
         DEC's negation and PtrAddDyn see a full-width value, not, say, the i8
         of DEC (adr, aByte)).  No range check, as on the CG path. *)
      VAR intT := MSIR.TI (Target.Integer.size);
      BEGIN
        IF delta = NIL
          THEN delta := MSIR.ConstInt (intT, 1);
          ELSE delta := MSIRBuilder.CoerceToMSIR (blk, delta, intT);
        END;
        IF dec THEN
          delta := MSIR.BuildISub (blk, "", MSIR.ConstInt (intT, 0), delta);
        END;
        updated := MSIRBuilder.BuildAddrAdd (blk, old, delta);
      END;
    ELSE
      updated := Arith (ce, old, delta, dec);
      IF updated = NIL THEN RETURN NIL END;
      blk := MSIRBuilder.CurrentBlock ();
      updated := ToType (blk, updated, mt);
    END;
    MSIR.BuildStore (MSIRBuilder.CurrentBlock (), updated, addr);
    Expr.NoteWrite (lhsExpr);
    RETURN NIL;
  END Update;

PROCEDURE Delta (ce: CallExpr.T;  VAR delta: MSIR.Value): BOOLEAN =
(* Evaluate the second argument; delta is NIL if there is none.  FALSE if it
   has no value. *)
  BEGIN
    delta := NIL;
    IF NUMBER (ce.args^) <= 1 THEN RETURN TRUE END;
    delta := Expr.Compile (ce.args[1]);
    RETURN delta # NIL;
  END Delta;

PROCEDURE ToType (blk: MSIR.Block;  v: MSIR.Value;  t: MSIR.T): MSIR.Value =
(* v as an integer of type t: extended by v's own signedness, truncated, or
   (same width, other signedness) relabelled, as binary ops need operands of
   identical type. *)
  BEGIN
    v := MSIRBuilder.CoerceToMSIR (blk, v, t);
    IF NOT MSIR.Equal (MSIR.ValueType (v), t) THEN
      v := MSIR.RetypeValue (v, t);
    END;
    RETURN v;
  END ToType;

PROCEDURE Arith (ce: CallExpr.T;  old, delta: MSIR.Value;
                 dec: BOOLEAN): MSIR.Value =
(* old +/- delta (1 if it is NIL), computed at INTEGER (or LONGINT) width, and checked
   against the designator's bounds where they are narrower than that type,
   as the CG path does.  old is widened by the designator's sign, not by its
   MSIR storage type, which can be a signed i8 for a [0..255] field. *)
  VAR
    lhsExpr := ce.args[0];
    long    := Type.IsSubtype (Expr.TypeOf (lhsExpr), LInt.T);
    wt      : MSIR.T;
    blk     := MSIRBuilder.CurrentBlock ();
    r       : MSIR.Value;
    bmin, bmax: Target.Int;
    oldBits : INTEGER;
  BEGIN
    IF long
      THEN wt := MSIR.TI (Target.Longint.size);
      ELSE wt := MSIR.TI (Target.Integer.size);
    END;
    Expr.GetBounds (lhsExpr, bmin, bmax);
    oldBits := MSIR.BitWidth (MSIR.ValueType (old));
    IF oldBits > 0 AND oldBits < MSIR.BitWidth (wt) THEN
      IF TInt.LT (bmin, TInt.Zero)
        THEN old := MSIR.BuildSExt (blk, "", old, wt);
        ELSE old := MSIR.BuildZExt (blk, "", old, wt);
      END;
    END;
    old := ToType (blk, old, wt);
    IF delta = NIL
      THEN delta := MSIR.ConstInt (wt, 1);
      ELSE delta := ToType (blk, delta, wt);
    END;
    IF Host.doOverflowChk
      AND MSIR.Kind (wt) IN SET OF MSIR.TypeKind {MSIR.TypeKind.I32,
                                                  MSIR.TypeKind.I64} THEN
      IF dec
        THEN r := OverflowChk.Arith (MSIR.Op.ISubOvf, old, delta);
        ELSE r := OverflowChk.Arith (MSIR.Op.IAddOvf, old, delta);
      END;
      blk := MSIRBuilder.CurrentBlock ();
    ELSIF dec
      THEN r := MSIR.BuildISub (blk, "", old, delta);
      ELSE r := MSIR.BuildIAdd (blk, "", old, delta);
    END;
    IF Host.doRangeChk THEN
      VAR tmin, tmax: Target.Int;
      BEGIN
        IF long
          THEN tmin := Target.Longint.min;  tmax := Target.Longint.max;
          ELSE tmin := Target.Integer.min;  tmax := Target.Integer.max;
        END;
        CheckExpr.EmitBounds (r, bmin, bmax,
                                  doLo := TInt.LT (tmin, bmin),
                                  doHi := TInt.LT (bmax, tmax),
                                  err  := M3CG.RuntimeError.ValueOutOfRange);
      END;
    END;
    RETURN r;
  END Arith;

PROCEDURE Capture (ce: CallExpr.T;  ca: CaptureAnalysis.T) =
  (* DEC writes its first argument; any decrement expression is a read. *)
  BEGIN
    Expr.CaptureLV (ce.args[0], ca);
    FOR i := 1 TO LAST (ce.args^) DO Expr.Capture (ce.args[i], ca) END;
  END Capture;

PROCEDURE Initialize () =
  BEGIN
    Z := CallExpr.NewMethodList (1, 2, FALSE, FALSE, TRUE, NIL,
                                 NIL, NIL,
                                 CallExpr.NotAddressable,
                                 Check,
                                 Compile,
                                 NIL,
                                 CallExpr.NoValue,
                                 CallExpr.NoBounds,
                                 CallExpr.IsNever, (* writable *)
                                 CallExpr.IsNever, (* designator *)
                                 CallExpr.NotWritable (* noteWriter *));
    CallExpr.SetMethodCapture (Z, Capture);
    Procedure.DefinePredefined ("DEC", Z, TRUE);
  END Initialize;

BEGIN
END Dec.
