(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: AssignStmt.m3                                         *)
(* Last modified on Fri Jul  7 15:10:54 PDT 1995 by kalsow     *)
(*      modified on Thu Jun 15 15:12:38 PDT 1995 by ericv      *)
(*      modified on Fri Dec 21 01:24:28 1990 by muller         *)

MODULE AssignStmt;

IMPORT M3CG, Stmt, StmtRep, Expr, Type, Error, Module, Target, TInt;
IMPORT Token, Scanner, CallStmt, Addr, CheckExpr, ErrType;
IMPORT Value, ArrayType, ConsExpr;
IMPORT SetExpr, RecordExpr, ArrayExpr;
IMPORT OpenArrayType, UserProc;
IMPORT ObjectType, CallExpr, Host, Narrow;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType, CaptureAnalysis, M3RT;

TYPE P = Stmt.T OBJECT
        lhs     : Expr.T;
        rhs     : Expr.T;
      OVERRIDES
        check       := CheckMethod;
        outcomes    := GetOutcome;
        compile := Compile;
        capture  := Capture;
      END;

(* EXPORTED: *) 
PROCEDURE Parse (): Stmt.T =
  VAR e: Expr.T;  p: P;  s: Stmt.T;  here := Scanner.offset;
  BEGIN
    e := Expr.Parse ();
    IF (Scanner.cur.token # Token.T.tASSIGN) THEN
      IF NOT CallExpr.Is (e) THEN
        Error.Msg ("Expression is not a statement");
      END;
      s := CallStmt.New (e);
      s.origin := here;
      RETURN s;
    END;

    p := NEW (P);
    StmtRep.Init (p);
    p.origin := here;
    Scanner.GetToken (); (* := *)
    p.lhs := e;
    p.rhs := Expr.Parse ();
    RETURN p;
  END Parse;

(*--------------------------------------------------------- type checking ---*)

(* Externally dispatched-to: *)
PROCEDURE CheckMethod (p: P;  VAR cs: Stmt.CheckState) =
  VAR tlhs: Type.T;  rhs_info: Type.Info;
  BEGIN
    Expr.TypeCheck (p.lhs, cs);
    Expr.TypeCheck (p.rhs, cs);

    tlhs := Expr.SemTypeOf (p.lhs);
    IF  NOT Expr.IsDesignator (p.lhs) THEN
      Error.Msg ("Assignment left-hand side is not a designator (2.3.1).");
    ELSE
      EVAL Type.CheckInfo (Expr.SemTypeOf (p.rhs), rhs_info);
      IF NOT Expr.IsWritable (p.lhs, rhs_info.isTraced) THEN
        Error.Msg ("Assignment left-hand side is read-only (2.3.1).");
      END;
    END;
    EVAL Type.Check(tlhs);

    Check (tlhs, p.rhs, cs, IsError := FALSE);
  END CheckMethod;

(* EXPORTED: *) 
PROCEDURE Check
  (tlhs: Type.T;  rhsExpr: Expr.T;  VAR cs: Stmt.CheckState; IsError := FALSE )=
  VAR Code: M3CG.RuntimeError;
  VAR Msg: TEXT;
  BEGIN
    CheckStaticRTErrExec ( tlhs, rhsExpr, cs, (*OUT*)Code, (*OUT*)Msg, IsError);
  END Check;

(* EXPORTED: *) 
PROCEDURE CheckStaticRTErrExec
  (tlhs: Type.T;  rhsExpr: Expr.T;  VAR cs: Stmt.CheckState;
   VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT; IsError := FALSE
  ) =
(* Like Check, but if a warning is produced for a runtime error that is
   statically inevitable whenever its code is executed, return the RT error
   Code # M3CG.RuntimeError.Unknown and a message text. in Msg.*)

  VAR
    base_tlhs := Type.Base (tlhs); (* strip renaming, packing, and subranges. *)
    trhs: Type.T;
    lhs_type_info, base_lhs_type_info: Type.Info;
    lhsTypeClass: Type.Class;
  BEGIN
    Msg := NIL;
    Code := M3CG.RuntimeError.Unknown;
    tlhs := Type.CheckInfo (tlhs, lhs_type_info);
    base_tlhs := Type.CheckInfo (base_tlhs, base_lhs_type_info);
    lhsTypeClass := base_lhs_type_info.class;
    Expr.TypeCheck (rhsExpr, cs);
    trhs := Expr.SemTypeOf (rhsExpr);

    IF NOT Type.IsAssignable (tlhs, trhs) THEN
      IF (tlhs # ErrType.T) AND (trhs # ErrType.T) THEN
        Error.Msg ("Types are not assignable in assignment (2.3.1).");
      END;
    ELSE
      CASE lhsTypeClass OF
      | Type.Class.Enum, Type.Class.Subrange, Type.Class.Integer,
        Type.Class.Longint =>
        CheckOrdinal (tlhs, rhsExpr, (*OUT*)Code, (*OUT*)Msg, IsError);
      | Type.Class.Ref, Type.Class.Object, Type.Class.Opaque =>
        CheckReference (tlhs, trhs, lhs_type_info);
      | Type.Class.Procedure =>
        CheckProcedure (rhsExpr, (*OUT*)Code, (*OUT*)Msg, IsError);
      | Type.Class.Set =>
        SetExpr.CheckStaticRTErrEval (rhsExpr, (*OUT*)Code, (*OUT*)Msg);
      | Type.Class.Record =>
        RecordExpr.CheckStaticRTErrEval (rhsExpr, (*OUT*)Code, (*OUT*)Msg);
      | Type.Class.Array, Type.Class.OpenArray =>
        IF ArrayType.LayoutsDiffer (tlhs, trhs)
          AND NOT ArrayType.PaddedRowsByElement (tlhs, trhs) THEN
          (* The copy is of the bits as they stand, and would put the
             elements of every row after the first in the wrong places. *)
          Error.Msg ("CM3 restriction: an array whose rows of "
                     & "non-byte-aligned elements are padded cannot be "
                     & "assigned to or from an open array of them (2.3.1).");
        END;
        ArrayExpr.CheckStaticRTErrEval (rhsExpr, (*OUT*)Code, (*OUT*)Msg);
        ArrayExpr.CheckStaticRTErrAssign
          (tlhs, rhsExpr, (*OUT*)Code, (*OUT*)Msg);
      ELSE
      END (*CASE*)
    END
  END CheckStaticRTErrExec;

PROCEDURE CheckOrdinal
  (tlhs: Type.T;  rhsExpr: Expr.T;
   VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT; IsError: BOOLEAN
  ) =
   
  VAR lmin, lmax, rmin, rmax: Target.Int;
  VAR constant: Expr.T;
  VAR reason: TEXT;
  BEGIN
    (* Range check if rhsExpr is constant. *)
    constant := Expr.ConstValue (rhsExpr);
    IF constant # NIL THEN rhsExpr := constant END;
    Expr.GetBounds (rhsExpr, rmin, rmax);
    EVAL Type.GetBounds (tlhs, lmin, lmax);
    IF TInt.LE (lmin, lmax) AND TInt.LE (rmin, rmax)
       AND (TInt.LT (lmax, rmin) OR TInt.LT (rmax, lmin)) THEN
      IF constant = NIL THEN (* Non-constant RHS, disjoint ranges. *)
        reason := "(disjoint ranges)";
(* FIXME: This is a mess.  This is a true CT error--the first case of
          expression assignability (2.3.1), i.e., assignability of types.
          When called by CheckStaticRTErrExec, (which happens for an
          assignment statement), that will already have been verified,
          so this can't happen.  But for exception with an argument, it
          type assignability seems not to be CT checked at all, which
          causes this to an if-executed warning.  The whole mechanism for
          ordinal range checks is self-inconsistent and inconsistent with
          that for procedures. *)
      ELSE reason := "(out of range)"
      END; 
      IF IsError THEN
        Error.Msg ("Constant value not assignable " & reason & " (2.3.1).");
      ELSE
        Error.Warn
          (2, "Ordinal value not assignable at runtime " & reason & " (2.3.1).");
        Code := M3CG.RuntimeError.ValueOutOfRange;
        Msg := "value out of range."
      END;
    ELSE 
    END;
  END CheckOrdinal;

PROCEDURE CheckReference
  (tlhs, trhs: Type.T;  READONLY lhs_type_info: Type.Info) =
  BEGIN
(* CHECK: Doesn't this just duplicate checks already done by Type.IsAssignable? *)
    (* Other than NIL, which is a member of every reference type, there are
       no constant reference values to do CT assignability warnings for. *) 
    IF Type.IsSubtype (trhs, tlhs) THEN
      (*ok*)
    ELSIF NOT Type.IsSubtype (tlhs, trhs) THEN
      Error.Msg ("Reference types are not assignable (2.3.1).");
    ELSIF Type.IsEqual (trhs, Addr.T, NIL) THEN 
      (* this is legal only in UNSAFE modules *)
      IF Module.IsSafe() THEN
        Error.Msg ("Unsafe implicit NARROW to ADDRESS (2.3.1).");
      END;
    ELSIF ObjectType.Is (trhs) THEN
      (*ok*)
    ELSIF lhs_type_info.isTraced THEN
      (*ok*)
    ELSE
      Error.Msg ("Expression not assignable to reference type (2.3.1).");
    END;
    (* A non-constant reference value will never be an element/field of a
       constant constructor, so not in static constant area.  The only
       constant value of any reference is NIL, and it will never fail a
       CT narrow check. *)
  END CheckReference;

PROCEDURE CheckProcedure
  (proc: Expr.T; VAR(*OUT*) Code: M3CG.RuntimeError; VAR(*OUT*) Msg: TEXT; IsError: BOOLEAN) =
  VAR obj: Value.T;
  BEGIN
    (* proc may be a nested procedure under LOOPHOLEs to procedure types
       (UserProc.ClosureSource). *)
    IF UserProc.IsNestedConstant (proc, obj) THEN
      (* Although we statically know this is an error, the rule (2.3.1) that
         it violates is one that cannot in general be checked statically.  I
         believe Modula3 is saying such cases should produce errors only at
         runtime, if/when the subject code is actually executed.
         rodney.m.bates@acm.org. *)
      IF IsError THEN (* But the mechanism exists to make it a CT error. *)
        Error.ID
          ( Value.CName (obj),
           "Nested procedure not assignable at runtime (2.3.1).");
      ELSE 
        Error.WarnID
          (2, Value.CName (obj),
           "Nested procedure not assignable at runtime (2.3.1).");
        Code := M3CG.RuntimeError.NarrowFailed;
        Msg := "Nested procedure assigned.";
      END;
    END;
  END CheckProcedure;

(*------------------------------------------------------- code generation ---*)

(*---------------------------------------- code generation: checking only ---*)

(* EXPORTED: *) 
PROCEDURE EmitRTCheck (tlhs: Type.T;  rhsExpr: Expr.T;
                       rhsVal: MSIR.Value): MSIR.Value =
  (* By the class of tlhs.  Floats, records and sets need no check; array
     shapes are checked where MSIR copies arrays. *)
  VAR
    t_lhs_base := Type.Base (tlhs); (* strip renaming and packing *)
    t_lhs_base_info: Type.Info;
    min, max: Target.Int;
  BEGIN
    IF rhsVal = NIL THEN RETURN NIL END;
    t_lhs_base := Type.CheckInfo (t_lhs_base, t_lhs_base_info);
    CASE t_lhs_base_info.class OF
    | Type.Class.Integer, Type.Class.Longint, Type.Class.Subrange,
      Type.Class.Enum =>
        IF Type.GetBounds (tlhs, min, max) THEN
          RETURN CheckExpr.EmitChecks (rhsVal, rhsExpr, min, max,
                                           M3CG.RuntimeError.ValueOutOfRange);
        END;
    | Type.Class.Object, Type.Class.Opaque, Type.Class.Ref =>
        IF Host.doNarrowChk THEN
          RETURN Narrow.Emit (rhsVal, tlhs, Expr.TypeOf (rhsExpr));
        END;
    | Type.Class.Procedure =>
        CASE UserProc.ClosureCheckKind (rhsExpr) OF
        | UserProc.ClosureCheck.Fail =>
            (* Assigning a statically nested procedure faults (2.3.1). *)
            MSIRBuilder.EmitFault (ORD (M3CG.RuntimeError.NarrowFailed));
        | UserProc.ClosureCheck.Conditional =>
            (* A procedure variable that might hold a nested procedure:
               fault if it does. *)
            MSIRBuilder.EmitClosureFault (rhsVal,
                                          ORD (M3CG.RuntimeError.NarrowFailed));
        | UserProc.ClosureCheck.None => (* statically top-level: no check *)
        END;
    ELSE (* no check *)
    END;
    RETURN rhsVal;
  END EmitRTCheck;

(* --------------------------- Compile ------------------------------ *)

(* EXPORTED: *) 
PROCEDURE DoGenRTAbort ( Code: M3CG.RuntimeError ): BOOLEAN =
  BEGIN
    CASE Code OF
    | M3CG.RuntimeError.ValueOutOfRange
    => RETURN Host.doRangeChk;
    | M3CG.RuntimeError.NarrowFailed
    => RETURN Host.doNarrowChk;
    | M3CG.RuntimeError.IncompatibleArrayShape
    => RETURN Host.doNarrowChk;
(* TODO: We should have a separate compiler switch for this one. *)
    ELSE RETURN FALSE;
    END;
  END DoGenRTAbort;

(* Externally dispatched-to: *)
PROCEDURE GetOutcome (<*UNUSED*> p: P): Stmt.Outcomes =
  BEGIN
    RETURN Stmt.Outcomes {Stmt.Outcome.FallThrough};
  END GetOutcome;

(* The address v was loaded from, or NIL if v is not the result of a load. *)
(* Copy rhsVal, of type trhs, to lhsPtr, of type tlhs, where one is an
   open array and the other a fixed array with padded rows of elements
   under a byte (ArrayType.LayoutsDiffer).  The shapes are checked. *)
PROCEDURE CopyPadded (tlhs, trhs: Type.T;  lhsPtr, rhsVal: MSIR.Value) =
  VAR
    lhsOpen := OpenArrayType.Is (Type.Base (tlhs));
    openT   := Type.Base (trhs);  fixedT := Type.Base (tlhs);
    depth, eltPack, n, total: INTEGER;
    sizes: REF ARRAY OF INTEGER;
    t, index, elt: Type.T;
    b: MSIR.Block;
    src, data: MSIR.Value;
  BEGIN
    IF lhsOpen THEN openT := Type.Base (tlhs);  fixedT := Type.Base (trhs) END;
    depth := OpenArrayType.OpenDepth (openT);
    eltPack := OpenArrayType.EltPack (openT);
    sizes := NEW (REF ARRAY OF INTEGER, depth);
    t := fixedT;  total := 1;
    FOR k := 0 TO depth - 1 DO
      IF NOT ArrayType.Split (t, index, elt)
        OR NOT TInt.ToInt (Type.Number (index), n) THEN
        MSIRBuilder.Abandon ("assignment of padded rows: no fixed shape");
        RETURN;
      END;
      sizes[k] := n;  total := total * n;  t := elt;
    END;
    b := MSIRBuilder.CurrentBlock ();
    IF lhsOpen THEN
      (* the fixed rhs repacked with its rows side by side, into the lhs's
         elements *)
      src := LoadedFrom (rhsVal);
      IF src = NIL THEN
        src := MSIR.BuildAlloca (b, "", MSIR.ValueType (rhsVal));
        MSIR.BuildStore (b, rhsVal, src);
      END;
      src := ArrayExpr.FlatData (src, sizes^, eltPack);
      IF src = NIL THEN RETURN END;
      b := MSIRBuilder.CurrentBlock ();
      data := MSIR.BuildLoad (b, "", MSIR.TPtr (MSIR.TVoid ()),
                              MSIR.RetypeValue (lhsPtr, MSIR.TPtr (MSIR.TVoid ())));
      MSIRBuilder.EmitMemcpy (data, src, (total * eltPack + Target.Byte - 1)
                                           DIV Target.Byte);
    ELSE
      (* the open rhs's elements into the fixed lhs, row by row *)
      ArrayExpr.UnflatData (lhsPtr, MSIRBuilder.OpenArrayDataPtr (b, rhsVal),
                                sizes^, eltPack);
    END;
  END CopyPadded;

PROCEDURE LoadedFrom (v: MSIR.Value): MSIR.Value =
  VAR i: MSIR.Insn;
  BEGIN
    IF MSIR.GetValueKind (v) # MSIR.ValueKind.InsnResult THEN RETURN NIL END;
    i := MSIR.ValueDefInsn (v);
    IF i = NIL OR MSIR.InsnOp (i) # MSIR.Op.Load THEN RETURN NIL END;
    RETURN MSIR.InsnOperand (i, 0);
  END LoadedFrom;

(* Dimension k (the outermost is 0) of the array value rhsVal, whose M3
   type is open there.  From the dope where only that knows it; a constant
   where rhsVal's MSIR type fixes it (the known shape of a constructor or a
   constant).  NIL if it cannot be had: the last level of an array of
   elements smaller than a byte, which MSIR holds as bytes, unless the
   front end knows the length (k = 0, staticLen). *)
PROCEDURE RhsDim (rhsVal: MSIR.Value;  k, depth, pack, staticLen: INTEGER)
  : MSIR.Value =
  VAR
    t    := MSIR.ValueType (rhsVal);
    intT := MSIR.TI (Target.Integer.size);
    rank := 0;
    wt   : MSIR.T;
    from : MSIR.Value;
    b    : MSIR.Block;
  BEGIN
    IF MSIR.Kind (t) = MSIR.TypeKind.OpenArray THEN
      rank := MSIR.OpenArrayRank (t);
      IF k < rank THEN
        RETURN MSIR.BuildOpenArraySize (MSIRBuilder.CurrentBlock (), "",
                                        rhsVal, k);
      END;
      wt := MSIR.OpenArrayElt (t);
    ELSE
      wt := t;
    END;
    FOR j := rank TO k DO
      IF wt # NIL AND MSIR.Kind (wt) = MSIR.TypeKind.FixedArray THEN
        IF j = k THEN
          IF k = depth - 1 AND pack < Target.Byte THEN
            IF k = 0 AND staticLen >= 0 THEN
              RETURN MSIR.ConstInt (intT, staticLen);
            END;
            RETURN NIL;
          END;
          RETURN MSIR.ConstInt (intT, MSIR.FixedArrayLen (wt));
        END;
        wt := MSIR.FixedArrayElt (wt);
      ELSE
        (* beyond the MSIR type's rank: in the dope rhsVal was loaded from,
           which holds every dimension *)
        from := LoadedFrom (rhsVal);
        IF from = NIL OR MSIR.Kind (t) # MSIR.TypeKind.OpenArray THEN
          RETURN NIL;
        END;
        b := MSIRBuilder.CurrentBlock ();
        RETURN MSIR.BuildLoad (b, "", intT,
                 MSIRBuilder.BuildPtrByteOff (b, "", from,
                   (M3RT.OA_sizes + k * Target.Integer.pack) DIV Target.Byte));
      END;
    END;
    RETURN NIL;
  END RhsDim;

(* At each array level, outermost first, where the lhs or the rhs is open,
   their lengths must be equal (IncompatibleArrayShape).  lhsPtr is the
   lhs's address, its dope if it is open; rhsVal is the rhs's value. *)
PROCEDURE EmitShapeChecks (lhsRepType: Type.T;  rhsExpr: Expr.T;
                           lhsPtr, rhsVal: MSIR.Value) =
  VAR
    rhsRepType: Type.T;
    lhsIndexType, rhsIndexType, lhsEltType, rhsEltType: Type.T;
    depth := 0;  rhsDepth, pack, n: INTEGER;
    intT := MSIR.TI (Target.Integer.size);
    l, r: MSIR.Value;  b: MSIR.Block;
    baseExpr := ConsExpr.Base (rhsExpr);
  BEGIN
    IF NOT Host.doNarrowChk THEN RETURN END;
    IF baseExpr # NIL THEN rhsExpr := baseExpr END;
    IF ArrayExpr.Is (rhsExpr) THEN
      (* A constructor's representation is settled by the CG walk's use of
         it (Represent); its own type says where it is open, and its MSIR
         value has the lengths. *)
      rhsRepType := Expr.TypeOf (rhsExpr);
    ELSE
      rhsRepType := Expr.RepTypeOf (rhsExpr);
    END;
    IF lhsRepType = NIL OR rhsRepType = NIL THEN RETURN END;
    lhsRepType := Type.StripPacked (lhsRepType);
    rhsRepType := Type.StripPacked (rhsRepType);
    rhsDepth := OpenArrayType.OpenDepth (rhsRepType);
    pack := Target.Byte;
    IF rhsDepth > 0 THEN pack := OpenArrayType.EltPack (rhsRepType) END;
    WHILE ArrayType.Split (lhsRepType, lhsIndexType, lhsEltType)
          AND ArrayType.Split (rhsRepType, rhsIndexType, rhsEltType) DO
      IF lhsIndexType # NIL AND rhsIndexType # NIL THEN
        (* Both are fixed here and within: assignability made them equal. *)
        RETURN;
      END;
      l := NIL;  r := NIL;
      IF lhsIndexType = NIL THEN
        IF lhsPtr = NIL THEN RETURN END;
        b := MSIRBuilder.CurrentBlock ();
        l := MSIR.BuildLoad (b, "", intT,
               MSIRBuilder.BuildPtrByteOff (b, "", lhsPtr,
                 (M3RT.OA_sizes + depth * Target.Integer.pack) DIV Target.Byte));
      ELSIF TInt.ToInt (Type.Number (lhsIndexType), n) THEN
        l := MSIR.ConstInt (intT, n);
      END;
      IF rhsIndexType = NIL THEN
        r := RhsDim (rhsVal, depth, rhsDepth, pack,
                         Expr.StaticLength (rhsExpr));
      ELSIF TInt.ToInt (Type.Number (rhsIndexType), n) THEN
        r := MSIR.ConstInt (intT, n);
      END;
      IF l # NIL AND r # NIL THEN
        MSIRBuilder.EmitShapeCheck
          (l, r, ORD (M3CG.RuntimeError.IncompatibleArrayShape));
      END;
      INC (depth);
      lhsRepType := lhsEltType;
      rhsRepType := rhsEltType;
    END;
  END EmitShapeChecks;

PROCEDURE FixedArrayValue (tlhs: Type.T;  rhs: Expr.T;
                           rhsVal: MSIR.Value): MSIR.Value =
  VAR lt: MSIR.T;  b: MSIR.Block;  dPtr: MSIR.Value;
      map: MSIR.GcMapBytes := NIL;  bytes := 0;
  BEGIN
    IF rhsVal = NIL THEN RETURN NIL END;
    EmitShapeChecks (tlhs, rhs, NIL, rhsVal);
    IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
    IF MSIR.Kind (MSIR.ValueType (rhsVal)) # MSIR.TypeKind.OpenArray THEN
      RETURN rhsVal;
    END;
    lt := MSIRType.Translate (tlhs);
    IF lt = NIL OR MSIR.Kind (lt) # MSIR.TypeKind.FixedArray THEN
      MSIRBuilder.Abandon ("open array to a fixed array: type not translatable");
      RETURN NIL;
    END;
    (* The dope's data pointer addresses the elements, row-major, as a fixed
       array of the same shape lays them out. *)
    b := MSIRBuilder.CurrentBlock ();
    dPtr := MSIRBuilder.OpenArrayDataPtr (b, rhsVal);
    IF ArrayType.LayoutsDiffer (tlhs, Expr.TypeOf (rhs)) THEN
      (* except that its rows are padded, and the open array's are not *)
      VAR tmp := MSIR.BuildAlloca (b, "", lt);
      BEGIN
        CopyPadded (tlhs, Expr.TypeOf (rhs), tmp, rhsVal);
        RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", lt, tmp);
      END;
    END;
    (* Elements read from outside the frame: the block read barrier on them
       where the front end decides (#1388).  Expr.Compile (rhs) loaded only
       the dope. *)
    IF Expr.CopyNeedsBarrier (rhs) THEN
      map := MSIRType.LoadBarrier (tlhs, bytes);
    END;
    RETURN MSIRBuilder.LoadBlock (MSIR.RetypeValue (dPtr, MSIR.TPtr (lt)), lt,
                                  map, bytes);
  END FixedArrayValue;

PROCEDURE Compile (p: P) =
  VAR
    lhsPtr    : MSIR.Value;
    rhsVal    : MSIR.Value;
    container : MSIR.Value;
    loc       : MSIRBitLoc.T;
  BEGIN
    IF Expr.BitLoc (p.lhs, loc) THEN
      (* Sub-byte field or element, or a bit-field WITH alias (`WITH s =
         rec.bitf DO s := v`): no byte address; read-modify-write at its bit
         location, whose base is evaluated once (B8). *)
      rhsVal := Expr.Compile (p.rhs);
      IF rhsVal = NIL THEN RETURN END;
      (* Range-check as for a byte-addressed ordinal (below). *)
      VAR lmin, lmax: Target.Int;
      BEGIN
        IF Type.GetBounds (Expr.TypeOf (p.lhs), lmin, lmax) THEN
          EVAL CheckExpr.EmitChecks (rhsVal, p.rhs, lmin, lmax,
                                         M3CG.RuntimeError.ValueOutOfRange);
        END;
      END;
      MSIRBuilder.InsertBitLoc (loc, rhsVal);
      Expr.NoteWrite (p.lhs);
      RETURN;
    END;
    IF MSIRBuilder.IsAbandoned () THEN RETURN END;
    (* container: the heap object holding the lhs, for the write barrier *)
    lhsPtr := Expr.HeapLValue (p.lhs, container);
    (* No barrier unless the value stored can hold a traced reference;
       storing NIL creates none. *)
    VAR rInfo: Type.Info;
    BEGIN
      EVAL Type.CheckInfo (Expr.TypeOf (p.rhs), rInfo);
      IF NOT rInfo.isTraced THEN container := NIL END;
    END;
    IF lhsPtr = NIL THEN
      MSIRBuilder.Abandon ("assignment: designator has no lvalue");
      RETURN;
    END;
    rhsVal := Expr.Compile (p.rhs);
    IF rhsVal = NIL THEN RETURN END;
    (* The checks an assignment to this lhs type needs. *)
    rhsVal := EmitRTCheck (Expr.TypeOf (p.lhs), p.rhs, rhsVal);
    IF rhsVal = NIL THEN RETURN END;
    (* An array with an open side: the shapes, before anything is copied. *)
    EmitShapeChecks (Expr.RepTypeOf (p.lhs), p.rhs, lhsPtr, rhsVal);
    IF MSIRBuilder.IsAbandoned () THEN RETURN END;
    (* Coerce nil constant to match the slot's element type for untraced pointer stores.
       NIL compiles as gc_ref void but untraced pointer slots have type ptr T. *)
    IF MSIR.GetValueKind (rhsVal) = MSIR.ValueKind.ConstNil THEN
      VAR slotT := MSIR.ValueType (lhsPtr);
          eltT  := MSIR.EltType (slotT);
      BEGIN
        (* A gc_slot T holds a gc_ref T, not a T: NIL stored into a traced
           field must stay a reference (c064: x.y := NIL, y a REF INTEGER,
           became "store i64 null"). *)
        IF MSIR.Kind (slotT) = MSIR.TypeKind.GcSlot THEN
          eltT := MSIR.TGcRef (eltT);
        END;
        IF MSIR.Kind (eltT) # MSIR.TypeKind.Void AND
           NOT MSIR.Equal (eltT, MSIR.ValueType (rhsVal)) THEN
          rhsVal := MSIR.RetypeValue (rhsVal, eltT);
        END;
      END;
    END;
    (* Coerce narrower integer value to match wider slot element type, and
       truncate wider values to narrower packed slots.
       - Widening: CHAR (i8) → WIDECHAR (i16): ZExt (unsigned ordinals).
       - Narrowing: i64 → i8 for BITS 8 FOR [0..255] packed element stores. *)
    BEGIN
      VAR slotT   := MSIR.ValueType (lhsPtr);
          eltT    := MSIR.EltType (slotT);
          rhsT    := MSIR.ValueType (rhsVal);
          dstBits := MSIR.BitWidth (eltT);
          srcBits := MSIR.BitWidth (rhsT);
      BEGIN
        IF dstBits > 0 AND srcBits > 0 AND NOT MSIR.Equal (eltT, rhsT) THEN
          IF dstBits > srcBits THEN
            rhsVal := MSIR.BuildZExt (MSIRBuilder.CurrentBlock(), "", rhsVal, eltT);
          ELSIF dstBits < srcBits THEN
            rhsVal := MSIR.BuildINarrow (MSIRBuilder.CurrentBlock(), "", rhsVal, eltT);
          END;
        END;
      END;
    END;
    (* An array whose rows of elements under a byte are padded, to or from
       an open array of them, whose rows are side by side (#1522): the
       elements, each where its own layout puts it. *)
    IF ArrayType.LayoutsDiffer (Expr.TypeOf (p.lhs), Expr.TypeOf (p.rhs)) THEN
      CopyPadded (Expr.TypeOf (p.lhs), Expr.TypeOf (p.rhs), lhsPtr, rhsVal);
      RETURN;
    END;
    (* Handle array-type copies.  Same-type FixedArray falls through to
       BuildStore below (load+store is valid LLVM IR for value-typed arrays).
       OpenArray ← OpenArray (same or different types) CANNOT fall through —
       that copies the fat-pointer descriptor (data ptr + sizes), not the element
       data (p056: SUBARRAY(x,0,i) := SUBARRAY(y,0,j) copied the dope, x unchanged).
       Trigger the array-copy dispatcher whenever either side involves an OpenArray,
       OR when both are FixedArray of different MSIR types. *)
    BEGIN
      VAR slotT   := MSIR.ValueType (lhsPtr);
          eltT    := MSIR.EltType (slotT);
          rhsT    := MSIR.ValueType (rhsVal);
          eltIsOA := MSIR.Kind (eltT) = MSIR.TypeKind.OpenArray;
          rhsIsOA := MSIR.Kind (rhsT) = MSIR.TypeKind.OpenArray;
          eltIsFA := MSIR.Kind (eltT) = MSIR.TypeKind.FixedArray;
          rhsIsFA := MSIR.Kind (rhsT) = MSIR.TypeKind.FixedArray;
      BEGIN
        IF eltIsOA OR rhsIsOA OR
           (NOT MSIR.Equal (eltT, rhsT) AND (eltIsFA OR rhsIsFA)) THEN
          (* The array-copy dispatcher below writes via memcpy / whole-array
             stores, which bypass BuildGcStore's single-slot write barrier.
             When the destination lives in a HEAP object (Expr.CompileLValue
             left a pending container) and the copied content carries traced
             refs, the container must still be marked dirty, or the incremental/
             generational collector never re-scans it and the newly stored
             refs go stale after the next moving collection (stage-2
             self-hosted cm3: flaky method dispatch into vtable data). *)
          IF container # NIL THEN
            VAR cInfo: Type.Info;
            BEGIN
              EVAL Type.CheckInfo (Expr.TypeOf (p.lhs), cInfo);
              IF cInfo.isTraced THEN
                MSIR.BuildGcDirty (MSIRBuilder.CurrentBlock (), container);
              END;
            END;
          END;
          IF MSIR.Kind (eltT) = MSIR.TypeKind.FixedArray AND
             MSIR.Kind (rhsT) = MSIR.TypeKind.OpenArray  AND
             MSIR.OpenArrayRank (rhsT) = 1               AND
             MSIR.Equal (MSIR.FixedArrayElt (eltT), MSIR.OpenArrayElt (rhsT)) THEN
            (* FixedArray ← rank-1 OpenArray, matching element types:
               extract data pointer from dope, typed load, store. *)
            VAR blk2 := MSIRBuilder.CurrentBlock ();
                zero := MSIR.ConstInt (MSIR.TI (Target.Integer.size), 0);
                dPtr := MSIR.BuildOpenArrayElemAddr (blk2, "", rhsVal,
                          ARRAY OF MSIR.Value {zero});
                tPtr := MSIR.RetypeValue (dPtr, MSIR.TPtr (eltT));
                arr  := MSIRBuilder.LoadCopied (tPtr, eltT);
            BEGIN
              MSIR.BuildStore (MSIRBuilder.CurrentBlock (), arr, lhsPtr);
              BarrierAfterCopy (p, lhsPtr);
            END;
          ELSIF NOT eltIsOA AND rhsIsOA THEN
            (* FixedArray ← OpenArray, element types differ in MSIR (e.g. nested
               arrays: TFixedArray(n,TFixedArray(m,T)) ← TOpenArray(1,TOpenArray(1,T))).
               M3 type safety guarantees compatible byte sizes; use a compile-time
               memcpy from the open-array data pointer.  Likewise a fixed
               array that is a view of a variable of another type (LOOPHOLE
               (ref, ARRAY [0..7] OF CHAR) := open): the bytes. *)
            VAR blk2    := MSIRBuilder.CurrentBlock ();
                lhsInfo : Type.Info;
                rhsRank := MSIR.OpenArrayRank (rhsT);
                zeros   := NEW (REF ARRAY OF MSIR.Value, rhsRank);
                srcPtr  : MSIR.Value;
                nBytes  : INTEGER;
            BEGIN
              (* elem_addr needs one index per dope rank (flat rank-N model). *)
              FOR k := 0 TO rhsRank - 1 DO
                zeros[k] := MSIR.ConstInt (MSIR.TI (Target.Integer.size), 0);
              END;
              srcPtr := MSIR.BuildOpenArrayElemAddr (blk2, "", rhsVal, zeros^);
              EVAL Type.CheckInfo (Expr.TypeOf (p.lhs), lhsInfo);
              nBytes := lhsInfo.size DIV Target.Char.size;
              MSIRBuilder.EmitMemcpy (lhsPtr, srcPtr, nBytes,
                                      whole := MSIRType.CanMix (Expr.TypeOf (p.lhs)));
              BarrierAfterCopy (p, lhsPtr);
            END;
          ELSIF MSIR.Kind (eltT) = MSIR.TypeKind.OpenArray AND
                MSIR.Kind (rhsT) = MSIR.TypeKind.FixedArray THEN
            (* OpenArray ← FixedArray (any element types): load data_ptr from
               LHS dope and store the fixed-array value there.  M3 type safety
               guarantees compatible byte sizes. *)
            VAR blk2   := MSIRBuilder.CurrentBlock ();
                rawPtr := MSIR.RetypeValue (lhsPtr, MSIR.TPtr (MSIR.TVoid ()));
                dPtr   := MSIR.BuildLoad (blk2, "", MSIR.TPtr (MSIR.TVoid ()), rawPtr);
                sPtr   := MSIR.RetypeValue (dPtr, MSIR.TPtr (rhsT));
            BEGIN
              MSIR.BuildStore (MSIRBuilder.CurrentBlock (), rhsVal, sPtr);
            END;
          ELSIF MSIR.Kind (eltT) = MSIR.TypeKind.OpenArray AND
                MSIR.Kind (rhsT) = MSIR.TypeKind.OpenArray THEN
            (* Open ← Open: dynamic memcpy of element data.
               Load both dopes as open-array values, then use BuildOpenArrayElemAddr
               to get each data pointer (element [0,...] addr = start of data block).
               MSIR rank may be < M3 open depth (e.g. ARRAY OF ARRAY OF T has rank-1
               MSIR dope but open depth 2).  For those extra dimensions, load directly
               from the raw rhs dope pointer (which the heap allocator stores at the
               same offsets as a rank-N dope: { ptr, dim0, dim1, ... }). *)
            VAR blk2         := MSIRBuilder.CurrentBlock ();
                intT         := MSIR.TI (Target.Integer.size);
                lhsRank      := MSIR.OpenArrayRank (eltT);
                rhsRank      := MSIR.OpenArrayRank (rhsT);
                rhsM3Depth   := OpenArrayType.OpenDepth (Expr.TypeOf (p.rhs));
                lhsZeros     := NEW (REF ARRAY OF MSIR.Value, lhsRank);
                rhsZeros     := NEW (REF ARRAY OF MSIR.Value, rhsRank);
            BEGIN
              FOR k := 0 TO lhsRank - 1 DO lhsZeros[k] := MSIR.ConstInt (intT, 0) END;
              FOR k := 0 TO rhsRank - 1 DO rhsZeros[k] := MSIR.ConstInt (intT, 0) END;
              VAR lhsOA      := MSIR.BuildLoad (blk2, "", eltT, lhsPtr);
                  dstDataPtr := MSIR.BuildOpenArrayElemAddr (blk2, "", lhsOA, lhsZeros^);
                  srcDataPtr := MSIR.BuildOpenArrayElemAddr (blk2, "", rhsVal, rhsZeros^);
                  totalElts  := MSIR.BuildOpenArraySize (blk2, "", rhsVal, 0);
              BEGIN
                FOR k := 1 TO rhsRank - 1 DO
                  totalElts := MSIR.BuildIMul (blk2, "", totalElts,
                                 MSIR.BuildOpenArraySize (blk2, "", rhsVal, k));
                END;
                (* Extra open dims (rhs M3 depth > MSIR rank): the heap dope stores
                   all dims at { ptr, dim0, dim1, ... }.  Load extras from the
                   raw rhs dope pointer (offset shapeB + k * ipB for dim_k). *)
                IF rhsM3Depth > rhsRank THEN
                  (* The dope rhsVal was loaded from holds the extra dims.  Use
                     that address rather than compiling p.rhs a second time,
                     which duplicated the rhs's code and side effects (a
                     constructor was built twice) and left blk2 stale: the
                     second compile could split the block (p269). *)
                  VAR rhsDopePtr := LoadedFrom (rhsVal);
                      shapeB     := M3RT.OA_sizes DIV Target.Byte;
                      ipB        := Target.Integer.size DIV Target.Byte;
                  BEGIN
                    IF rhsDopePtr = NIL THEN
                      MSIRBuilder.Abandon
                        ("open array assignment: rhs dope has extra dims but no address");
                      RETURN;
                    END;
                    (* An extra dimension the MSIR element type fixes (a
                       constructor's known shape: openarray<3> [3][2]T for
                       5 open levels) is a constant; only the others are in
                       the dope.  Loading a fixed one read past a rank-N
                       dope's end (p269: the copy's size came from stack
                       garbage). *)
                    VAR wt := MSIR.OpenArrayElt (rhsT);
                    BEGIN
                      FOR k := rhsRank TO rhsM3Depth - 1 DO
                        blk2 := MSIRBuilder.CurrentBlock ();
                        IF wt # NIL AND MSIR.Kind (wt) = MSIR.TypeKind.FixedArray THEN
                          VAR len  := MSIR.FixedArrayLen (wt);
                              pack := OpenArrayType.EltPack (Expr.TypeOf (p.rhs));
                          BEGIN
                            IF k = rhsM3Depth - 1 AND 0 < pack
                               AND pack < Target.Byte THEN
                              (* sub-byte deepest level: a byte array, so
                                 FixedArrayLen is its byte count *)
                              len := len * Target.Byte DIV pack;
                            END;
                            totalElts := MSIR.BuildIMul (blk2, "", totalElts,
                                           MSIR.ConstInt (intT, len));
                          END;
                          wt := MSIR.FixedArrayElt (wt);
                        ELSE
                          totalElts := MSIR.BuildIMul (blk2, "", totalElts,
                                         MSIR.BuildLoad (blk2, "", intT,
                                           MSIRBuilder.BuildPtrByteOff (blk2, "", rhsDopePtr,
                                                                         shapeB + k * ipB)));
                          wt := NIL;
                        END;
                      END;
                    END;
                  END;
                END;
                (* EltPack from RHS type: accounts for fixed inner dims in the rhs
                   element size.  e.g. ARRAY OF ARRAY[0..9] OF T: EltPack = sizeof(T)*10.
                   Extra open dims (counted above) are NOT in EltPack — no double-count.
                   Bit-accurate: sub-byte packs (BITS 4) made  pack DIV Byte  zero. *)
                VAR packBits   := OpenArrayType.EltPack (Expr.TypeOf (p.rhs));
                    totalBytes : MSIR.Value;
                BEGIN
                  IF packBits MOD Target.Byte = 0 THEN
                    totalBytes := MSIR.BuildIMul (blk2, "", totalElts,
                                    MSIR.ConstInt (intT, packBits DIV Target.Byte));
                  ELSE
                    totalBytes := MSIR.BuildILShr (blk2, "",
                                    MSIR.BuildIAdd (blk2, "",
                                      MSIR.BuildIMul (blk2, "", totalElts,
                                        MSIR.ConstInt (intT, packBits)),
                                      MSIR.ConstInt (intT, Target.Byte - 1)),
                                    MSIR.ConstInt (intT, 3));
                  END;
                  (* The two may be parts of one array (SUBARRAY (a, 0, n) :=
                     SUBARRAY (a, 1, n)): a copy that allows overlap. *)
                  MSIRBuilder.EmitMemmoveDyn (dstDataPtr, srcDataPtr, totalBytes,
                                              whole := MSIRType.CanMix (Expr.TypeOf (p.rhs)));
                  (* The elements came from the rhs's storage: the block
                     read barrier on them (#1388), per element. *)
                  IF packBits MOD Target.Byte = 0
                     AND Expr.CopyNeedsBarrier (p.rhs) THEN
                    MSIRBuilder.EmitLoadBlock (
                      dstDataPtr,
                      MSIRType.BlockMap (
                        OpenArrayType.NonopenEltType (Expr.TypeOf (p.rhs))),
                      totalElts, packBits DIV Target.Byte);
                  END;
                END;
              END;
            END;
          ELSIF MSIR.Kind (rhsT) = MSIR.TypeKind.FixedArray THEN
            (* FixedArray rhs stored to a slot whose element type is opaque
               (e.g. record field via ptr @) or has a different MSIR
               representation (e.g. ByteArrayFallback vs structured type).
               Both sides have the same M3 type so byte sizes match; retype
               lhsPtr to ptr(rhsT) and store. *)
            MSIR.BuildStore (MSIRBuilder.CurrentBlock (),
                             rhsVal,
                             MSIR.RetypeValue (lhsPtr, MSIR.TPtr (rhsT)));
          ELSE
            MSIRBuilder.Abandon ("array-type store mismatch not yet supported in MSIR");
          END;
          Expr.NoteWrite (p.lhs);
          RETURN;
        END;
      END;
    END;
    (* Use CurrentBlock() after RHS compilation: a call in the RHS (via
       EmitCall inside a TRY) may switch curBlock to a new continuation block. *)
    IF MSIR.Kind (MSIR.ValueType (lhsPtr)) = MSIR.TypeKind.GcSlot THEN
      MSIR.BuildGcStore (MSIRBuilder.CurrentBlock(), lhsPtr, rhsVal, container);
    ELSE
      (* A heap-resident AGGREGATE destination (record/array field of a heap
         object) is typed TPtr, not GcSlot, so it misses BuildGcStore's
         barrier; when its content carries traced refs the container must
         still be dirtied for the incremental/generational collector. *)
      IF container # NIL THEN
        VAR cInfo: Type.Info;
        BEGIN
          EVAL Type.CheckInfo (Expr.TypeOf (p.lhs), cInfo);
          IF cInfo.isTraced THEN
            MSIR.BuildGcDirty (MSIRBuilder.CurrentBlock (), container);
          END;
        END;
      END;
      IF NOT CopyWhole (Expr.TypeOf (p.lhs), lhsPtr, rhsVal) THEN
        MSIR.BuildStore (MSIRBuilder.CurrentBlock(), rhsVal, lhsPtr);
      END;
    END;
    Expr.NoteWrite (p.lhs);
  END Compile;

PROCEDURE CopyWhole (t: Type.T;  lhsPtr, rhsVal: MSIR.Value): BOOLEAN =
  (* If rhsVal is a record or array, just loaded, that the C compiler or
     LLVM would copy to lhsPtr by calling memcpy, and it holds scalars that
     must not be copied in parts, copy it from where it was loaded with
     RTMisc.CopyElements.  Smaller ones they copy in line, in the widest
     pieces that fit. *)
  CONST InLine = 64;  (* bytes; 16 if not whole words *)
  VAR info: Type.Info;  src: MSIR.Value;  bytes: INTEGER;
  BEGIN
    IF NOT MSIR.IsLarge (MSIR.ValueType (rhsVal)) THEN RETURN FALSE END;
    EVAL Type.CheckInfo (t, info);
    IF info.size MOD Target.Byte # 0 THEN RETURN FALSE END;
    bytes := info.size DIV Target.Byte;
    IF bytes <= 16 OR (bytes <= InLine AND info.size MOD Target.Word.size = 0) THEN
      RETURN FALSE;
    END;
    src := LoadedFrom (rhsVal);
    IF src = NIL OR NOT MSIRType.CanMix (t) THEN RETURN FALSE END;
    MSIRBuilder.EmitMemcpy (lhsPtr, src, bytes, whole := TRUE);
    RETURN TRUE;
  END CopyWhole;

PROCEDURE BarrierAfterCopy (p: P;  lhsPtr: MSIR.Value) =
  (* The fixed-size lhs was filled by a copy straight from the rhs's
     storage (an open array's elements): the block read barrier on it where
     the front end decides (#1388).  A fixed-size rhs value needs none here:
     it was loaded through MSIRBuilder.LoadBlock. *)
  BEGIN
    IF OpenArrayType.Is (Expr.TypeOf (p.rhs))
       AND Expr.CopyNeedsBarrier (p.rhs) THEN
      MSIRBuilder.EmitLoadBlock (lhsPtr,
                                 MSIRType.BlockMap (Expr.TypeOf (p.lhs)));
    END;
  END BarrierAfterCopy;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.CaptureLV (p.lhs, ca);
    Expr.Capture (p.rhs, ca);
  END Capture;

BEGIN
END AssignStmt.
