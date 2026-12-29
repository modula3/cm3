(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: CompareSwap.mg                                        *)

GENERIC MODULE CompareSwap (Rep, Atomic);

IMPORT M3CG, CallExpr, Expr, ExprRep, Procedure, Target, TInt, M3ID;
IMPORT Value, Formal, Type, ProcType, Error, EnumExpr, Bool;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR order: Target.Int;  t: Type.T;  success, failure: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    IF EnumExpr.Split (ce.args[3], order, t) AND TInt.ToInt (order, success) THEN
      (* every order is allowed *)
    ELSE
      success := ORD(M3CG.MemoryOrder.Sequential);
      Error.Msg ("success must be an enumeration constant");
    END;
    IF EnumExpr.Split (ce.args[4], order, t) AND TInt.ToInt (order, failure) THEN
      CASE failure OF
      | ORD(M3CG.MemoryOrder.Release) =>
        Error.Msg ("Order.Release not allowed for failure");
      | ORD(M3CG.MemoryOrder.AcquireRelease) =>
        Error.Msg ("Order.AcquireRelease not allowed for failure");
      ELSE
        (* ok *)
      END;
    ELSE
      failure := ORD(M3CG.MemoryOrder.Sequential);
      Error.Msg ("failure must be an enumeration constant");
    END;
    IF failure > success THEN
      Error.Msg ("failure is stronger than success");
    END;
    ce.type := Bool.T;
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    container, expContainer : MSIR.Value;
    varPtr    := Expr.HeapLValue (ce.args[0], container);
    expPtr    := Expr.HeapLValue (ce.args[1], expContainer);
    desired   := Expr.Compile (ce.args[2]);
    b         := MSIRBuilder.CurrentBlock ();
    elemT     := MSIRType.TranslateResult (Rep.T);
    atomT     := MSIRBuilder.AtomicWordType (elemT, arith := FALSE);
    order     : Target.Int;  t: Type.T;  succZ, failZ: INTEGER;
    succOrd, failOrd: MSIR.MemOrder;
    desVal, ok: MSIR.Value;
    info      : Type.Info;
  BEGIN
    IF varPtr = NIL OR expPtr = NIL OR desired = NIL THEN RETURN NIL END;
    (* Both "var" and "expected" may be written, so a heap object holding
       either is dirtied when the value is traced, as master's
       PrepLValue (traced := TRUE) does: "var"'s by the cmpxchg's write
       barrier, "expected"'s here, since the write-back may store a
       reference into it. *)
    EVAL Type.CheckInfo (Rep.T, info);
    IF NOT info.isTraced THEN
      container := NIL;
    ELSIF expContainer # NIL THEN
      MSIR.BuildGcDirty (b, expContainer);
    END;
    desVal := MSIRBuilder.AtomicWord (b, desired, atomT);
    IF EnumExpr.Split(ce.args[3], order, t) AND TInt.ToInt(order, succZ)
      THEN succOrd := VAL(succZ, MSIR.MemOrder);
      ELSE succOrd := MSIR.MemOrder.SeqCst;
    END;
    IF EnumExpr.Split(ce.args[4], order, t) AND TInt.ToInt(order, failZ)
      THEN failOrd := VAL(failZ, MSIR.MemOrder);
      ELSE failOrd := MSIR.MemOrder.SeqCst;
    END;
    ok := MSIR.BuildAtomicCmpXchg(b, "", atomT, varPtr, expPtr, desVal,
                                  succOrd, failOrd, container);
    IF Expr.LoadNeedsBarrier (ce.args[0], Rep.T) THEN
      (* On failure the value in "var", a traced reference from global,
         heap or indirect storage, is written to "expected", so it gets
         the read barrier, as an ordinary load does (D30).  On success
         "expected" still holds the caller's own reference, and the
         barrier passes it at once. *)
      EVAL MSIRBuilder.LoadTracedRef (expPtr, elemT, barrier := TRUE);
    END;
    Expr.NoteWrite (ce.args[0]);
    Expr.NoteWrite (ce.args[1]);
    (* at machine width, as every BOOLEAN expression: the cmpxchg's result is
       an i1 *)
    RETURN MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", ok,
                           MSIR.TI (Target.Integer.size));
  END Compile;

PROCEDURE Initialize () =
  VAR
    var := Formal.Info { name := M3ID.Add ("var"),
                         mode := Formal.Mode.mVAR,
                         offset := 0,
                         type := Atomic.T,
                         dfault := NIL,
                         unused := FALSE,
                         trace := NIL };
    expected := Formal.Info { name := M3ID.Add ("expected"),
                              mode := Formal.Mode.mVAR,
                              offset := 1,
                              type := Rep.T,
                              dfault := NIL,
                              unused := FALSE,
                              trace := NIL };
    desired := Formal.NewBuiltin ("desired", 2, Rep.T);
    success := Formal.Info { name := M3ID.Add ("success"),
                             mode := Formal.Mode.mVALUE,
                             offset := 3,
                             type := Atomic.Order,
                             dfault := Atomic.Sequential,
                             unused := FALSE,
                             trace := NIL };
    failure := Formal.Info { name := M3ID.Add ("failure"),
                             mode := Formal.Mode.mVALUE,
                             offset := 4,
                             type := Atomic.Order,
                             dfault := Atomic.Sequential,
                             unused := FALSE,
                             trace := NIL };
    t0 := ProcType.New (Bool.T, Formal.New (var), Formal.New (expected),
                        desired, Formal.New (success), Formal.New (failure));
  BEGIN
    Z := CallExpr.NewMethodList (3, 5, FALSE, TRUE, TRUE, Bool.T,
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
    Procedure.DefinePredefined ("CompareSwap", Z, FALSE, t0);
    formals := ProcType.Formals (t0);
  END Initialize;

BEGIN
END CompareSwap.
