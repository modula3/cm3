(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Swap.mg                                               *)

GENERIC MODULE Swap (Rep, Atomic);

IMPORT CallExpr, Expr, ExprRep, Procedure, Target, TInt, M3ID;
IMPORT Value, Formal, Type, ProcType, Error, EnumExpr;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR order: Target.Int;  t: Type.T;  z: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    IF EnumExpr.Split (ce.args[2], order, t) AND TInt.ToInt (order, z) THEN
      (* every order is allowed *)
    ELSE
      Error.Msg ("order must be an enumeration constant");
    END;
    ce.type := Rep.T;
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    container : MSIR.Value;
    ptr       := Expr.HeapLValue (ce.args[0], container);
    val       := Expr.Compile (ce.args[1]);
    b         := MSIRBuilder.CurrentBlock ();
    elemT     := MSIRType.TranslateResult (Rep.T);
    atomT     := MSIRBuilder.AtomicWordType (elemT, arith := FALSE);
    order     : Target.Int;  t: Type.T;  z: INTEGER;  ord: MSIR.MemOrder;
    info      : Type.Info;
    old       : MSIR.Value;
  BEGIN
    IF ptr = NIL OR val = NIL THEN RETURN NIL END;
    val := MSIRBuilder.AtomicWord (b, val, atomT);
    (* The heap object holding "var" gets the write barrier only for a
       traced value, as master's PrepLValue (traced := TRUE). *)
    EVAL Type.CheckInfo (Rep.T, info);
    IF NOT info.isTraced THEN container := NIL END;
    IF EnumExpr.Split(ce.args[2], order, t) AND TInt.ToInt(order, z)
      THEN ord := VAL(z, MSIR.MemOrder);
      ELSE ord := MSIR.MemOrder.SeqCst;
    END;
    (* The old value, a traced reference loaded from global, heap or
       indirect storage, gets the read barrier, as an ordinary load does;
       the decision, either way, is recorded (D30). *)
    old := MSIR.BuildAtomicRMW(b, "", MSIR.AtomicRMWOp.Xchg, ptr, val, ord,
                               container,
                 barrier := MSIR.Decided [
                              Expr.LoadNeedsBarrier (ce.args[0], Rep.T)]);
    Expr.NoteWrite (ce.args[0]);
    RETURN MSIRBuilder.AtomicUnword (b, old, elemT,
                                     MSIRType.ComputeType (Rep.T));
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
    val := Formal.NewBuiltin ("val", 1, Rep.T);
    order := Formal.Info { name := M3ID.Add ("order"),
                           mode := Formal.Mode.mVALUE,
                           offset := 2,
                           type := Atomic.Order,
                           dfault := Atomic.Sequential,
                           unused := FALSE,
                           trace := NIL };
    t0 := ProcType.New (Rep.T, Formal.New (var), val, Formal.New (order));
  BEGIN
    Z := CallExpr.NewMethodList (2, 3, FALSE, TRUE, TRUE, Rep.T,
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
    Procedure.DefinePredefined ("Swap", Z, FALSE, t0);
    formals := ProcType.Formals (t0);
  END Initialize;

BEGIN
END Swap.
