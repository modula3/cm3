(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Load.mg                                               *)

GENERIC MODULE Load (Rep, Atomic);

IMPORT M3CG, CallExpr, Expr, ExprRep, Procedure, Target, TInt, M3ID;
IMPORT Value, Formal, Type, ProcType, Error, EnumExpr;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR order: Target.Int;  t: Type.T;  z: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    IF EnumExpr.Split (ce.args[1], order, t) AND TInt.ToInt (order, z) THEN
      CASE z OF
      | ORD(M3CG.MemoryOrder.Release) =>
        Error.Msg ("Order.Release not allowed on Load");
      | ORD(M3CG.MemoryOrder.AcquireRelease) =>
        Error.Msg ("Order.AcquireRelease not allowed on Load");
      ELSE
        (* ok *)
      END;
    ELSE
      Error.Msg ("order must be an enumeration constant");
    END;
    ce.type := Rep.T;
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    ptr    := Expr.CompileLValue (ce.args[0]);
    b      := MSIRBuilder.CurrentBlock ();
    elemT  := MSIRType.TranslateResult (Rep.T);
    atomT  := MSIRBuilder.AtomicWordType (elemT, arith := FALSE);
    order  : Target.Int;  t: Type.T;  z: INTEGER;  ord: MSIR.MemOrder;
    loaded : MSIR.Value;
  BEGIN
    IF ptr = NIL THEN RETURN NIL END;
    IF EnumExpr.Split(ce.args[1], order, t) AND TInt.ToInt(order, z)
      THEN ord := VAL(z, MSIR.MemOrder);
      ELSE ord := MSIR.MemOrder.SeqCst;
    END;
    (* A traced reference loaded from global, heap or indirect storage gets
       the read barrier, as an ordinary load does; the decision, either way,
       is recorded (D30). *)
    loaded := MSIR.BuildAtomicLoad(b, "", atomT, ptr, ord,
                barrier := MSIR.Decided [
                             Expr.LoadNeedsBarrier (ce.args[0], Rep.T)]);
    RETURN MSIRBuilder.AtomicUnword (b, loaded, elemT,
                                     MSIRType.ComputeType (Rep.T));
  END Compile;

PROCEDURE Initialize () =
  VAR
    var := Formal.Info { name := M3ID.Add ("var"),
                         mode := Formal.Mode.mREADONLY,
                         offset := 0,
                         type := Atomic.T,
                         dfault := NIL,
                         unused := FALSE,
                         trace := NIL };
    order := Formal.Info { name := M3ID.Add ("order"),
                           mode := Formal.Mode.mVALUE,
                           offset := 1,
                           type := Atomic.Order,
                           dfault := Atomic.Sequential,
                           unused := FALSE,
                           trace := NIL };
    t0 := ProcType.New (Rep.T, Formal.New (var), Formal.New (order));
  BEGIN
    Z := CallExpr.NewMethodList (1, 2, FALSE, TRUE, TRUE, Rep.T,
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
    Procedure.DefinePredefined ("Load", Z, FALSE, t0);
    formals := ProcType.Formals (t0);
  END Initialize;

BEGIN
END Load.
