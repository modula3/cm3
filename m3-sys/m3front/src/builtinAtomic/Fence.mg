(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Fence.mg                                              *)

GENERIC MODULE Fence (Atomic);

IMPORT CallExpr, Expr, ExprRep, Procedure, Target, TInt, M3ID;
IMPORT Value, Formal, Type, ProcType, Error, EnumExpr;
IMPORT MSIR, MSIRBuilder;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR order: Target.Int;  t: Type.T;  z: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    IF EnumExpr.Split (ce.args[0], order, t) AND TInt.ToInt (order, z) THEN
      (* every order is allowed *)
    ELSE
      Error.Msg ("order must be an enumeration constant");
    END;
    ce.type := NIL;
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR order: Target.Int;  t: Type.T;  z: INTEGER;  ord: MSIR.MemOrder;
  BEGIN
    IF EnumExpr.Split (ce.args[0], order, t) AND TInt.ToInt (order, z)
      THEN ord := VAL (z, MSIR.MemOrder);
      ELSE ord := MSIR.MemOrder.SeqCst;
    END;
    MSIR.BuildAtomicFence (MSIRBuilder.CurrentBlock (), ord);
    RETURN NIL;
  END Compile;

PROCEDURE Initialize () =
  VAR
    order := Formal.Info { name := M3ID.Add ("order"),
                           mode := Formal.Mode.mVALUE,
                           offset := 0,
                           type := Atomic.Order,
                           dfault := Atomic.Sequential,
                           unused := FALSE,
                           trace := NIL };
    t0 := ProcType.New (NIL, Formal.New (order));
  BEGIN
    Z := CallExpr.NewMethodList (0, 1, FALSE, TRUE, TRUE, NIL,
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
    Procedure.DefinePredefined ("Fence", Z, FALSE, t0);
    formals := ProcType.Formals (t0);
  END Initialize;

BEGIN
END Fence.
