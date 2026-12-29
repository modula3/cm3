(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: FetchInc.mg                                           *)

GENERIC MODULE FetchInc (Rep, Atomic);

IMPORT M3CG, CallExpr, Expr, ExprRep, Procedure, Target, TInt, M3ID;
IMPORT Value, Formal, Type, ProcType, Error, EnumExpr, Addr, Module;
IMPORT IntegerExpr, Int;
IMPORT MSIR, MSIRBuilder, MSIRType;

VAR Z: CallExpr.MethodList;
VAR formals: Value.T;

PROCEDURE Check (ce: CallExpr.T;  VAR cs: Expr.CheckState) =
  VAR order: Target.Int;  t: Type.T;  z: INTEGER;
  BEGIN
    EVAL Formal.CheckArgs (cs, ce.args, formals, ce.proc);
    t := Type.Base (Rep.T);
    IF NOT Type.IsOrdinal (t) THEN
      IF Type.IsSubtype (t, Addr.T) THEN
        IF Module.Name (Module.Current ()) = M3ID.Add ("AtomicAddress") THEN
          (* allow it *)
        ELSIF Module.IsSafe () THEN Error.Msg ("unsafe operation") END;
      ELSIF Module.Name (Module.Current ()) = M3ID.Add ("AtomicRefany") THEN
        (* generate a run-time error *)
      ELSE
        Error.Msg ("first argument must be of an ordinal type");
      END;
    ELSIF EnumExpr.Split (ce.args[2], order, t) AND TInt.ToInt (order, z) THEN
      (* every order is allowed *)
    ELSE
      Error.Msg ("order must be an enumeration constant");
    END;
    ce.type := Rep.T;
  END Check;

PROCEDURE Compile (ce: CallExpr.T): MSIR.Value =
  VAR
    ptr   := Expr.CompileLValue (ce.args[0]);
    val   := Expr.Compile (ce.args[1]);
    b     := MSIRBuilder.CurrentBlock ();
    elemT := MSIRType.TranslateResult (Rep.T);
    wordT := MSIRBuilder.AtomicWordType (elemT, arith := TRUE);
    order : Target.Int;  t: Type.T;  z: INTEGER;  ord: MSIR.MemOrder;
  BEGIN
    IF ptr = NIL OR val = NIL THEN RETURN NIL END;
    IF Module.Name (Module.Current ()) = M3ID.Add ("AtomicRefany") THEN
      (* No arithmetic on a traced reference: only the generic body of
         module AtomicRefany reaches here (Check rejects every other
         client), and it gets a run-time error, as master's does. *)
      MSIRBuilder.EmitFault (ORD (M3CG.RuntimeError.ValueOutOfRange));
      RETURN MSIR.ConstNil (elemT);
    END;
    IF EnumExpr.Split (ce.args[2], order, t) AND TInt.ToInt (order, z)
      THEN ord := VAL (z, MSIR.MemOrder);
      ELSE ord := MSIR.MemOrder.SeqCst;
    END;
    Expr.NoteWrite (ce.args[0]);
    RETURN MSIRBuilder.AtomicUnword (b,
             MSIR.BuildAtomicRMW (b, "", MSIR.AtomicRMWOp.Add, ptr,
                                  MSIRBuilder.AtomicWord (b, val, wordT), ord),
             elemT, MSIRType.ComputeType (Rep.T));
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
    incr := Formal.Info { name := M3ID.Add ("incr"),
                          mode := Formal.Mode.mVALUE,
                          offset := 1,
                          type := Int.T,
                          dfault := IntegerExpr.New (Int.T, TInt.One),
                          unused := FALSE,
                          trace := NIL };
    order := Formal.Info { name := M3ID.Add ("order"),
                           mode := Formal.Mode.mVALUE,
                           offset := 2,
                           type := Atomic.Order,
                           dfault := Atomic.Sequential,
                           unused := FALSE,
                           trace := NIL };
    t0 := ProcType.New (Rep.T, Formal.New (var), Formal.New (incr),
                        Formal.New (order));
  BEGIN
    Z := CallExpr.NewMethodList (1, 3, FALSE, TRUE, TRUE, Rep.T,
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
    Procedure.DefinePredefined ("FetchInc", Z, FALSE, t0);
    formals := ProcType.Formals (t0);
  END Initialize;

BEGIN
END FetchInc.
