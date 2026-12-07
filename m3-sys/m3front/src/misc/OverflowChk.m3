(* See file COPYRIGHT-CMASS for details. *)

MODULE OverflowChk;

IMPORT CG, Target, TInt, MSIR, MSIRBuilder;

(* Each check computes a flag, 0 or 1 of type Int, that is 1 exactly when
   the operation overflowed, and passes it to Trap. *)

PROCEDURE Signed (t: CG.Type): BOOLEAN =
  BEGIN
    RETURN (t = Target.Integer.cg_type) OR (t = Target.Longint.cg_type);
  END Signed;

(*--------------------------------------------------------------- MSIR ---*)

CONST Code = ORD (CG.RuntimeError.IntegerOverflow);

PROCEDURE ArithMSIR (op: MSIR.Op;  a, b: MSIR.Value): MSIR.Value =
  BEGIN
    RETURN MSIRBuilder.EmitCheckedArith (op, a, b, Code);
  END ArithMSIR;

PROCEDURE FirstOf (t: MSIR.T): Target.Int =
  BEGIN
    IF MSIR.BitWidth (t) = Target.Integer.size
      THEN RETURN Target.Integer.min;
      ELSE RETURN Target.Longint.min;
    END;
  END FirstOf;

PROCEDURE LastOf (t: MSIR.T): Target.Int =
  BEGIN
    IF MSIR.BitWidth (t) = Target.Integer.size
      THEN RETURN Target.Integer.max;
      ELSE RETURN Target.Longint.max;
    END;
  END LastOf;

PROCEDURE CheckNotFirstMSIR (v: MSIR.Value) =
  VAR t := MSIR.ValueType (v);  lo: Target.Int;
  BEGIN
    EVAL TInt.Add (FirstOf (t), TInt.One, lo);
    MSIRBuilder.EmitRangeCheck (v, MSIR.ConstIntT (t, lo),
                                MSIR.ConstIntT (t, LastOf (t)),
                                unsigned := FALSE, errCode := Code);
  END CheckNotFirstMSIR;

PROCEDURE CheckDivMSIR (a, b: MSIR.Value) =
  VAR
    t := MSIR.ValueType (a);
    i1 := MSIR.TI1 ();
    blk := MSIRBuilder.CurrentBlock ();
    flag := MSIR.BuildIAnd (blk, "",
              MSIR.BuildICmp (blk, "", MSIR.CmpPred.Eq, a,
                              MSIR.ConstIntT (t, FirstOf (t))),
              MSIR.BuildICmp (blk, "", MSIR.CmpPred.Eq, b,
                              MSIR.ConstInt (t, -1)));
  BEGIN
    (* the flag, 0 or 1, must be 0: compared unsigned, as an i1 1 is -1 *)
    MSIRBuilder.EmitRangeCheck (flag, MSIR.ConstInt (i1, 0),
                                MSIR.ConstInt (i1, 0),
                                unsigned := TRUE, errCode := Code);
  END CheckDivMSIR;

BEGIN
END OverflowChk.
