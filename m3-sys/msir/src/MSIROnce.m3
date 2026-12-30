(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIROnce;

IMPORT MSIR, MSIRRuntime, RTParams, TextIntTbl;
FROM MSIR IMPORT Op;

CONST
  (* a result that can be had by computing it again from the operands *)
  Pure = SET OF Op {
    Op.Convert, Op.ZExt, Op.SExt, Op.INarrow, Op.Select,
    Op.PtrAdd, Op.PtrAddDyn, Op.FieldAddr, Op.ArrayElemAddr,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR };

  Address = SET OF Op {
    Op.Convert, Op.PtrAdd, Op.PtrAddDyn, Op.FieldAddr, Op.ArrayElemAddr };

  Tests = SET OF Op { Op.ICmp, Op.Case, Op.Typecase, Op.Istype };

VAR off := RTParams.IsPresent ("nomsironce");

PROCEDURE Mark (m: MSIR.Module) =
  BEGIN
    IF off THEN RETURN END;
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      MarkProc (MSIR.ModuleProc (m, i));
    END;
  END Mark;

PROCEDURE MarkProc (p: MSIR.Proc) =
  VAR
    uses := NEW (TextIntTbl.Default).init ();
    seen := NEW (TextIntTbl.Default).init ();
    b: MSIR.Block;  i: MSIR.Insn;  v: MSIR.Value;  n: INTEGER;  op: Op;

  PROCEDURE Visit (v: MSIR.Value;  again: BOOLEAN) =
    (* v is tested, or something computed from it is; again: and is used
       elsewhere too *)
    VAR d := MSIR.ValueDefInsn (v);  n: INTEGER;  op: Op;
    BEGIN
      IF d = NIL OR MSIR.InsnResult (d) = NIL THEN RETURN END;
      op := MSIR.InsnOp (d);
      IF op # Op.Load AND NOT op IN Pure THEN RETURN END;
      IF uses.get (MSIR.ValueName (v), n) AND n > 1 THEN again := TRUE END;
      IF seen.get (MSIR.ValueName (v), n) AND n >= ORD (again) THEN RETURN END;
      EVAL seen.put (MSIR.ValueName (v), ORD (again));
      IF op = Op.Load THEN
        IF again AND Scalar (v) AND NOT InFrame (MSIR.InsnOperand (d, 0)) THEN
          MSIR.InsnSetOnce (d);
        END;
      ELSE
        FOR k := 0 TO MSIR.InsnOperandCount (d) - 1 DO
          Visit (MSIR.InsnOperand (d, k), again);
        END;
      END;
    END Visit;

  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF v # NIL AND MSIR.ValueDefInsn (v) # NIL THEN
            IF NOT uses.get (MSIR.ValueName (v), n) THEN n := 0 END;
            EVAL uses.put (MSIR.ValueName (v), n + 1);
          END;
        END;
      END;
    END;
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);  op := MSIR.InsnOp (i);
        IF op IN Tests OR MSIRRuntime.IsCheck (op) THEN
          FOR u := 0 TO MSIR.InsnOperandCount (i) - 1 DO
            (* a multi-way branch tests the value and then uses it *)
            Visit (MSIR.InsnOperand (i, u), op = Op.Case OR op = Op.Typecase);
          END;
        END;
      END;
    END;
  END MarkProc;

PROCEDURE Scalar (v: MSIR.Value): BOOLEAN =
  BEGIN
    CASE MSIR.Kind (MSIR.ValueType (v)) OF
    | MSIR.TypeKind.I8, MSIR.TypeKind.I16, MSIR.TypeKind.I32, MSIR.TypeKind.I64,
      MSIR.TypeKind.W8, MSIR.TypeKind.W16, MSIR.TypeKind.W32, MSIR.TypeKind.W64,
      MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef => RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END Scalar;

(* Is addr in a variable of the frame?  No other thread has its address, in a
   safe module. *)
PROCEDURE InFrame (addr: MSIR.Value): BOOLEAN =
  VAR d := MSIR.ValueDefInsn (addr);
  BEGIN
    WHILE d # NIL AND MSIR.InsnOp (d) IN Address DO
      d := MSIR.ValueDefInsn (MSIR.InsnOperand (d, 0));
    END;
    RETURN d # NIL AND MSIR.InsnOp (d) IN SET OF Op {Op.Alloca, Op.AllocaDyn};
  END InFrame;

BEGIN
END MSIROnce.
