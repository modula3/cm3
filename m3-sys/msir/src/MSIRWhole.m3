(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIRWhole;

IMPORT MSIR, MSIRLayout, MSIRRuntime, Target, TextIntTbl;
FROM MSIR IMPORT Op;

CONST
  MaxUnits = 16;  (* copied in line; and no more than *)
  MaxBytes = 64;

  Address = SET OF Op {
    Op.Convert, Op.PtrAdd, Op.PtrAddDyn, Op.FieldAddr, Op.ArrayElemAddr };

  (* What may come between a load and the store of its value for the two to
     be made one copy, at the store: nothing that writes a variable. *)
  Quiet = Address + SET OF Op {
    Op.Alloca, Op.Load, Op.GcLoad, Op.GcDirty,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.Select,
    Op.ICmp, Op.ZExt, Op.SExt, Op.INarrow,
    Op.OpenArraySize, Op.OpenArrayElemAddr };

VAR result: MSIR.Value;  (* the procedure's Result parameter, or NIL *)

PROCEDURE Expand (m: MSIR.Module;  procs: Procs) =
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      ExpandProc (MSIR.ModuleProc (m, i), procs);
    END;
  END Expand;

PROCEDURE ExpandProc (p: MSIR.Proc;  procs: Procs) =
  VAR uses: TextIntTbl.T := NIL;  b: MSIR.Block;
  BEGIN
    result := NIL;
    IF MSIR.ProcParamCount (p) > 0
      AND MSIR.ProcParamMode (p, 0) = MSIR.ParamMode.Result THEN
      result := MSIR.ProcParam (p, 0);
    END;
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      IF HasCopy (b) THEN
        IF uses = NIL THEN uses := Uses (p) END;
        ExpandBlock (b, uses, procs);
      END;
    END;
  END ExpandProc;

PROCEDURE HasCopy (b: MSIR.Block): BOOLEAN =
  BEGIN
    FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
      WITH i = MSIR.BlockInsn (b, j) DO
        CASE MSIR.InsnOp (i) OF
        | Op.Load =>
            IF Whole (MSIR.ValueType (MSIR.InsnResult (i)))
              AND NOT InFrame (MSIR.InsnOperand (i, 0)) THEN
              RETURN TRUE;
            END;
        | Op.Store =>
            IF Whole (StoredType (i)) AND NOT InFrame (MSIR.InsnOperand (i, 1)) THEN
              RETURN TRUE;
            END;
        ELSE
        END;
      END;
    END;
    RETURN FALSE;
  END HasCopy;

PROCEDURE ExpandBlock (b: MSIR.Block;  uses: TextIntTbl.T;  procs: Procs) =
  VAR
    insns := MSIR.BlockTakeInsns (b);
    from  := NEW (REF ARRAY OF MSIR.Value, NUMBER (insns^));
    (* from[k]: where the value that store k stores is to be copied from,
       the load of it being dropped *)
    i: MSIR.Insn;  addr, tmp: MSIR.Value;  t: MSIR.T;  k: INTEGER;
  BEGIN
    FOR j := 0 TO LAST (insns^) DO
      i := insns[j];
      MSIR.SetCurrentSrcLine (MSIR.InsnSrcLine (i));
      CASE MSIR.InsnOp (i) OF
      | Op.Load =>
          t := MSIR.ValueType (MSIR.InsnResult (i));
          addr := MSIR.InsnOperand (i, 0);
          IF NOT Whole (t) OR UseCount (MSIR.InsnResult (i), uses) = 0 THEN
            MSIR.BlockAppendInsn (b, i);
          ELSE
            k := StoreOf (insns^, j, uses);
            IF k >= 0 AND NOT (InFrame (addr)
                               AND InFrame (MSIR.InsnOperand (insns[k], 1))) THEN
              from[k] := addr;
            ELSIF InFrame (addr) THEN
              MSIR.BlockAppendInsn (b, i);
            ELSE
              tmp := MSIR.BuildAlloca (b, "", t);
              CopyValue (b, tmp, addr, t, procs);
              MSIR.InsnSetUse (i, 0, tmp);
              MSIR.BlockAppendInsn (b, i);
            END;
          END;
      | Op.Store =>
          t := StoredType (i);
          addr := MSIR.InsnOperand (i, 1);
          IF from[j] # NIL THEN
            CopyValue (b, addr, from[j], t, procs);
          ELSIF NOT Whole (t) OR InFrame (addr) THEN
            MSIR.BlockAppendInsn (b, i);
          ELSIF MSIR.GetValueKind (MSIR.InsnOperand (i, 0))
                  = MSIR.ValueKind.ConstNil THEN
            ZeroValue (b, addr, t, procs);
          ELSE
            tmp := MSIR.BuildAlloca (b, "", t);
            MSIR.InsnSetUse (i, 1, tmp);
            MSIR.BlockAppendInsn (b, i);
            CopyValue (b, addr, tmp, t, procs);
          END;
      ELSE
        MSIR.BlockAppendInsn (b, i);
      END;
    END;
  END ExpandBlock;

(* The index in insns of the store that is the only use of load j's value, if
   nothing between them writes a variable; else -1. *)
PROCEDURE StoreOf (READONLY insns: ARRAY OF MSIR.Insn;  j: INTEGER;
                   uses: TextIntTbl.T): INTEGER =
  VAR v := MSIR.InsnResult (insns[j]);  k := j + 1;
  BEGIN
    IF UseCount (v, uses) # 1 THEN RETURN -1 END;
    WHILE k <= LAST (insns) AND (MSIR.InsnOp (insns[k]) IN Quiet
                                 OR MSIRRuntime.IsCheck (MSIR.InsnOp (insns[k]))) DO
      INC (k);
    END;
    IF k <= LAST (insns) AND MSIR.InsnOp (insns[k]) = Op.Store
      AND MSIR.InsnOperand (insns[k], 0) = v THEN
      RETURN k;
    END;
    RETURN -1;
  END StoreOf;

(* The type store i stores: its destination's, if that says, as a constant
   may be given as another of the same size. *)
PROCEDURE StoredType (i: MSIR.Insn): MSIR.T =
  VAR
    t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
    d := MSIR.ValueType (MSIR.InsnOperand (i, 1));
    a: INTEGER;
  BEGIN
    IF Aggregate (t) AND MSIR.Kind (d) = MSIR.TypeKind.Ptr
      AND Aggregate (MSIR.EltType (d))
      AND MSIRLayout.Size (t, a) = MSIRLayout.Size (MSIR.EltType (d), a)
      AND (MSIR.TypeWhole (MSIR.EltType (d)) OR NOT MSIR.TypeWhole (t)) THEN
      RETURN MSIR.EltType (d);
    END;
    RETURN t;
  END StoredType;

PROCEDURE Aggregate (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.Kind (t) IN SET OF MSIR.TypeKind {
                         MSIR.TypeKind.Struct, MSIR.TypeKind.FixedArray };
  END Aggregate;

PROCEDURE Whole (t: MSIR.T): BOOLEAN =
  VAR a: INTEGER;
  BEGIN
    RETURN Aggregate (t) AND MSIR.TypeWhole (t) AND MSIRLayout.Size (t, a) > 0;
  END Whole;

(* Is addr in a variable of the frame, or in the caller's temporary for the
   result?  No other thread has its address, in a safe module. *)
PROCEDURE InFrame (addr: MSIR.Value): BOOLEAN =
  VAR d := MSIR.ValueDefInsn (addr);
  BEGIN
    WHILE d # NIL AND MSIR.InsnOp (d) IN Address DO
      addr := MSIR.InsnOperand (d, 0);
      d := MSIR.ValueDefInsn (addr);
    END;
    IF d = NIL THEN RETURN addr # NIL AND addr = result END;
    RETURN MSIR.InsnOp (d) IN SET OF Op {Op.Alloca, Op.AllocaDyn};
  END InFrame;

PROCEDURE Uses (p: MSIR.Proc): TextIntTbl.T =
  VAR
    uses: TextIntTbl.T := NEW (TextIntTbl.Default).init ();
    b: MSIR.Block;  i: MSIR.Insn;  v: MSIR.Value;  n: INTEGER;
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF v # NIL AND MSIR.ValueDefInsn (v) # NIL
            AND Aggregate (MSIR.ValueType (v)) THEN
            IF NOT uses.get (MSIR.ValueName (v), n) THEN n := 0 END;
            EVAL uses.put (MSIR.ValueName (v), n + 1);
          END;
        END;
      END;
    END;
    RETURN uses;
  END Uses;

PROCEDURE UseCount (v: MSIR.Value;  uses: TextIntTbl.T): INTEGER =
  VAR n: INTEGER;
  BEGIN
    IF uses.get (MSIR.ValueName (v), n) THEN RETURN n ELSE RETURN 0 END;
  END UseCount;

(*---------------------------------------------------------------- copies *)

PROCEDURE CopyValue (b: MSIR.Block;  dst, src: MSIR.Value;  t: MSIR.T;
                     procs: Procs) =
  VAR a: INTEGER;  bytes := MSIRLayout.Size (t, a);
  BEGIN
    Copy (b, dst, src, bytes, Unit (a), procs);
  END CopyValue;

PROCEDURE Unit (align: INTEGER): INTEGER =
  VAR u := 1;
  BEGIN
    WHILE u < Target.Word.bytes AND align MOD (2 * u) = 0 DO u := 2 * u END;
    RETURN u;
  END Unit;

PROCEDURE InLine (bytes, unit: INTEGER): BOOLEAN =
  BEGIN
    RETURN bytes <= MaxBytes AND bytes MOD unit = 0 AND bytes DIV unit <= MaxUnits;
  END InLine;

PROCEDURE Copy (b: MSIR.Block;  dst, src: MSIR.Value;  bytes, unit: INTEGER;
                procs: Procs) =
  VAR
    t := MSIR.TI (unit * Target.Byte);
    w: ARRAY [0 .. MaxUnits - 1] OF MSIR.Value;
  BEGIN
    IF InLine (bytes, unit) THEN
      (* all loaded before any is stored, as they may overlap *)
      FOR k := 0 TO bytes DIV unit - 1 DO
        w[k] := MSIR.BuildLoad (b, "", t, MSIR.BuildPtrAdd (b, "", src, k * unit));
      END;
      FOR k := 0 TO bytes DIV unit - 1 DO
        MSIR.BuildStore (b, w[k], MSIR.BuildPtrAdd (b, "", dst, k * unit));
      END;
    ELSE
      EVAL MSIR.BuildCall (b, "", procs.copy (),
             ARRAY OF MSIR.Value {src, dst, IntConst (bytes)});
    END;
  END Copy;

PROCEDURE ZeroValue (b: MSIR.Block;  dst: MSIR.Value;  t: MSIR.T;  procs: Procs) =
  VAR a: INTEGER;  bytes := MSIRLayout.Size (t, a);  unit := Unit (a);
  BEGIN
    IF InLine (bytes, unit) THEN
      FOR k := 0 TO bytes DIV unit - 1 DO
        MSIR.BuildStore (b, MSIR.ConstInt (MSIR.TI (unit * Target.Byte), 0),
                         MSIR.BuildPtrAdd (b, "", dst, k * unit));
      END;
    ELSE
      EVAL MSIR.BuildCall (b, "", procs.zero (),
             ARRAY OF MSIR.Value {dst, IntConst (bytes)});
    END;
  END ZeroValue;

PROCEDURE IntConst (n: INTEGER): MSIR.Value =
  BEGIN
    RETURN MSIR.ConstInt (MSIR.TI (Target.Integer.size), n);
  END IntConst;

BEGIN
END MSIRWhole.
