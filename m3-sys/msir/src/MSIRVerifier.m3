MODULE MSIRVerifier;

IMPORT MSIR, MSIRLayout, RefSeq, Fmt, Target, Text, Word, IntIntTbl;

TYPE Ctx = REF RECORD
  errors: RefSeq.T;        (* of TEXT *)
  procName: TEXT;
  blockLabel: TEXT;
  insnIndex: INTEGER;
  lowered: BOOLEAN := FALSE;  (* the module has been through MSIREH *)
END;

PROCEDURE Loc(c: Ctx): TEXT =
  BEGIN
    RETURN c.procName & ": block " & c.blockLabel
         & ": insn " & Fmt.Int(c.insnIndex) & ": ";
  END Loc;

PROCEDURE Err(c: Ctx; msg: TEXT) =
  BEGIN
    c.errors.addhi(Loc(c) & msg);
  END Err;

PROCEDURE ErrAt(c: Ctx;  where, msg: TEXT) =
  BEGIN
    c.errors.addhi(c.procName & ": " & where & ": " & msg);
  END ErrAt;

(*------------------------------------------ terminator-classification *)

PROCEDURE IsTerminator(op: MSIR.Op): BOOLEAN =
  BEGIN
    CASE op OF
    | MSIR.Op.Br, MSIR.Op.CondBr, MSIR.Op.Ret, MSIR.Op.Unreachable,
      MSIR.Op.Fault, MSIR.Op.UnwindTo, MSIR.Op.RetThroughEnvelope, MSIR.Op.EndFinally,
      MSIR.Op.Raise, MSIR.Op.Typecase, MSIR.Op.Case,
      MSIR.Op.Invoke, MSIR.Op.InvokeIndirect, MSIR.Op.Resume => RETURN TRUE;
    ELSE RETURN FALSE
    END;
  END IsTerminator;

(*------------------------------------------ helper predicates *)

PROCEDURE IsScalar (t: MSIR.T): BOOLEAN =
  BEGIN
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.I1,  MSIR.TypeKind.I8,  MSIR.TypeKind.I16,
      MSIR.TypeKind.I32, MSIR.TypeKind.I64,
      MSIR.TypeKind.W8,  MSIR.TypeKind.W16,
      MSIR.TypeKind.W32, MSIR.TypeKind.W64,
      MSIR.TypeKind.F32, MSIR.TypeKind.F64, MSIR.TypeKind.F128,
      MSIR.TypeKind.Enum =>
      RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END IsScalar;

(*------------------------------------------ instruction-level checks *)

PROCEDURE CheckBranchTarget(c: Ctx;  i: MSIR.Insn;  k: INTEGER) =
  VAR
    target := MSIR.InsnBrTarget(i, k);
    nArgs  := MSIR.InsnBrArgCount(i, k);
    nParams: INTEGER;
  BEGIN
    IF target = NIL THEN
      Err(c, "branch target is NIL");
      RETURN;
    END;
    nParams := MSIR.BlockParamCount(target);
    IF nArgs # nParams THEN
      Err(c, "branch arg count " & Fmt.Int(nArgs)
           & " does not match target '" & MSIR.BlockLabel(target)
           & "' parameter count " & Fmt.Int(nParams));
      RETURN;
    END;
    FOR j := 0 TO nArgs - 1 DO
      IF NOT MSIR.Equal(MSIR.ValueType(MSIR.InsnBrArg(i, k, j)),
                        MSIR.ValueType(MSIR.BlockParamValue(target, j))) THEN
        Err(c, "branch arg " & Fmt.Int(j) & " type mismatch with target '"
             & MSIR.BlockLabel(target) & "'");
      END;
    END;
  END CheckBranchTarget;

PROCEDURE CheckBinaryArith(c: Ctx;  i: MSIR.Insn) =
  VAR
    a := MSIR.InsnOperand(i, 0);
    b := MSIR.InsnOperand(i, 1);
  BEGIN
    IF MSIR.InsnOperandCount(i) # 2 THEN
      Err(c, "binary op expects 2 operands");
      RETURN;
    END;
    IF NOT MSIR.Equal(MSIR.ValueType(a), MSIR.ValueType(b)) THEN
      Err(c, "binary op operand type mismatch");
    END;
  END CheckBinaryArith;

(* Operands k.. of a set intrinsic are INTEGER-width bit indices (D19). *)
PROCEDURE CheckSetIndices(c: Ctx;  i: MSIR.Insn;  from, n: INTEGER) =
  BEGIN
    IF MSIR.InsnOperandCount(i) # from + n THEN
      Err(c, "set op: wrong operand count");
      RETURN;
    END;
    FOR k := from TO from + n - 1 DO
      IF MSIR.BitWidth(MSIR.ValueType(MSIR.InsnOperand(i, k)))
           # Target.Integer.size THEN
        Err(c, "set op: element index must be INTEGER width");
      END;
    END;
  END CheckSetIndices;

PROCEDURE IsPointerLike(t: MSIR.T): BOOLEAN =
  VAR k := MSIR.Kind(t);
  BEGIN
    RETURN k = MSIR.TypeKind.Ptr OR k = MSIR.TypeKind.GcRef OR k = MSIR.TypeKind.GcSlot;
  END IsPointerLike;

PROCEDURE CheckICmp(c: Ctx;  i: MSIR.Insn) =
  VAR a, b: MSIR.Value;
  BEGIN
    IF MSIR.InsnOperandCount(i) # 2 THEN
      Err(c, "icmp expects 2 operands");
      RETURN;
    END;
    a := MSIR.InsnOperand(i, 0);
    b := MSIR.InsnOperand(i, 1);
    IF NOT MSIR.Equal(MSIR.ValueType(a), MSIR.ValueType(b)) THEN
      (* In LLVM opaque-pointer mode all pointer kinds lower to ptr — compatible *)
      IF NOT (IsPointerLike(MSIR.ValueType(a)) AND IsPointerLike(MSIR.ValueType(b))) THEN
        Err(c, "icmp operand type mismatch");
      END;
    END;
    IF MSIR.Kind(MSIR.ValueType(MSIR.InsnResult(i))) # MSIR.TypeKind.I1 THEN
      Err(c, "icmp result must be i1");
    END;
  END CheckICmp;

PROCEDURE CheckCondBr(c: Ctx;  i: MSIR.Insn) =
  BEGIN
    IF MSIR.InsnOperandCount(i) # 1 THEN
      Err(c, "cond_br expects 1 operand");
      RETURN;
    END;
    IF MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
         # MSIR.TypeKind.I1 THEN
      Err(c, "cond_br condition must be i1");
    END;
    CheckBranchTarget(c, i, 0);
    CheckBranchTarget(c, i, 1);
  END CheckCondBr;

PROCEDURE CheckGcLoad(c: Ctx;  i: MSIR.Insn) =
  VAR slotT: MSIR.T;
  BEGIN
    IF MSIR.InsnOperandCount(i) # 1 THEN
      Err(c, "gc.load expects 1 operand"); RETURN;
    END;
    slotT := MSIR.ValueType(MSIR.InsnOperand(i, 0));
    IF MSIR.Kind(slotT) # MSIR.TypeKind.GcSlot THEN
      Err(c, "gc.load operand must be gc_slot");
    END;
  END CheckGcLoad;

PROCEDURE CheckGcStore(c: Ctx;  i: MSIR.Insn) =
  VAR n := MSIR.InsnOperandCount(i);  slotT, contT: MSIR.T;
  BEGIN
    IF n # 2 AND n # 3 THEN
      Err(c, "gc.store expects 2 or 3 operands"); RETURN;
    END;
    (* ops[0]=value, ops[1]=slot, ops[2]=container (optional). *)
    slotT := MSIR.ValueType(MSIR.InsnOperand(i, 1));
    IF MSIR.Kind(slotT) # MSIR.TypeKind.GcSlot THEN
      Err(c, "gc.store second operand must be gc_slot");
    END;
    IF InCopy(MSIR.InsnOperand(i, 1)) THEN Err(c, CopyMsg) END;
    IF n = 3 THEN
      contT := MSIR.ValueType(MSIR.InsnOperand(i, 2));
      IF MSIR.Kind(contT) # MSIR.TypeKind.GcRef AND
         MSIR.Kind(contT) # MSIR.TypeKind.Ptr THEN
        Err(c, "gc.store third operand (container) must be gc_ref or ptr");
      END;
    END;
  END CheckGcStore;

PROCEDURE CheckCall(c: Ctx;  i: MSIR.Insn) =
  VAR
    callee := MSIR.InsnCallee(i);
    nArgs  := MSIR.InsnOperandCount(i);
    nParams: INTEGER;
  BEGIN
    IF callee = NIL THEN
      Err(c, "call/invoke callee is NIL"); RETURN;
    END;
    nParams := MSIR.ProcParamCount(callee);
    IF nArgs # nParams THEN
      Err(c, "call to '" & MSIR.ProcName(callee)
           & "': arg count " & Fmt.Int(nArgs)
           & " does not match procedure parameter count "
           & Fmt.Int(nParams));
    END;
    (* the block stores *)
    IF nArgs >= 1 AND InCopy(MSIR.InsnOperand(i, 0)) THEN
      VAR n := MSIR.ProcName(callee);
      BEGIN
        IF n # NIL AND (Text.Equal(n, "memcpy") OR Text.Equal(n, "memmove")
                        OR Text.Equal(n, "memset")) THEN
          Err(c, CopyMsg);
        END;
      END;
    END;
  END CheckCall;


(* A procedure value is called with the Modula-3 convention for large
   values (MSIR.ParamMode): no aggregate argument or result, and a Result
   pointer only first, when the call returns void. *)
PROCEDURE CheckCallIndirect(c: Ctx;  i: MSIR.Insn) =
  VAR rt := MSIR.InsnTargetType(i);  a: MSIR.Value;
  BEGIN
    IF MSIR.IsLarge(rt) THEN
      Err(c, "call.indirect returns a large value, not through a result pointer");
    END;
    FOR k := 1 TO MSIR.InsnOperandCount(i) - 1 DO
      a := MSIR.InsnOperand(i, k);
      IF a # NIL AND MSIR.IsLarge(MSIR.ValueType(a)) THEN
        Err(c, "call.indirect: argument " & Fmt.Int(k - 1)
               & " is a large value, not Copied by address");
      END;
      IF MSIR.InsnArgMode(i, k - 1) = MSIR.ParamMode.Result
         AND (k # 1 OR (rt # NIL AND MSIR.Kind(rt) # MSIR.TypeKind.Void)) THEN
        Err(c, "call.indirect: a result pointer that is not the first "
               & "argument of a void call");
      END;
    END;
  END CheckCallIndirect;

(* p's signature follows the convention for large values
   (MSIR.ParamMode), or, for a C function, passes records by value: C has
   no array or set values, so it takes and returns those by address too
   (#1655). *)
PROCEDURE CheckSignature(c: Ctx;  p: MSIR.Proc) =
  VAR ext := MSIR.ProcIsExternal(p);  t: MSIR.T;  where: TEXT;

  PROCEDURE ByValue(t: MSIR.T): BOOLEAN =
    (* t, large, goes by value *)
    BEGIN
      RETURN ext AND MSIR.IsRecord(t);
    END ByValue;

  BEGIN
    IF MSIR.IsLarge(MSIR.ProcResultType(p))
       AND NOT ByValue(MSIR.ProcResultType(p)) THEN
      ErrAt(c, "signature", "returns a large value, not through a result pointer");
    END;
    FOR k := 0 TO MSIR.ProcParamCount(p) - 1 DO
      t := MSIR.ValueType(MSIR.ProcParam(p, k));
      where := "parameter " & Fmt.Int(k);
      CASE MSIR.ProcParamMode(p, k) OF
      | MSIR.ParamMode.Result =>
          IF MSIR.Kind(t) = MSIR.TypeKind.Ptr AND ByValue(MSIR.EltType(t)) THEN
            ErrAt(c, where, "a C function returns a record itself, not through a result pointer");
          ELSIF k # 0 THEN
            ErrAt(c, where, "the result pointer is not the first parameter");
          ELSIF MSIR.Kind(MSIR.ProcResultType(p)) # MSIR.TypeKind.Void THEN
            ErrAt(c, where, "a procedure with a result pointer returns a value");
          END;
          IF MSIR.Kind(t) # MSIR.TypeKind.Ptr OR NOT MSIR.IsLarge(MSIR.EltType(t)) THEN
            ErrAt(c, where, "the result pointer does not point to a large type");
          END;
      | MSIR.ParamMode.Copied =>
          IF MSIR.Kind(t) = MSIR.TypeKind.Ptr AND ByValue(MSIR.EltType(t)) THEN
            ErrAt(c, where, "a C function takes a record itself, not Copied");
          END;
          IF MSIR.Kind(t) # MSIR.TypeKind.Ptr OR NOT MSIR.IsLarge(MSIR.EltType(t)) THEN
            ErrAt(c, where, "a Copied parameter does not point to a large type");
          END;
      ELSE
        IF MSIR.IsLarge(t) AND NOT ByValue(t) THEN
          ErrAt(c, where, "a large value, not Copied by address");
        END;
      END;
    END;
  END CheckSignature;

PROCEDURE CheckTypecase(c: Ctx;  i: MSIR.Insn) =
  VAR
    nClauses := MSIR.InsnTypecaseClauseCount(i);
    sawElse := FALSE;
  BEGIN
    IF nClauses = 0 THEN
      Err(c, "typecase has no clauses"); RETURN;
    END;
    FOR k := 0 TO nClauses - 1 DO
      VAR cl := MSIR.InsnTypecaseClause(i, k);
      BEGIN
        IF cl.isElse THEN sawElse := TRUE END;
        IF cl.block = NIL THEN
          Err(c, "typecase clause " & Fmt.Int(k) & " has NIL block");
        END;
      END;
    END;
    IF NOT sawElse THEN
      Err(c, "typecase missing mandatory ELSE clause");
    END;
  END CheckTypecase;

PROCEDURE CheckCase(c: Ctx;  i: MSIR.Insn) =
  CONST Ints = SET OF MSIR.TypeKind {
    MSIR.TypeKind.I1, MSIR.TypeKind.I8, MSIR.TypeKind.I16, MSIR.TypeKind.I32,
    MSIR.TypeKind.I64, MSIR.TypeKind.W8, MSIR.TypeKind.W16, MSIR.TypeKind.W32,
    MSIR.TypeKind.W64, MSIR.TypeKind.Enum};
  VAR n := MSIR.InsnCaseLabelCount(i);
  BEGIN
    IF MSIR.InsnOperandCount(i) # 1 THEN
      Err(c, "case: wrong operand count"); RETURN;
    END;
    IF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0))) IN Ints THEN
      Err(c, "case: the selector must be an integer");
    END;
    IF MSIR.InsnCaseDefault(i) = NIL THEN
      Err(c, "case has no default block");
    ELSIF MSIR.BlockParamCount(MSIR.InsnCaseDefault(i)) # 0 THEN
      Err(c, "case: the default block takes parameters");
    END;
    FOR k := 0 TO n - 1 DO
      VAR cs := MSIR.InsnCaseLabel(i, k);
      BEGIN
        IF cs.block = NIL THEN
          Err(c, "case label " & Fmt.Int(k) & " has NIL block");
        ELSIF MSIR.BlockParamCount(cs.block) # 0 THEN
          Err(c, "case label " & Fmt.Int(k) & ": its block takes parameters");
        END;
        IF cs.lo > cs.hi THEN
          Err(c, "case label " & Fmt.Int(k) & ": empty range");
        END;
        IF k > 0 AND MSIR.InsnCaseLabel(i, k - 1).hi >= cs.lo THEN
          Err(c, "case label " & Fmt.Int(k) & ": out of order or overlapping");
        END;
      END;
    END;
  END CheckCase;

PROCEDURE CheckRet(c: Ctx;  i: MSIR.Insn;  resultT: MSIR.T) =
  BEGIN
    IF MSIR.InsnOperandCount(i) = 0 THEN
      IF MSIR.Kind(resultT) # MSIR.TypeKind.Void THEN
        Err(c, "ret without value, but procedure returns non-void");
      END;
    ELSE
      IF MSIR.Kind(resultT) = MSIR.TypeKind.Void THEN
        Err(c, "ret with value, but procedure returns void");
      ELSIF NOT MSIR.Equal(MSIR.ValueType(MSIR.InsnOperand(i, 0)), resultT) THEN
        Err(c, "ret value type does not match procedure result type");
      END;
    END;
  END CheckRet;

PROCEDURE CheckLoad(c: Ctx;  i: MSIR.Insn) =
  VAR res   := MSIR.InsnResult(i);
      addrT : MSIR.T;
  BEGIN
    IF MSIR.InsnOperandCount(i) # 1 THEN Err(c, "load expects 1 operand"); RETURN END;
    addrT := MSIR.ValueType(MSIR.InsnOperand(i, 0));
    IF MSIR.Kind(addrT) # MSIR.TypeKind.Ptr AND
       MSIR.Kind(addrT) # MSIR.TypeKind.GcRef AND
       MSIR.Kind(addrT) # MSIR.TypeKind.GcSlot THEN
      Err(c, "load address must be ptr, gc_ref, or gc_slot type"); RETURN;
    END;
    IF res = NIL THEN Err(c, "load must have a result"); RETURN END;
    IF MSIR.Kind(addrT) = MSIR.TypeKind.GcSlot
       AND MSIR.Kind(MSIR.ValueType(res)) = MSIR.TypeKind.GcRef THEN
      (* a gc.load that needs no barrier (InsnDropReadBarrier) *)
      IF NOT MSIR.Equal(MSIR.EltType(addrT), MSIR.EltType(MSIR.ValueType(res))) THEN
        Err(c, "load result type does not match gc_slot element type");
      END;
      RETURN;
    END;
    IF MSIR.Kind(MSIR.EltType(addrT)) # MSIR.TypeKind.Void AND
       NOT MSIR.Equal(MSIR.EltType(addrT), MSIR.ValueType(res)) THEN
      Err(c, "load result type does not match pointer element type");
    END;
  END CheckLoad;

(* TRUE if addr is an address within a temporary that MSIR.MarkCopy marked
   as a copy of a designator with no address: a store there is lost.  The
   temporary's own address is not such an address: the store that fills it
   goes there. *)
PROCEDURE InCopy(addr: MSIR.Value): BOOLEAN =
  VAR v := addr;  i: MSIR.Insn;  derived := FALSE;
  BEGIN
    LOOP
      IF v = NIL OR MSIR.GetValueKind(v) # MSIR.ValueKind.InsnResult THEN
        RETURN FALSE;
      END;
      i := MSIR.ValueDefInsn(v);
      IF i = NIL THEN RETURN FALSE END;
      CASE MSIR.InsnOp(i) OF
      | MSIR.Op.Alloca => RETURN derived AND MSIR.InsnIsCopy(i);
      | MSIR.Op.PtrAdd, MSIR.Op.FieldAddr, MSIR.Op.PtrAddDyn, MSIR.Op.ArrayElemAddr,
        MSIR.Op.Convert =>
          IF MSIR.InsnOperandCount(i) < 1 THEN RETURN FALSE END;
          v := MSIR.InsnOperand(i, 0);
          derived := TRUE;
      ELSE RETURN FALSE;
      END;
    END;
  END InCopy;

CONST CopyMsg = "store into a copy of a designator that has no address "
              & "(an element or field of an array or record held at a bit offset)";

PROCEDURE CheckStore(c: Ctx;  i: MSIR.Insn) =
  VAR valT, addrT: MSIR.T;
  BEGIN
    IF MSIR.InsnOperandCount(i) # 2 THEN Err(c, "store expects 2 operands"); RETURN END;
    IF InCopy(MSIR.InsnOperand(i, 1)) THEN Err(c, CopyMsg) END;
    valT  := MSIR.ValueType(MSIR.InsnOperand(i, 0));
    addrT := MSIR.ValueType(MSIR.InsnOperand(i, 1));
    IF MSIR.Kind(addrT) # MSIR.TypeKind.Ptr AND
       MSIR.Kind(addrT) # MSIR.TypeKind.GcRef AND
       MSIR.Kind(addrT) # MSIR.TypeKind.GcSlot THEN
      Err(c, "store destination must be ptr, gc_ref, or gc_slot type"); RETURN;
    END;
    IF MSIR.Kind(MSIR.EltType(addrT)) # MSIR.TypeKind.Void AND
       NOT MSIR.Equal(MSIR.EltType(addrT), valT) THEN
      (* In LLVM opaque-pointer mode pointer types are all compatible *)
      IF NOT (IsPointerLike(MSIR.EltType(addrT)) AND IsPointerLike(valT)) THEN
        Err(c, "store value type does not match pointer element type");
      END;
    END;
    IF MSIR.InsnResult(i) # NIL THEN Err(c, "store must not have a result") END;
  END CheckStore;

PROCEDURE CheckAlloca(c: Ctx;  i: MSIR.Insn) =
  VAR res     := MSIR.InsnResult(i);
      targetT := MSIR.InsnTargetType(i);
      resT    : MSIR.T;
  BEGIN
    IF res = NIL THEN Err(c, "alloca must have a result"); RETURN END;
    resT := MSIR.ValueType(res);
    IF MSIR.Kind(resT) # MSIR.TypeKind.Ptr THEN
      Err(c, "alloca result must be ptr type"); RETURN;
    END;
    IF targetT # NIL AND NOT MSIR.Equal(MSIR.EltType(resT), targetT) THEN
      Err(c, "alloca result ptr element type does not match declared target type");
    END;
  END CheckAlloca;

PROCEDURE CheckConvert(c: Ctx;  i: MSIR.Insn) =
  VAR res := MSIR.InsnResult(i);
  BEGIN
    IF MSIR.InsnOperandCount(i) # 1 THEN Err(c, "convert expects 1 operand"); RETURN END;
    IF res = NIL THEN Err(c, "convert must have a result"); RETURN END;
    (* Allow ptr↔scalar (inttoptr / ptrtoint) in addition to scalar↔scalar. *)
    VAR srcT := MSIR.ValueType(MSIR.InsnOperand(i, 0));  dstT := MSIR.ValueType(res);
        srcOk := IsScalar(srcT)
              OR MSIR.Kind(srcT) = MSIR.TypeKind.Ptr
              OR MSIR.Kind(srcT) = MSIR.TypeKind.GcRef
              OR MSIR.Kind(srcT) = MSIR.TypeKind.GcSlot;
        dstOk := IsScalar(dstT)
              OR MSIR.Kind(dstT) = MSIR.TypeKind.Ptr
              OR MSIR.Kind(dstT) = MSIR.TypeKind.GcRef
              OR MSIR.Kind(dstT) = MSIR.TypeKind.GcSlot;
    BEGIN
      IF NOT srcOk THEN Err(c, "convert source must be a scalar or ptr type") END;
      IF NOT dstOk THEN Err(c, "convert target must be a scalar or ptr type") END;
    END;
  END CheckConvert;

PROCEDURE CheckArrayElemAddr(c: Ctx;  i: MSIR.Insn) =
  VAR
    arrT  : MSIR.T;
    res   := MSIR.InsnResult(i);
  BEGIN
    IF MSIR.InsnOperandCount(i) # 2 THEN
      Err(c, "array.elem_addr expects 2 operands"); RETURN;
    END;
    arrT := MSIR.ValueType(MSIR.InsnOperand(i, 0));
    IF MSIR.Kind(arrT) # MSIR.TypeKind.Ptr THEN
      Err(c, "array.elem_addr: operand must be ptr-to-fixed-array"); RETURN;
    END;
    IF MSIR.Kind(MSIR.EltType(arrT)) # MSIR.TypeKind.FixedArray THEN
      Err(c, "array.elem_addr: ptr element must be fixed-array type"); RETURN;
    END;
    IF NOT IsScalar(MSIR.ValueType(MSIR.InsnOperand(i, 1))) THEN
      Err(c, "array.elem_addr: index must be a scalar type");
    END;
    IF res = NIL THEN Err(c, "array.elem_addr must have a result"); RETURN END;
    IF MSIR.Kind(MSIR.ValueType(res)) # MSIR.TypeKind.Ptr THEN
      Err(c, "array.elem_addr result must be ptr type");
    END;
  END CheckArrayElemAddr;

PROCEDURE CheckInsn(c: Ctx;  i: MSIR.Insn;  resultT: MSIR.T) =
  BEGIN
    CASE MSIR.InsnOp(i) OF
    | MSIR.Op.IAdd, MSIR.Op.ISub, MSIR.Op.IMul,
      MSIR.Op.IDiv, MSIR.Op.IMod,
      MSIR.Op.IAnd, MSIR.Op.IOr,  MSIR.Op.IXor,
      MSIR.Op.IShl, MSIR.Op.ILShr, MSIR.Op.IAShr =>
        CheckBinaryArith(c, i);
    | MSIR.Op.IAddOvf, MSIR.Op.ISubOvf, MSIR.Op.IMulOvf,
      MSIR.Op.IAddOverflows, MSIR.Op.ISubOverflows, MSIR.Op.IMulOverflows =>
        (* -OverflowChk: two signed integers of one type *)
        CheckBinaryArith(c, i);
        IF MSIR.InsnOperandCount(i) = 2
          AND NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                    IN SET OF MSIR.TypeKind {MSIR.TypeKind.I8 ..
                                             MSIR.TypeKind.I64} THEN
          Err(c, "checked arithmetic: operands must be signed integers");
        END;
    | MSIR.Op.FAdd, MSIR.Op.FSub, MSIR.Op.FMul, MSIR.Op.FDiv =>
        CheckBinaryArith(c, i);
    | MSIR.Op.SetUnion, MSIR.Op.SetIntersect, MSIR.Op.SetDifference,
      MSIR.Op.SetSymDifference =>
        CheckBinaryArith(c, i);
    | MSIR.Op.SetMember    => CheckSetIndices(c, i, 1, 1);
    | MSIR.Op.SetSingleton => CheckSetIndices(c, i, 0, 1);
    | MSIR.Op.SetRange     => CheckSetIndices(c, i, 0, 2);
    | MSIR.Op.FNeg =>
        (* single float operand, same type result — treated like unary arith *)
    | MSIR.Op.ICmp =>
        CheckICmp(c, i);
    | MSIR.Op.FCmp =>
        (* float comparison: two float operands, i1 result — similar to ICmp *)
        CheckICmp(c, i);
    | MSIR.Op.Br =>
        CheckBranchTarget(c, i, 0);
    | MSIR.Op.CondBr =>
        CheckCondBr(c, i);
    | MSIR.Op.UnwindTo =>
        CheckBranchTarget(c, i, 0);
    | MSIR.Op.GcLoad =>
        CheckGcLoad(c, i);
    | MSIR.Op.GcDirty =>
        (* barrier-only: one operand, the heap container (gc_ref/ptr) *)
        IF MSIR.InsnOperandCount(i) # 1 THEN
          Err(c, "gc.dirty requires exactly one operand");
        END;
    | MSIR.Op.NilCheck =>
        (* D32: one operand, a reference (ptr or gc_ref) *)
        IF MSIR.InsnOperandCount(i) # 1 THEN
          Err(c, "nil_check requires exactly one operand");
        ELSIF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                    IN SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr,
                                             MSIR.TypeKind.GcRef} THEN
          Err(c, "nil_check: operand must be a ptr or gc_ref");
        END;
    | MSIR.Op.New =>
        IF MSIR.InsnOperandCount(i) # 1 THEN
          Err(c, "new takes the typecell");
        END;
    | MSIR.Op.OpenArrayNew =>
        IF MSIR.InsnOperandCount(i) < 2 THEN
          Err(c, "openarray.new takes the typecell and the sizes");
        END;
    | MSIR.Op.Istype, MSIR.Op.Narrow =>
        (* D33: a reference, and its type's typecell unless NULL *)
        VAR want := 2;
        BEGIN
          IF MSIR.InsnTypeTest(i) = MSIR.TypeTest.Null THEN want := 1 END;
          IF MSIR.InsnOperandCount(i) # want THEN
            Err(c, "istype/narrow: wrong operand count");
          ELSIF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                      IN SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr,
                                               MSIR.TypeKind.GcRef} THEN
            Err(c, "istype/narrow: operand must be a ptr or gc_ref");
          END;
        END;
    | MSIR.Op.Fault =>
        IF MSIR.InsnOperandCount(i) # 0 THEN
          Err(c, "fault takes no operands");
        END;
    | MSIR.Op.CovCount, MSIR.Op.CovRegister =>
        (* D38: the unit's coverage table *)
        IF MSIR.InsnOperandCount(i) # 1 THEN
          Err(c, "cov_count/cov_register take one operand");
        ELSIF MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                # MSIR.TypeKind.Ptr THEN
          Err(c, "cov_count/cov_register: the table must be a ptr");
        ELSIF MSIR.InsnOp(i) = MSIR.Op.CovCount
          AND MSIR.InsnCheckCode(i) < 0 THEN
          Err(c, "cov_count: negative offset");
        END;
    | MSIR.Op.SubscriptCheck, MSIR.Op.ShapeCheck =>
        (* D32: index and bound, or two counts; integers *)
        IF MSIR.InsnOperandCount(i) # 2 THEN
          Err(c, "subscript_check/shape_check requires exactly two operands");
        ELSE
          FOR k := 0 TO 1 DO
            IF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, k)))
                     IN SET OF MSIR.TypeKind {MSIR.TypeKind.I1 ..
                                              MSIR.TypeKind.I64,
                                              MSIR.TypeKind.W8 ..
                                              MSIR.TypeKind.W64} THEN
              Err(c, "subscript_check/shape_check: operands must be integers");
            END;
          END;
        END;
    | MSIR.Op.RangeCheck =>
        (* D32: value, lo, hi, all integers *)
        IF MSIR.InsnOperandCount(i) # 3 THEN
          Err(c, "range_check requires exactly three operands");
        ELSE
          FOR k := 0 TO 2 DO
            IF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, k)))
                     IN SET OF MSIR.TypeKind {MSIR.TypeKind.I1 ..
                                              MSIR.TypeKind.I64,
                                              MSIR.TypeKind.W8 ..
                                              MSIR.TypeKind.W64} THEN
              Err(c, "range_check: operands must be integers");
            END;
          END;
        END;
    | MSIR.Op.GcLoadBlock =>
        (* block read barrier: the copy's destination (ptr) and the
           element count (integer), with a non-empty map *)
        IF MSIR.InsnOperandCount(i) # 2 THEN
          Err(c, "gc.load_block requires two operands");
        ELSIF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                    IN SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr,
                                             MSIR.TypeKind.GcRef} THEN
          Err(c, "gc.load_block: destination must be a ptr or gc_ref");
        ELSIF MSIR.InsnBlockMap(i) = NIL
              OR NUMBER(MSIR.InsnBlockMap(i)^) = 0 THEN
          Err(c, "gc.load_block: empty gc map");
        END;
    | MSIR.Op.GcStore =>
        CheckGcStore(c, i);
    | MSIR.Op.Call, MSIR.Op.Invoke =>
        CheckCall(c, i);
    | MSIR.Op.CallIndirect, MSIR.Op.InvokeIndirect =>
        CheckCallIndirect(c, i);
    | MSIR.Op.Method =>
        (* D36: the object, and the holder's typecell if opaque *)
        IF MSIR.InsnOperandCount(i) < 1 OR MSIR.InsnOperandCount(i) > 2 THEN
          Err(c, "method: wrong operand count");
        ELSIF NOT MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
                    IN SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr,
                                             MSIR.TypeKind.GcRef} THEN
          Err(c, "method: the object must be a ptr or gc_ref");
        END;
    | MSIR.Op.Typecase =>
        CheckTypecase(c, i);
    | MSIR.Op.Case =>
        CheckCase(c, i);
    | MSIR.Op.Ret =>
        CheckRet(c, i, resultT);
    | MSIR.Op.Load =>
        CheckLoad(c, i);
    | MSIR.Op.Store =>
        CheckStore(c, i);
    | MSIR.Op.Alloca =>
        CheckAlloca(c, i);
    | MSIR.Op.AllocaDyn =>
        (* byteCount operand must be an integer; result is ptr void *)
        VAR res := MSIR.InsnResult(i);  resT: MSIR.T;
        BEGIN
          IF res = NIL THEN Err(c, "alloca.dyn must have a result"); RETURN END;
          resT := MSIR.ValueType(res);
          IF MSIR.Kind(resT) # MSIR.TypeKind.Ptr THEN
            Err(c, "alloca.dyn result must be ptr type");
          END;
        END;
    | MSIR.Op.Convert =>
        CheckConvert(c, i);
    | MSIR.Op.SIToFP, MSIR.Op.FPToSI,
      MSIR.Op.FPExt,  MSIR.Op.FPTrunc,
      MSIR.Op.ZExt,   MSIR.Op.SExt, MSIR.Op.INarrow,
      MSIR.Op.FPFloor, MSIR.Op.FPCeil, MSIR.Op.FPRound, MSIR.Op.FPAbs =>
        (* Cast/rounding ops: one operand, typed result. No further v0 checks. *)
    | MSIR.Op.ArrayElemAddr =>
        CheckArrayElemAddr(c, i);
    | MSIR.Op.AtomicLoad, MSIR.Op.AtomicRMW =>
        IF AtomicUndecided(i) THEN
          Err(c, "atomic read of a gc_ref with no read-barrier decision ("
                   & MSIR.ValueName(MSIR.InsnResult(i)) & ")");
        END;
    ELSE
        (* Other ops: no v0 checks beyond what the builders enforce. *)
    END;
  END CheckInsn;

(*------------------------------------------ block-level checks *)

PROCEDURE CheckBlock(c: Ctx;  b: MSIR.Block;  resultT: MSIR.T;
                     allowEmpty: BOOLEAN) =
  VAR n := MSIR.BlockInsnCount(b);
  BEGIN
    c.blockLabel := MSIR.BlockLabel(b);
    IF n = 0 THEN
      IF NOT allowEmpty THEN
        ErrAt(c, "block " & c.blockLabel, "empty block");
      END;
      RETURN;
    END;
    (* Check terminator placement: only the last insn may be a terminator. *)
    FOR k := 0 TO n - 1 DO
      VAR i := MSIR.BlockInsn(b, k);
      BEGIN
        c.insnIndex := k;
        CheckInsn(c, i, resultT);
        IF IsTerminator(MSIR.InsnOp(i)) AND k # n - 1 THEN
          Err(c, "terminator op precedes end of block");
        END;
      END;
    END;
    (* The last insn must be a terminator (unless this is a finally block,
       which is the one place we currently allow no terminator — the
       lowering inserts one). 'allowEmpty' covers that case. *)
    IF NOT IsTerminator(MSIR.InsnOp(MSIR.BlockInsn(b, n - 1))) THEN
      IF NOT allowEmpty THEN
        c.insnIndex := n - 1;
        Err(c, "block does not end with a terminator");
      END;
    END;
  END CheckBlock;

(*------------------------------------------------- EH scopes (D26, D8) *)

PROCEDURE ScopeName(s: MSIR.Scope): TEXT =
  BEGIN
    RETURN "s" & Fmt.Int(MSIR.ScopeIndex(s));
  END ScopeName;

(* The scope tree is well formed and handler parameters match their
   exceptions' arguments. *)
PROCEDURE CheckScopes(c: Ctx;  p: MSIR.Proc) =
  VAR s, parent, owner: MSIR.Scope;  where: TEXT;  kind: MSIR.ScopeKind;
  BEGIN
    FOR k := 1 TO MSIR.ProcScopeCount(p) - 1 DO
      s := MSIR.ProcScopeAt(p, k);
      kind := MSIR.ScopeKindOf(s);
      parent := MSIR.ScopeParent(s);
      owner := MSIR.ScopeOwner(s);
      where := "scope " & ScopeName(s);
      IF parent = NIL OR MSIR.ScopeIndex(parent) >= k THEN
        ErrAt(c, where, "parent must be an earlier scope");
        RETURN;
      END;
      IF MSIR.ScopeEntry(s) = NIL THEN
        ErrAt(c, where, "no entry block");
      ELSIF MSIR.BlockScope(MSIR.ScopeEntry(s)) # s THEN
        ErrAt(c, where, "entry block " & MSIR.BlockLabel(MSIR.ScopeEntry(s))
                          & " is not in the scope");
      END;
      CASE kind OF
      | MSIR.ScopeKind.Finally =>
          CheckCode(c, where, s, MSIR.ScopeFinally(s), "FINALLY code",
                    MSIR.ScopeKind.FinallyCode);
          IF MSIR.ScopeFinally(s) # NIL
             AND MSIR.BlockParamCount(MSIR.ScopeFinally(s)) # 0 THEN
            ErrAt(c, where, "FINALLY code takes no parameters");
          END;
      | MSIR.ScopeKind.Except =>
          IF MSIR.ScopeHandlerCount(s) = 0 THEN ErrAt(c, where, "no handlers") END;
          FOR h := 0 TO MSIR.ScopeHandlerCount(s) - 1 DO
            CheckHandler(c, where, s, MSIR.ScopeHandler(s, h),
                         h = MSIR.ScopeHandlerCount(s) - 1);
          END;
      | MSIR.ScopeKind.Handler, MSIR.ScopeKind.FinallyCode =>
          IF owner = NIL OR MSIR.ScopeParent(owner) # parent THEN
            ErrAt(c, where, "must be in its owner TRY scope's parent");
          END;
      | MSIR.ScopeKind.Proc =>
          ErrAt(c, where, "only the root scope may be of kind Proc");
      END;
    END;
  END CheckScopes;

(* entry, the start of a handler's or the FINALLY's code, is the entry of a
   scope of the given kind owned by s. *)
PROCEDURE CheckCode(c: Ctx;  where: TEXT;  s: MSIR.Scope;  entry: MSIR.Block;
                    what: TEXT;  kind: MSIR.ScopeKind) =
  VAR cs: MSIR.Scope;
  BEGIN
    IF entry = NIL THEN ErrAt(c, where, "no " & what);  RETURN END;
    cs := MSIR.BlockScope(entry);
    IF MSIR.ScopeKindOf(cs) # kind OR MSIR.ScopeOwner(cs) # s
       OR MSIR.ScopeEntry(cs) # entry THEN
      ErrAt(c, where, what & " " & MSIR.BlockLabel(entry)
                        & " must be the entry of a scope it owns");
    END;
  END CheckCode;

PROCEDURE CheckHandler(c: Ctx;  where: TEXT;  s: MSIR.Scope;
                       READONLY h: MSIR.Handler;  last: BOOLEAN) =
  VAR argT: MSIR.T := NIL;  name := "else";
  BEGIN
    IF h.exc # NIL THEN
      argT := MSIR.ExcDescArgType(h.exc);
      name := MSIR.ExcDescName(h.exc);
    ELSIF NOT last THEN
      ErrAt(c, where, "the ELSE handler must be the last");
    END;
    CheckCode(c, where, s, h.entry, "handler " & name, MSIR.ScopeKind.Handler);
    IF h.entry = NIL THEN RETURN END;
    (* The entry takes the argument, or nothing if the handler ignores it. *)
    CASE MSIR.BlockParamCount(h.entry) OF
    | 0 =>
    | 1 =>
        IF argT = NIL THEN
          ErrAt(c, where, "handler " & name & ": the exception has no argument");
        ELSIF NOT MSIR.Equal(MSIR.ValueType(MSIR.BlockParamValue(h.entry, 0)),
                             argT) THEN
          ErrAt(c, where, "handler " & name & ": parameter type is not the argument's");
        END;
    ELSE
      ErrAt(c, where, "handler " & name & " takes at most the argument");
    END;
  END CheckHandler;

(* D8: an edge from b to target stays in b's scope or enters a child Except
   or Finally scope through its entry; anything else must be unwind_to,
   which may only leave scopes.  Handler and FinallyCode scopes are entered
   only by the EH mechanism. *)
PROCEDURE CheckEdge(c: Ctx;  b, target: MSIR.Block;  unwind: BOOLEAN) =
  VAR from, to: MSIR.Scope;
  BEGIN
    IF target = NIL THEN RETURN END;
    from := MSIR.BlockScope(b);
    to := MSIR.BlockScope(target);
    IF unwind THEN
      IF to = from OR NOT MSIR.ScopeIsAncestor(to, from) THEN
        Err(c, "unwind_to " & MSIR.BlockLabel(target)
                 & " must leave scopes (from " & ScopeName(from) & " to "
                 & ScopeName(to) & ")");
      END;
    ELSIF to # from
          AND NOT (MSIR.ScopeParent(to) = from AND MSIR.ScopeEntry(to) = target
                   AND MSIR.ScopeKindOf(to) IN SET OF MSIR.ScopeKind {
                         MSIR.ScopeKind.Except, MSIR.ScopeKind.Finally }) THEN
      Err(c, "branch to " & MSIR.BlockLabel(target) & " crosses scopes (from "
               & ScopeName(from) & " to " & ScopeName(to) & "); use unwind_to");
    END;
  END CheckEdge;

PROCEDURE CheckBlockScope(c: Ctx;  b: MSIR.Block) =
  VAR n := MSIR.BlockInsnCount(b);  i: MSIR.Insn;
      inScope := MSIR.ScopeIndex(MSIR.BlockScope(b)) # 0;
  BEGIN
    IF n = 0 THEN RETURN END;
    c.blockLabel := MSIR.BlockLabel(b);
    (* Ops only MSIREH produces, and handler.activation outside handler
       code. *)
    FOR k := 0 TO n - 1 DO
      i := MSIR.BlockInsn(b, k);
      c.insnIndex := k;
      CASE MSIR.InsnOp(i) OF
      | MSIR.Op.Invoke, MSIR.Op.InvokeIndirect, MSIR.Op.LandingPad,
        MSIR.Op.ExtractValue, MSIR.Op.Resume =>
          IF NOT c.lowered THEN
            Err(c, "invoke/landingpad/extractvalue/resume appear only after "
                     & "EH lowering (MSIREH); use EH scopes (D26)");
          END;
      | MSIR.Op.HandlerActivation =>
          IF NOT InHandler(MSIR.BlockScope(b)) THEN
            Err(c, "handler.activation outside handler or FINALLY code");
          END;
      ELSE
      END;
    END;
    c.insnIndex := n - 1;
    i := MSIR.BlockInsn(b, n - 1);
    CASE MSIR.InsnOp(i) OF
    | MSIR.Op.Br => CheckEdge(c, b, MSIR.InsnBrTarget(i, 0), FALSE);
    | MSIR.Op.CondBr =>
        CheckEdge(c, b, MSIR.InsnBrTarget(i, 0), FALSE);
        CheckEdge(c, b, MSIR.InsnBrTarget(i, 1), FALSE);
    | MSIR.Op.Typecase =>
        FOR k := 0 TO MSIR.InsnTypecaseClauseCount(i) - 1 DO
          CheckEdge(c, b, MSIR.InsnTypecaseClause(i, k).block, FALSE);
        END;
    | MSIR.Op.Case =>
        CheckEdge(c, b, MSIR.InsnCaseDefault(i), FALSE);
        FOR k := 0 TO MSIR.InsnCaseLabelCount(i) - 1 DO
          CheckEdge(c, b, MSIR.InsnCaseLabel(i, k).block, FALSE);
        END;
    | MSIR.Op.UnwindTo => CheckEdge(c, b, MSIR.InsnBrTarget(i, 0), TRUE);
    | MSIR.Op.Ret =>
        IF inScope THEN Err(c, "ret inside an EH scope; use ret_through_envelope") END;
    | MSIR.Op.RetThroughEnvelope =>
        IF NOT inScope THEN Err(c, "ret_through_envelope outside any EH scope") END;
    | MSIR.Op.EndFinally =>
        IF MSIR.ScopeKindOf(MSIR.BlockScope(b)) # MSIR.ScopeKind.FinallyCode THEN
          Err(c, "end_finally outside FINALLY code");
        END;
    | MSIR.Op.Raise =>
        VAR exc := MSIR.InsnExcDesc(i);
        BEGIN
          IF exc = NIL THEN
            Err(c, "raise without an exception");
          ELSIF MSIR.ExcDescArgType(exc) = NIL THEN
            IF MSIR.InsnOperandCount(i) # 0 THEN
              Err(c, "raise " & MSIR.ExcDescName(exc)
                       & ": the exception takes no argument");
            END;
          ELSIF MSIR.ExcDescArgByRef(exc) THEN
            (* the argument's address; the box's typecell is the
               exception's (D35) *)
            IF MSIR.InsnOperandCount(i) # 1 THEN
              Err(c, "raise " & MSIR.ExcDescName(exc)
                       & ": argument does not match the exception");
            ELSIF MSIR.ExcDescBoxCell(exc) = NIL THEN
              Err(c, "raise " & MSIR.ExcDescName(exc)
                       & ": no box typecell for the by-reference argument");
            ELSIF MSIR.ValueDefInsn(MSIR.ExcDescBoxCell(exc)) # NIL THEN
              (* the descriptor is the module's: its cell may not be a
                 value some procedure computes *)
              Err(c, "raise " & MSIR.ExcDescName(exc)
                       & ": the box typecell is a procedure's value");
            ELSIF MSIR.Kind(MSIR.ValueType(MSIR.InsnOperand(i, 0))) # MSIR.TypeKind.Ptr THEN
              Err(c, "raise " & MSIR.ExcDescName(exc)
                       & ": a by-reference argument is passed by its address");
            END;
          ELSIF MSIR.InsnOperandCount(i) # 1 THEN
            Err(c, "raise " & MSIR.ExcDescName(exc)
                     & ": argument does not match the exception");
          END;
        END;
    ELSE
    END;
  END CheckBlockScope;

(* s is in handler or FINALLY code, where handler.activation is valid. *)
PROCEDURE InHandler(s: MSIR.Scope): BOOLEAN =
  BEGIN
    WHILE s # NIL DO
      IF MSIR.ScopeKindOf(s) IN SET OF MSIR.ScopeKind {
           MSIR.ScopeKind.Handler, MSIR.ScopeKind.FinallyCode} THEN
        RETURN TRUE;
      END;
      s := MSIR.ScopeParent(s);
    END;
    RETURN FALSE;
  END InHandler;

(*------------------------------------------ procedure / module entries *)

PROCEDURE VerifyProc(p: MSIR.Proc;  lowered := FALSE): REF ARRAY OF TEXT =
  VAR
    c := NEW(Ctx, lowered := lowered);
    resultT: MSIR.T;
  BEGIN
    IF p = NIL THEN RETURN NIL END;
    resultT := MSIR.ProcResultType(p);
    c.errors := NEW(RefSeq.T).init();
    c.procName := MSIR.ProcName(p);
    CheckSignature(c, p);
    IF MSIR.ProcBlockCount(p) = 0 THEN
      (* zero-block procedure = forward declaration; nothing to verify *)
    ELSE
      CheckScopes(c, p);
      FOR k := 0 TO MSIR.ProcBlockCount(p) - 1 DO
        CheckBlock(c, MSIR.ProcBlock(p, k), resultT, FALSE);
        CheckBlockScope(c, MSIR.ProcBlock(p, k));
      END;
    END;
    RETURN ResultArray(c.errors);
  END VerifyProc;

PROCEDURE ResultArray(errs: RefSeq.T): REF ARRAY OF TEXT =
  VAR
    n := errs.size();
    r: REF ARRAY OF TEXT;
  BEGIN
    IF n = 0 THEN RETURN NIL END;
    r := NEW(REF ARRAY OF TEXT, n);
    FOR i := 0 TO n - 1 DO r[i] := errs.get(i) END;
    RETURN r;
  END ResultArray;

PROCEDURE VerifyModule(m: MSIR.Module;  lowered := FALSE;
                       typeTable := TRUE): REF ARRAY OF TEXT =
  VAR
    all := NEW(RefSeq.T).init();
  BEGIN
    FOR k := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR errs := VerifyProc(MSIR.ModuleProc(m, k), lowered);
      BEGIN
        IF errs # NIL THEN
          FOR j := 0 TO LAST(errs^) DO all.addhi(errs[j]) END;
        END;
      END;
    END;
    IF typeTable THEN
      CheckTypeTable(m, all);
      CheckTypeUses(m, all);
    END;
    RETURN ResultArray(all);
  END VerifyModule;

(*---------------------------------------------- the type table (O24) ----*)

PROCEDURE UidName(uid: INTEGER): TEXT =
  BEGIN
    RETURN "0x" & Fmt.Unsigned(Word.And(uid, 16_FFFFFFFF), 16);
  END UidName;

CONST Composite = SET OF MSIR.TypeKind {MSIR.TypeKind.Struct,
                                        MSIR.TypeKind.Object,
                                        MSIR.TypeKind.FixedArray,
                                        MSIR.TypeKind.OpenArray};

(* A field is packed when its offset or size is not whole bytes. *)
PROCEDURE Packed(READONLY f: MSIR.Field): BOOLEAN =
  BEGIN
    RETURN f.offset MOD Target.Byte # 0 OR f.bitSize MOD Target.Byte # 0;
  END Packed;

(* The bits a struct's fields reach, padding included: its size in M3. *)
PROCEDURE StructBits(t: MSIR.T): INTEGER =
  VAR end := 0;
  BEGIN
    FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
      WITH f = MSIR.StructField(t, i) DO
        end := MAX(end, f.offset + f.bitSize);
      END;
    END;
    RETURN end;
  END StructBits;

(* The position in t of the field of M3 index index: an object type's own
   field of that index, or a struct's of that index among its named
   fields (one named "" is padding); -1 if none. *)
PROCEDURE FieldPos(t: MSIR.T;  index: INTEGER): INTEGER =
  VAR k := 0;
  BEGIN
    IF index < 0 THEN RETURN -1 END;
    IF MSIR.Kind(t) = MSIR.TypeKind.Object THEN
      IF index < MSIR.ObjectFieldCount(t) THEN RETURN index END;
      RETURN -1;
    END;
    FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
      WITH nm = MSIR.StructField(t, i).name DO
        IF nm # NIL AND Text.Length(nm) > 0 THEN
          IF k = index THEN RETURN i END;
          INC(k);
        END;
      END;
    END;
    RETURN -1;
  END FieldPos;

PROCEDURE FieldAt(t: MSIR.T;  i: INTEGER): MSIR.Field =
  BEGIN
    IF MSIR.Kind(t) = MSIR.TypeKind.Object THEN RETURN MSIR.ObjectField(t, i) END;
    RETURN MSIR.StructField(t, i);
  END FieldAt;

PROCEDURE FieldCount(t: MSIR.T): INTEGER =
  BEGIN
    IF MSIR.Kind(t) = MSIR.TypeKind.Object THEN RETURN MSIR.ObjectFieldCount(t) END;
    RETURN MSIR.StructFieldCount(t);
  END FieldCount;

(* Each indexed type on its own: in order; its fields at non-negative
   offsets, of stated sizes, overlapping no other, an object's within its
   data; the types it holds inline, and an object's supertype, indexed. *)
PROCEDURE CheckTypeTable(m: MSIR.Module;  errs: RefSeq.T) =
  VAR t, sup: MSIR.T;  where: TEXT;  n, dataOff: INTEGER;
  PROCEDURE Err(msg: TEXT) =
    BEGIN errs.addhi("type table: " & where & ": " & msg) END Err;
  PROCEDURE Held(ht: MSIR.T;  what: TEXT) =
    BEGIN
      IF ht # NIL AND MSIR.Kind(ht) IN Composite AND MSIR.TypeUID(ht) # 0
         AND MSIR.ModuleType(m, MSIR.TypeUID(ht)) = NIL THEN
        Err(what & " " & UidName(MSIR.TypeUID(ht)) & " is not in the table");
      END;
    END Held;
  BEGIN
    FOR k := 0 TO MSIR.ModuleTypeCount(m) - 1 DO
      t := MSIR.ModuleTypeAt(m, k);
      where := UidName(MSIR.TypeUID(t));
      IF k > 0 AND MSIR.TypeUID(MSIR.ModuleTypeAt(m, k - 1)) >= MSIR.TypeUID(t) THEN
        Err("out of order");
      END;
      CASE MSIR.Kind(t) OF
      | MSIR.TypeKind.Struct, MSIR.TypeKind.Object =>
          n := FieldCount(t);
          dataOff := 0;
          IF MSIR.Kind(t) = MSIR.TypeKind.Object THEN
            sup := MSIR.ObjectSuper(t);
            dataOff := MAX(0, MSIR.ObjectDataOffset(t));
            IF sup = NIL AND MSIR.ObjectDataOffset(t) < 0 AND n > 0 THEN
              Err("an opaque object type with fields");
            END;
            IF sup # NIL THEN
              IF MSIR.Kind(sup) # MSIR.TypeKind.Object THEN
                Err("its supertype is not an object type");
              ELSE
                Held(sup, "its supertype");
              END;
            END;
          END;
          FOR i := 0 TO n - 1 DO
            WITH f = FieldAt(t, i) DO
              IF f.offset < dataOff OR f.bitSize < 0 THEN
                Err("field " & Fmt.Int(i) & " at offset " & Fmt.Int(f.offset)
                    & ", of size " & Fmt.Int(f.bitSize));
              END;
              Held(f.type, "field " & Fmt.Int(i) & "'s type");
              FOR j := 0 TO i - 1 DO
                WITH g = FieldAt(t, j) DO
                  IF f.bitSize > 0 AND g.bitSize > 0
                     AND f.offset < g.offset + g.bitSize
                     AND g.offset < f.offset + f.bitSize THEN
                    Err("fields " & Fmt.Int(j) & " and " & Fmt.Int(i)
                        & " overlap");
                  END;
                END;
              END;
            END;
          END;
      | MSIR.TypeKind.FixedArray =>
          IF MSIR.ArrayStride(t) < 0 THEN Err("a negative stride") END;
          Held(MSIR.FixedArrayElt(t), "its element");
      | MSIR.TypeKind.OpenArray =>
          IF MSIR.ArrayStride(t) < 0 THEN Err("a negative stride") END;
          Held(MSIR.OpenArrayElt(t), "its element");
      ELSE
          Err("not a record, object or array type");
      END;
    END;
  END CheckTypeTable;

(* The uses: every field.addr's field is in the table, at the offset its
   instruction adds; every record, object or array type an MSIR type in
   the module carries the GlobalUID of is in it, and a record's or array's
   size, as the lowerings lay it out (MSIRLayout.Size), is the table's. *)
PROCEDURE CheckTypeUses(m: MSIR.Module;  errs: RefSeq.T) =
  VAR p: MSIR.Proc;  b: MSIR.Block;  i: MSIR.Insn;  where: TEXT;
      seen := NEW(IntIntTbl.Default).init();  dummy: INTEGER;
  PROCEDURE Err(msg: TEXT) =
    BEGIN errs.addhi(where & ": " & msg) END Err;
  PROCEDURE Carried(t: MSIR.T) =
    VAR uid, a, sz, want: INTEGER;  e: MSIR.T;
    BEGIN
      IF t = NIL THEN RETURN END;
      CASE MSIR.Kind(t) OF
      | MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot =>
          Carried(MSIR.EltType(t));
          RETURN;
      | MSIR.TypeKind.Struct, MSIR.TypeKind.Object,
        MSIR.TypeKind.FixedArray, MSIR.TypeKind.OpenArray =>
      ELSE RETURN;
      END;
      uid := MSIR.TypeUID(t);
      IF uid # 0 THEN
        IF seen.get(uid, dummy) THEN RETURN END;
        EVAL seen.put(uid, 0);
        e := MSIR.ModuleType(m, uid);
        IF e = NIL THEN
          Err("type " & UidName(uid) & " is not in the type table");
        ELSIF MSIR.Kind(e) # MSIR.Kind(t) AND NOT (MSIR.IsRecord(t) AND MSIR.IsRecord(e)) THEN
          Err("type " & UidName(uid) & " is of another kind in the type table");
        ELSIF MSIR.IsRecord(t) THEN
          (* a struct, or bytes: whole ones *)
          sz := MSIRLayout.Size(t, a);
          want := MSIRLayout.RoundUp(StructBits(e), Target.Byte);
          IF sz >= 0 AND sz * Target.Byte # want THEN
            Err("record " & UidName(uid) & " is laid out in "
                & Fmt.Int(sz * Target.Byte) & " bits, the table says "
                & Fmt.Int(want));
          END;
        ELSIF MSIR.Kind(t) = MSIR.TypeKind.FixedArray THEN
          sz := MSIRLayout.Size(t, a);
          want := MSIR.ArrayStride(e);
          IF want = 0 THEN
            want := MSIRLayout.Size(MSIR.FixedArrayElt(e), a) * Target.Byte;
          END;
          want := want * MSIR.FixedArrayLen(e);
          IF sz >= 0 AND sz * Target.Byte # want THEN
            Err("array " & UidName(uid) & " is laid out in "
                & Fmt.Int(sz * Target.Byte) & " bits, the table says "
                & Fmt.Int(want));
          END;
        END;
      END;
      CASE MSIR.Kind(t) OF
      | MSIR.TypeKind.Struct =>
          FOR k := 0 TO MSIR.StructFieldCount(t) - 1 DO
            Carried(MSIR.StructField(t, k).type);
          END;
      | MSIR.TypeKind.FixedArray => Carried(MSIR.FixedArrayElt(t));
      | MSIR.TypeKind.OpenArray => Carried(MSIR.OpenArrayElt(t));
      ELSE (* an object type's fields are not held inline *)
      END;
    END Carried;
  BEGIN
    where := MSIR.ModuleName(m);
    FOR k := 0 TO MSIR.ModuleGlobalCount(m) - 1 DO
      Carried(MSIR.GlobalType(MSIR.ModuleGlobal(m, k)));
    END;
    FOR k := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      p := MSIR.ModuleProc(m, k);
      where := MSIR.ProcName(p);
      FOR j := 0 TO MSIR.ProcParamCount(p) - 1 DO
        Carried(MSIR.ValueType(MSIR.ProcParam(p, j)));
      END;
      FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
        b := MSIR.ProcBlock(p, bi);
        FOR ii := 0 TO MSIR.BlockInsnCount(b) - 1 DO
          i := MSIR.BlockInsn(b, ii);
          where := MSIR.ProcName(p) & ": block " & MSIR.BlockLabel(b)
                   & ": insn " & Fmt.Int(ii);
          IF MSIR.InsnResult(i) # NIL THEN
            Carried(MSIR.ValueType(MSIR.InsnResult(i)));
          END;
          FOR o := 0 TO MSIR.InsnOperandCount(i) - 1 DO
            IF MSIR.InsnOperand(i, o) # NIL THEN
              Carried(MSIR.ValueType(MSIR.InsnOperand(i, o)));
            END;
          END;
          IF MSIR.InsnOp(i) = MSIR.Op.FieldAddr THEN CheckFieldAddr(m, i, where, errs) END;
        END;
      END;
    END;
  END CheckTypeUses;

PROCEDURE CheckFieldAddr(m: MSIR.Module;  i: MSIR.Insn;  where: TEXT;
                         errs: RefSeq.T) =
  VAR uid := MSIR.InsnTypeUid(i);  index := MSIR.InsnFieldIndex(i);
      off := MSIR.InsnExtractIdx(i) * Target.Byte;
      in := MSIR.InsnFieldIn(i);  t: MSIR.T;  at, pos: INTEGER;
  PROCEDURE Err(msg: TEXT) =
    BEGIN
      errs.addhi(where & ": field.addr " & UidName(uid) & "#" & Fmt.Int(index)
                 & ": " & msg);
    END Err;
  BEGIN
    IF uid = 0 THEN Err("names no type");  RETURN END;
    t := MSIR.ModuleType(m, uid);
    IF t = NIL THEN Err("its type is not in the type table");  RETURN END;
    IF (in = MSIR.FieldIn.Record) # (MSIR.Kind(t) = MSIR.TypeKind.Struct)
       OR (in # MSIR.FieldIn.Record AND MSIR.Kind(t) # MSIR.TypeKind.Object) THEN
      Err("the table's type is of the wrong kind");  RETURN;
    END;
    pos := FieldPos(t, index);
    IF pos < 0 THEN Err("no such field in the table");  RETURN END;
    WITH f = FieldAt(t, pos) DO
      IF MSIR.InsnFieldName(i) # NIL AND f.name # NIL
         AND NOT Text.Equal(MSIR.InsnFieldName(i), f.name) THEN
        Err("named " & MSIR.InsnFieldName(i) & ", the table's is " & f.name);
      END;
      IF Packed(f) THEN Err("a packed field") END;
      at := f.offset;
      CASE in OF
      | MSIR.FieldIn.Record =>
      | MSIR.FieldIn.Object =>
          IF MSIR.ObjectDataOffset(t) < 0 THEN
            Err("in the object, but its data offset is known only at run time");
            RETURN;
          END;
      | MSIR.FieldIn.ObjectData =>
          (* from the object's data, wherever the typecell puts it *)
          IF MSIR.ObjectDataOffset(t) >= 0 THEN DEC(at, MSIR.ObjectDataOffset(t)) END;
      END;
      IF off # at THEN
        Err("at bit " & Fmt.Int(off) & ", the table's at " & Fmt.Int(at));
      END;
    END;
  END CheckFieldAddr;

(*---------------------------------------------- read-barrier audit ----*)

PROCEDURE AtomicUndecided(i: MSIR.Insn): BOOLEAN =
(* TRUE iff atomic read i (atomic.load, atomic.rmw) yields a traced
   reference but carries no front-end read-barrier decision (D30).  The
   front end decides for every such read, so this is an error, and the
   lowerings, which act only on a decision, assert it never happens. *)
  VAR res := MSIR.InsnResult(i);
  BEGIN
    RETURN res # NIL
       AND MSIR.Kind(MSIR.ValueType(res)) = MSIR.TypeKind.GcRef
       AND MSIR.InsnAtomicBarrier(i) = MSIR.BarrierDecision.Undecided;
  END AtomicUndecided;

PROCEDURE LocalProvenance(v: MSIR.Value): BOOLEAN =
(* TRUE iff the address value derives from a function-local alloca through
   pure address arithmetic: storage in the frame, which never needs a read
   barrier (locals are roots: the conservative stack scan blackens whole
   frames at the flip, so refs in local storage point to black objects, and
   post-flip stores into locals came from barriered loads).  A traced load
   from anywhere else — globals, params used as addresses (byref formals),
   pointers themselves loaded from memory, open-array element addresses —
   is gc.load or carries the front end's no-barrier decision (a constant). *)
  VAR steps := 0;
  BEGIN
    LOOP
      INC(steps);
      IF v = NIL OR steps > 64 THEN RETURN FALSE END;
      CASE MSIR.GetValueKind(v) OF
      | MSIR.ValueKind.InsnResult =>
          VAR d := MSIR.ValueDefInsn(v);
          BEGIN
            IF d = NIL THEN RETURN FALSE END;
            CASE MSIR.InsnOp(d) OF
            | MSIR.Op.Alloca, MSIR.Op.AllocaDyn =>
                RETURN TRUE;
            | MSIR.Op.PtrAdd, MSIR.Op.FieldAddr, MSIR.Op.PtrAddDyn,
              MSIR.Op.ArrayElemAddr, MSIR.Op.Convert =>
                v := MSIR.InsnOperand(d, 0);
            ELSE
                RETURN FALSE;
            END;
          END;
      ELSE
          RETURN FALSE;
      END;
    END;
  END LocalProvenance;

(* EXPORTED *)
PROCEDURE AuditReadBarriers(m: MSIR.Module): REF ARRAY OF TEXT =
(* Read-barrier consistency audit.  The front end decides each read barrier
   (D30: Expr.LoadNeedsBarrier) and the IR carries the decision out: gc.load
   where a barrier is needed, a load built by BuildUnbarrieredLoad where it is
   not.  Report (1) every plain load whose RESULT is a traced ref (gc_ref)
   from a non-local address that carries no front-end decision (a load path
   that bypassed the predicate), and (2) every instruction operand typed
   gc_ref whose defining insn is a plain load of a NON-ref type from a
   non-local address (a loaded pointer "laundered" into a traced ref by
   RetypeValue, bypassing the predicate).  (4) every atomic read (atomic.load,
   atomic.rmw) of a gc_ref with no front-end decision, from any address:
   the front end decides for each, as for plain loads it records "no
   barrier", and a decision of either kind is accepted, as for plain loads
   (VerifyModule reports the same as an error). *)
  VAR all := NEW(RefSeq.T).init();
  BEGIN
    FOR k := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p  := MSIR.ModuleProc(m, k);
          pn := MSIR.ProcName(p);
      BEGIN
        IF pn = NIL THEN pn := "<anon>" END;
        FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
          VAR b := MSIR.ProcBlock(p, bi);
          BEGIN
            FOR ii := 0 TO MSIR.BlockInsnCount(b) - 1 DO
              VAR i   := MSIR.BlockInsn(b, ii);
                  res := MSIR.InsnResult(i);
              BEGIN
                (* (1) plain load producing gc_ref *)
                IF MSIR.InsnOp(i) = MSIR.Op.Load AND res # NIL
                   AND MSIR.Kind(MSIR.ValueType(res)) = MSIR.TypeKind.GcRef
                   AND NOT MSIR.InsnUnbarriered(i)
                   AND NOT LocalProvenance(MSIR.InsnOperand(i, 0)) THEN
                  all.addhi(pn & ": block " & MSIR.BlockLabel(b)
                            & ": plain load of gc_ref from non-local address, no front-end decision ("
                            & MSIR.ValueName(res) & ")");
                END;
                (* (3) plain load of a struct or array holding gc_refs (a
                   block copy, #1388) from a non-local address with no
                   front-end decision: neither MSIRBuilder.LoadBlock's
                   barriered copy nor its recorded "no barrier". *)
                IF MSIR.InsnOp(i) = MSIR.Op.Load AND res # NIL
                   AND MSIR.Kind(MSIR.ValueType(res)) # MSIR.TypeKind.GcRef
                   AND MSIR.HoldsGcRef(MSIR.ValueType(res))
                   AND NOT MSIR.InsnUnbarriered(i)
                   AND NOT LocalProvenance(MSIR.InsnOperand(i, 0)) THEN
                  all.addhi(pn & ": block " & MSIR.BlockLabel(b)
                            & ": plain load of an aggregate holding gc_refs from non-local address, no front-end decision ("
                            & MSIR.ValueName(res) & ")");
                END;
                (* (4) atomic read of a gc_ref with no front-end decision *)
                IF MSIR.InsnOp(i) IN SET OF MSIR.Op {MSIR.Op.AtomicLoad,
                                                     MSIR.Op.AtomicRMW}
                   AND AtomicUndecided(i) THEN
                  all.addhi(pn & ": block " & MSIR.BlockLabel(b)
                            & ": atomic read of gc_ref, no front-end decision ("
                            & MSIR.ValueName(res) & ")");
                END;
                (* (2) gc_ref operand defined by a plain non-ref load *)
                FOR oi := 0 TO MSIR.InsnOperandCount(i) - 1 DO
                  VAR op := MSIR.InsnOperand(i, oi);
                  BEGIN
                    IF op # NIL
                       AND MSIR.GetValueKind(op) = MSIR.ValueKind.InsnResult
                       AND MSIR.Kind(MSIR.ValueType(op)) = MSIR.TypeKind.GcRef
                    THEN
                      VAR d := MSIR.ValueDefInsn(op);
                      BEGIN
                        IF d # NIL AND MSIR.InsnOp(d) = MSIR.Op.Load THEN
                          VAR dres := MSIR.InsnResult(d);
                          BEGIN
                            IF dres # NIL
                               AND MSIR.Kind(MSIR.ValueType(dres))
                                   # MSIR.TypeKind.GcRef
                               AND NOT LocalProvenance(MSIR.InsnOperand(d, 0))
                            THEN
                              all.addhi(pn & ": block " & MSIR.BlockLabel(b)
                                & ": gc_ref operand laundered from plain "
                                & "non-ref load (" & MSIR.ValueName(op) & ")");
                            END;
                          END;
                        END;
                      END;
                    END;
                  END;
                END;
              END;
            END;
          END;
        END;
      END;
    END;
    RETURN ResultArray(all);
  END AuditReadBarriers;

BEGIN
END MSIRVerifier.
