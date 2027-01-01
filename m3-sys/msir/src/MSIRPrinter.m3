MODULE MSIRPrinter;

IMPORT MSIR, MSIRLayout, Wr, Fmt, Thread, Text, TInt, Word;

<*FATAL Thread.Alerted, Wr.Failure*>

CONST FieldInName = ARRAY MSIR.FieldIn OF TEXT {"record", "object", "objdata"};

(* A type's GlobalUID, which is 32 bits, in hex. *)
PROCEDURE UidText (uid: INTEGER): TEXT =
  BEGIN RETURN Fmt.Unsigned (Word.And (uid, 16_FFFFFFFF)) END UidText;

(* the slot an address reaches, if said (O25): ", any ref" or ", ref 0x..." *)
PROCEDURE PutSlot (wr: Wr.T;  i: MSIR.Insn) =
  BEGIN
    CASE MSIR.InsnSlotKind(i) OF
    | MSIR.SlotKind.None => (* nothing said *)
    | MSIR.SlotKind.AnyRef => Wr.PutText(wr, ", any ref");
    | MSIR.SlotKind.Ref =>
        Wr.PutText(wr, ", ref 0x" & UidText(MSIR.InsnSlotUid(i)));
    END;
  END PutSlot;

PROCEDURE Type(wr: Wr.T;  t: MSIR.T) =
  BEGIN
    IF t = NIL THEN Wr.PutText(wr, "<nil-type>"); RETURN END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.Void => Wr.PutText(wr, "void");
    | MSIR.TypeKind.I1   => Wr.PutText(wr, "i1");
    | MSIR.TypeKind.I8   => Wr.PutText(wr, "i8");
    | MSIR.TypeKind.I16  => Wr.PutText(wr, "i16");
    | MSIR.TypeKind.I32  => Wr.PutText(wr, "i32");
    | MSIR.TypeKind.I64  => Wr.PutText(wr, "i64");
    | MSIR.TypeKind.IWide =>
        IF MSIR.IsSignedInt(t) THEN Wr.PutText(wr, "s") END;  (* TIS *)
        Wr.PutText(wr, "i");
        Wr.PutText(wr, Fmt.Int(MSIR.BitWidth(t)));
    | MSIR.TypeKind.W8   => Wr.PutText(wr, "word8");
    | MSIR.TypeKind.W16  => Wr.PutText(wr, "word16");
    | MSIR.TypeKind.W32  => Wr.PutText(wr, "word32");
    | MSIR.TypeKind.W64  => Wr.PutText(wr, "word64");
    | MSIR.TypeKind.F32  => Wr.PutText(wr, "f32");
    | MSIR.TypeKind.F64  => Wr.PutText(wr, "f64");
    | MSIR.TypeKind.F128 => Wr.PutText(wr, "f128");
    | MSIR.TypeKind.Ptr =>
        Wr.PutText(wr, "ptr ");
        Type(wr, MSIR.EltType(t));
    | MSIR.TypeKind.GcRef =>
        Wr.PutText(wr, "gc_ref ");
        Type(wr, MSIR.EltType(t));
    | MSIR.TypeKind.GcSlot =>
        Wr.PutText(wr, "gc_slot ");
        Type(wr, MSIR.EltType(t));
    | MSIR.TypeKind.Struct =>
        Wr.PutText(wr, "@");
        Wr.PutText(wr, MSIR.StructName(t));
    | MSIR.TypeKind.Object =>
        Wr.PutText(wr, "@");
        Wr.PutText(wr, MSIR.ObjectName(t));
    | MSIR.TypeKind.OpenArray =>
        Wr.PutText(wr, "openarray<");
        Wr.PutText(wr, Fmt.Int(MSIR.OpenArrayRank(t)));
        Wr.PutText(wr, "> ");
        Type(wr, MSIR.OpenArrayElt(t));
    | MSIR.TypeKind.FixedArray =>
        Wr.PutText(wr, "[");
        Wr.PutText(wr, Fmt.Int(MSIR.FixedArrayLen(t)));
        Wr.PutText(wr, "]");
        Type(wr, MSIR.FixedArrayElt(t));
    | MSIR.TypeKind.Enum =>
        Wr.PutText(wr, "enum ");
        Wr.PutText(wr, MSIR.StructName(t));
    END;
  END Type;

PROCEDURE PrintQuotedText(wr: Wr.T;  chars: TEXT;  cnt: INTEGER) =
  VAR len := ABS(cnt);
  BEGIN
    IF chars = NIL THEN Wr.PutText(wr, "\"\""); RETURN END;
    Wr.PutChar(wr, '"');
    FOR i := 0 TO len - 1 DO
      VAR c := ORD(Text.GetChar(chars, i));
      BEGIN
        IF c >= 32 AND c < 127 AND c # ORD('"') AND c # ORD('\\') THEN
          Wr.PutChar(wr, VAL(c, CHAR));
        ELSE
          Wr.PutChar(wr, '\\');
          Wr.PutText(wr, Fmt.Pad(Fmt.Unsigned(c, 16), 2, '0'));
        END;
      END;
    END;
    Wr.PutChar(wr, '"');
  END PrintQuotedText;

PROCEDURE Value(wr: Wr.T;  v: MSIR.Value) =
  BEGIN
    IF v = NIL THEN Wr.PutText(wr, "<nil-value>"); RETURN END;
    CASE MSIR.GetValueKind(v) OF
    | MSIR.ValueKind.ConstInt =>
        Type(wr, MSIR.ValueType(v));
        Wr.PutText(wr, " ");
        Wr.PutText(wr, TInt.ToText(MSIR.GetTIntVal(v)));
    | MSIR.ValueKind.ConstFloat =>
        Type(wr, MSIR.ValueType(v));
        Wr.PutText(wr, " ");
        Wr.PutText(wr, MSIR.ValueName(v));
    | MSIR.ValueKind.ConstNil =>
        Wr.PutText(wr, "nil");
    | MSIR.ValueKind.ConstProc =>
        Wr.PutText(wr, "ptr @");
        Wr.PutText(wr, MSIR.ProcName(MSIR.GetConstProc(v)));
    | MSIR.ValueKind.ConstTextLit =>
        PrintQuotedText(wr, MSIR.GetTextLitChars(v), MSIR.GetTextLitCnt(v));
    | MSIR.ValueKind.StructFieldRef =>
        Wr.PutText(wr, MSIR.ValueName(v));  (* @Mod_M3_info *)
        Wr.PutText(wr, "+");
        Wr.PutText(wr, Fmt.Int(MSIR.GetStructFieldOffset(v)));
    | MSIR.ValueKind.ConstStruct =>
        Type(wr, MSIR.ValueType(v));
        Wr.PutText(wr, " { ");
        FOR i := 0 TO MSIR.GetConstStructFieldCount(v) - 1 DO
          IF i > 0 THEN Wr.PutText(wr, ", ") END;
          Value(wr, MSIR.GetConstStructField(v, i));
        END;
        Wr.PutText(wr, " }");
    | MSIR.ValueKind.Param,
      MSIR.ValueKind.BlockParam,
      MSIR.ValueKind.InsnResult,
      MSIR.ValueKind.GlobalRef =>
        Wr.PutText(wr, MSIR.ValueName(v));
    END;
  END Value;

(* For places where we want just the SSA name without type prefix, e.g.
   inside operand lists. *)
PROCEDURE NameRef(wr: Wr.T;  v: MSIR.Value) =
  BEGIN
    IF v = NIL THEN Wr.PutText(wr, "<nil-value>"); RETURN END;
    CASE MSIR.GetValueKind(v) OF
    | MSIR.ValueKind.ConstInt =>
        Wr.PutText(wr, TInt.ToText(MSIR.GetTIntVal(v)));
    | MSIR.ValueKind.ConstFloat =>
        Wr.PutText(wr, MSIR.ValueName(v));
    | MSIR.ValueKind.ConstNil =>
        Wr.PutText(wr, "nil");
    | MSIR.ValueKind.ConstProc =>
        Wr.PutText(wr, "@");
        Wr.PutText(wr, MSIR.ProcName(MSIR.GetConstProc(v)));
    | MSIR.ValueKind.ConstTextLit =>
        PrintQuotedText(wr, MSIR.GetTextLitChars(v), MSIR.GetTextLitCnt(v));
    | MSIR.ValueKind.StructFieldRef =>
        Wr.PutText(wr, MSIR.ValueName(v));
        Wr.PutText(wr, "+");
        Wr.PutText(wr, Fmt.Int(MSIR.GetStructFieldOffset(v)));
    ELSE
        Wr.PutText(wr, MSIR.ValueName(v));
    END;
  END NameRef;

PROCEDURE PredText(p: MSIR.CmpPred): TEXT =
  BEGIN
    CASE p OF
    | MSIR.CmpPred.Eq  => RETURN "eq";
    | MSIR.CmpPred.Ne  => RETURN "ne";
    | MSIR.CmpPred.Slt => RETURN "slt";
    | MSIR.CmpPred.Sle => RETURN "sle";
    | MSIR.CmpPred.Sgt => RETURN "sgt";
    | MSIR.CmpPred.Sge => RETURN "sge";
    | MSIR.CmpPred.Ult => RETURN "ult";
    | MSIR.CmpPred.Ule => RETURN "ule";
    | MSIR.CmpPred.Ugt => RETURN "ugt";
    | MSIR.CmpPred.Uge => RETURN "uge";
    END;
  END PredText;

PROCEDURE FCmpPredText(p: MSIR.FCmpPred): TEXT =
  BEGIN
    CASE p OF
    | MSIR.FCmpPred.OEq => RETURN "oeq";
    | MSIR.FCmpPred.ONe => RETURN "one";
    | MSIR.FCmpPred.OLt => RETURN "olt";
    | MSIR.FCmpPred.OLe => RETURN "ole";
    | MSIR.FCmpPred.OGt => RETURN "ogt";
    | MSIR.FCmpPred.OGe => RETURN "oge";
    | MSIR.FCmpPred.ORd => RETURN "ord";
    | MSIR.FCmpPred.UNe => RETURN "une";
    | MSIR.FCmpPred.ULt => RETURN "ult";
    | MSIR.FCmpPred.ULe => RETURN "ule";
    | MSIR.FCmpPred.UGt => RETURN "ugt";
    | MSIR.FCmpPred.UGe => RETURN "uge";
    END;
  END FCmpPredText;

CONST
  OrderText = ARRAY MSIR.MemOrder OF TEXT {
    "relaxed", "release", "acquire", "acq_rel", "seq_cst" };
  RMWText = ARRAY MSIR.AtomicRMWOp OF TEXT {
    "xchg", "add", "sub", "and", "or", "xor" };

PROCEDURE AtomicBarrier(wr: Wr.T;  i: MSIR.Insn) =
  (* The read-barrier decision of an atomic read of a traced reference, as
     a plain load's: "barrier", or "unbarriered"; nothing if undecided (a
     verifier error) or the result is not a gc_ref. *)
  BEGIN
    CASE MSIR.InsnAtomicBarrier(i) OF
    | MSIR.BarrierDecision.Read => Wr.PutText(wr, " barrier");
    | MSIR.BarrierDecision.None =>
        IF MSIR.Kind(MSIR.ValueType(MSIR.InsnResult(i))) = MSIR.TypeKind.GcRef THEN
          Wr.PutText(wr, " unbarriered");
        END;
    | MSIR.BarrierDecision.Undecided =>
    END;
  END AtomicBarrier;

PROCEDURE OpText(op: MSIR.Op): TEXT =
  BEGIN
    CASE op OF
    | MSIR.Op.Alloca             => RETURN "alloca";
    | MSIR.Op.AllocaDyn          => RETURN "alloca.dyn";
    | MSIR.Op.Load               => RETURN "load";
    | MSIR.Op.Store              => RETURN "store";
    | MSIR.Op.GcLoad             => RETURN "gc.load";
    | MSIR.Op.GcStore            => RETURN "gc.store";
    | MSIR.Op.GcDirty            => RETURN "gc.dirty";
    | MSIR.Op.GcLoadBlock        => RETURN "gc.load_block";
    | MSIR.Op.IAdd               => RETURN "iadd";
    | MSIR.Op.ISub               => RETURN "isub";
    | MSIR.Op.IMul               => RETURN "imul";
    | MSIR.Op.IDiv               => RETURN "idiv";
    | MSIR.Op.IMod               => RETURN "imod";
    | MSIR.Op.IAnd               => RETURN "iand";
    | MSIR.Op.IOr                => RETURN "ior";
    | MSIR.Op.IXor               => RETURN "ixor";
    | MSIR.Op.IShl               => RETURN "ishl";
    | MSIR.Op.ILShr              => RETURN "ilshr";
    | MSIR.Op.IAShr              => RETURN "iashr";
    | MSIR.Op.IUDiv              => RETURN "iudiv";
    | MSIR.Op.IUMod              => RETURN "iumod";
    | MSIR.Op.IRotL              => RETURN "irotl";
    | MSIR.Op.IRotR              => RETURN "irotr";
    | MSIR.Op.Select             => RETURN "select";
    | MSIR.Op.ICmp               => RETURN "icmp";
    | MSIR.Op.FAdd               => RETURN "fadd";
    | MSIR.Op.FSub               => RETURN "fsub";
    | MSIR.Op.FMul               => RETURN "fmul";
    | MSIR.Op.FDiv               => RETURN "fdiv";
    | MSIR.Op.FNeg               => RETURN "fneg";
    | MSIR.Op.FCmp               => RETURN "fcmp";
    | MSIR.Op.Br                 => RETURN "br";
    | MSIR.Op.CondBr             => RETURN "cond_br";
    | MSIR.Op.Ret                => RETURN "ret";
    | MSIR.Op.Unreachable        => RETURN "unreachable";
    | MSIR.Op.UnwindTo           => RETURN "unwind_to";
    | MSIR.Op.RetThroughEnvelope => RETURN "ret_through_envelope";
    | MSIR.Op.EndFinally         => RETURN "end_finally";
    | MSIR.Op.HandlerActivation  => RETURN "handler.activation";
    | MSIR.Op.Call               => RETURN "call";
    | MSIR.Op.Invoke             => RETURN "invoke";
    | MSIR.Op.New                => RETURN "new";
    | MSIR.Op.Method             => RETURN "method";
    | MSIR.Op.Narrow             => RETURN "narrow";
    | MSIR.Op.Istype             => RETURN "istype";
    | MSIR.Op.Typecase           => RETURN "typecase";
    | MSIR.Op.Case             => RETURN "case";
    | MSIR.Op.Raise              => RETURN "raise";
    | MSIR.Op.LandingPad         => RETURN "landingpad";
    | MSIR.Op.ExtractValue       => RETURN "extractvalue";
    | MSIR.Op.Resume             => RETURN "resume";
    | MSIR.Op.OpenArraySize      => RETURN "openarray.size";
    | MSIR.Op.OpenArrayElemAddr  => RETURN "openarray.elem_addr";
    | MSIR.Op.SubscriptCheck     => RETURN "subscript_check";
    | MSIR.Op.NilCheck           => RETURN "nil_check";
    | MSIR.Op.RangeCheck         => RETURN "range_check";
    | MSIR.Op.Fault              => RETURN "fault";
    | MSIR.Op.ShapeCheck         => RETURN "shape_check";
    | MSIR.Op.CovCount           => RETURN "cov_count";
    | MSIR.Op.CovRegister        => RETURN "cov_register";
    | MSIR.Op.Convert            => RETURN "convert";
    | MSIR.Op.SIToFP             => RETURN "sitofp";
    | MSIR.Op.FPToSI             => RETURN "fptosi";
    | MSIR.Op.FPExt              => RETURN "fpext";
    | MSIR.Op.FPTrunc            => RETURN "fptrunc";
    | MSIR.Op.ZExt               => RETURN "zext";
    | MSIR.Op.SExt               => RETURN "sext";
    | MSIR.Op.INarrow              => RETURN "inarrow";
    | MSIR.Op.FPFloor            => RETURN "fpfloor";
    | MSIR.Op.FPCeil             => RETURN "fpceil";
    | MSIR.Op.FPRound            => RETURN "fpround";
    | MSIR.Op.FPAbs              => RETURN "fpabs";
    | MSIR.Op.SetUnion           => RETURN "set_union";
    | MSIR.Op.SetIntersect       => RETURN "set_intersect";
    | MSIR.Op.SetDifference      => RETURN "set_difference";
    | MSIR.Op.SetMember          => RETURN "set_member";
    | MSIR.Op.SetSymDifference   => RETURN "set_sym_difference";
    | MSIR.Op.SetSingleton       => RETURN "set_singleton";
    | MSIR.Op.SetRange           => RETURN "set_range";
    | MSIR.Op.OpenArrayNew       => RETURN "openarray.new";
    | MSIR.Op.ArrayElemAddr      => RETURN "array.elem_addr";
    | MSIR.Op.FieldAddr          => RETURN "field.addr";
    | MSIR.Op.PtrAdd             => RETURN "ptr.add";
    | MSIR.Op.PtrAddDyn            => RETURN "ptr.add_dyn";
    | MSIR.Op.CallIndirect       => RETURN "call.indirect";
    | MSIR.Op.InvokeIndirect     => RETURN "invoke.indirect";
    | MSIR.Op.AtomicFence        => RETURN "atomic.fence";
    | MSIR.Op.AtomicLoad         => RETURN "atomic.load";
    | MSIR.Op.AtomicStore        => RETURN "atomic.store";
    | MSIR.Op.AtomicRMW          => RETURN "atomic.rmw";
    | MSIR.Op.AtomicCmpXchg      => RETURN "atomic.cmpxchg";
    | MSIR.Op.IAddOvf            => RETURN "iadd.ovf";
    | MSIR.Op.ISubOvf            => RETURN "isub.ovf";
    | MSIR.Op.IMulOvf            => RETURN "imul.ovf";
    | MSIR.Op.IAddOverflows      => RETURN "iadd.overflows";
    | MSIR.Op.ISubOverflows      => RETURN "isub.overflows";
    | MSIR.Op.IMulOverflows      => RETURN "imul.overflows";
    END;
  END OpText;

PROCEDURE BrTargetWithArgs(wr: Wr.T;  i: MSIR.Insn;  k: INTEGER) =
  VAR n := MSIR.InsnBrArgCount(i, k);
  BEGIN
    Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, k)));
    IF n > 0 THEN
      Wr.PutText(wr, "(");
      FOR j := 0 TO n - 1 DO
        IF j > 0 THEN Wr.PutText(wr, ", ") END;
        NameRef(wr, MSIR.InsnBrArg(i, k, j));
      END;
      Wr.PutText(wr, ")");
    END;
  END BrTargetWithArgs;

PROCEDURE Insn(wr: Wr.T;  i: MSIR.Insn) =
  VAR
    op := MSIR.InsnOp(i);
    res := MSIR.InsnResult(i);
    nOps := MSIR.InsnOperandCount(i);
  BEGIN
    Wr.PutText(wr, "  ");
    IF res # NIL THEN
      Wr.PutText(wr, MSIR.ValueName(res));
      Wr.PutText(wr, " = ");
    END;
    Wr.PutText(wr, OpText(op));
    CASE op OF
    | MSIR.Op.Load =>
        IF MSIR.InsnUnbarriered(i) THEN Wr.PutText(wr, " unbarriered") END;
        IF MSIR.InsnOnce(i) THEN Wr.PutText(wr, " once") END;
        Wr.PutText(wr, " ");
        Type(wr, MSIR.ValueType(res));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.Store =>
        IF MSIR.InsnOnce(i) THEN Wr.PutText(wr, " once") END;
        Wr.PutText(wr, " ");
        Value(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.IAdd, MSIR.Op.ISub, MSIR.Op.IMul,
      MSIR.Op.IDiv, MSIR.Op.IMod,
      MSIR.Op.IUDiv, MSIR.Op.IUMod,
      MSIR.Op.IAddOvf, MSIR.Op.ISubOvf, MSIR.Op.IMulOvf,
      MSIR.Op.IAddOverflows, MSIR.Op.ISubOverflows, MSIR.Op.IMulOverflows,
      MSIR.Op.IAnd, MSIR.Op.IOr, MSIR.Op.IXor,
      MSIR.Op.IShl, MSIR.Op.ILShr, MSIR.Op.IAShr,
      MSIR.Op.IRotL, MSIR.Op.IRotR =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.Select =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 2));
    | MSIR.Op.FAdd, MSIR.Op.FSub, MSIR.Op.FMul, MSIR.Op.FDiv =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.FNeg,
      MSIR.Op.FPFloor, MSIR.Op.FPCeil, MSIR.Op.FPRound, MSIR.Op.FPAbs =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.ICmp =>
        Wr.PutText(wr, " ");
        Wr.PutText(wr, PredText(MSIR.InsnCmpPred(i)));
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.FCmp =>
        Wr.PutText(wr, " ");
        Wr.PutText(wr, FCmpPredText(MSIR.InsnFCmpPred(i)));
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.Br =>
        Wr.PutText(wr, " ");
        BrTargetWithArgs(wr, i, 0);
    | MSIR.Op.CondBr =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        BrTargetWithArgs(wr, i, 0);
        Wr.PutText(wr, ", ");
        BrTargetWithArgs(wr, i, 1);
        CASE MSIR.InsnUsual(i) OF
        | MSIR.Usual.Unknown =>
        | MSIR.Usual.True    => Wr.PutText(wr, ", usual true");
        | MSIR.Usual.False   => Wr.PutText(wr, ", usual false");
        END;
    | MSIR.Op.Ret =>
        IF nOps > 0 THEN
          Wr.PutText(wr, " ");
          NameRef(wr, MSIR.InsnOperand(i, 0));
        END;
    | MSIR.Op.Unreachable => (* nothing *)
    | MSIR.Op.Call =>
        Wr.PutText(wr, " ");
        Wr.PutText(wr, MSIR.ProcName(MSIR.InsnCallee(i)));
        Wr.PutText(wr, "(");
        FOR k := 0 TO nOps - 1 DO
          IF k > 0 THEN Wr.PutText(wr, ", ") END;
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        Wr.PutText(wr, ")");
        IF res # NIL THEN
          Wr.PutText(wr, " -> ");
          Type(wr, MSIR.ValueType(res));
        END;
    | MSIR.Op.Alloca =>
        Wr.PutText(wr, " ");
        Type(wr, MSIR.InsnTargetType(i));
    | MSIR.Op.AllocaDyn =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.GcLoad =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.GcDirty =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.GcLoadBlock =>
        (* gc.load_block %dst, %n, stride S, map [b0 b1 ...] *)
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, ", stride " & Fmt.Int(MSIR.InsnBlockStride(i)) & ", map [");
        VAR map := MSIR.InsnBlockMap(i); BEGIN
          FOR k := 0 TO LAST(map^) DO
            IF k > 0 THEN Wr.PutText(wr, " ") END;
            Wr.PutText(wr, Fmt.Int(map[k]));
          END;
        END;
        Wr.PutText(wr, "]");
    | MSIR.Op.GcStore =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        IF MSIR.InsnOperandCount(i) = 3 THEN
          Wr.PutText(wr, " [container: ");
          NameRef(wr, MSIR.InsnOperand(i, 2));
          Wr.PutText(wr, "]");
        END;
    | MSIR.Op.ArrayElemAddr =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        PutSlot(wr, i);
    | MSIR.Op.New, MSIR.Op.OpenArrayNew =>
        Wr.PutText(wr, " ");
        FOR k := 0 TO nOps - 1 DO
          IF k > 0 THEN Wr.PutText(wr, ", ") END;
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        CASE MSIR.InsnAllocKind(i) OF
        | MSIR.AllocKind.TracedRef, MSIR.AllocKind.TracedObj,
          MSIR.AllocKind.TracedArray => Wr.PutText(wr, ", traced");
        ELSE Wr.PutText(wr, ", untraced");
        END;
        Wr.PutText(wr, ", uid 0x" & Fmt.Unsigned(MSIR.InsnTypeUid(i)));
        Wr.PutText(wr, " -> ");
        Type(wr, MSIR.ValueType(res));
    | MSIR.Op.Method =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        IF nOps > 1 THEN
          Wr.PutText(wr, ", ");
          NameRef(wr, MSIR.InsnOperand(i, 1));
        END;
        Wr.PutText(wr, ", +" & Fmt.Int(MSIR.InsnMethodOffset(i)));
        IF MSIR.InsnSelector(i) # NIL THEN
          Wr.PutText(wr, ", ." & MSIR.InsnSelector(i));
        END;
        Wr.PutText(wr, ", uid 0x" & Fmt.Unsigned(MSIR.InsnTypeUid(i)));
        IF res # NIL THEN
          Wr.PutText(wr, " -> ");
          Type(wr, MSIR.ValueType(res));
        END;
    | MSIR.Op.Narrow, MSIR.Op.Istype =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        IF MSIR.InsnOperandCount(i) > 1 THEN
          Wr.PutText(wr, ", ");
          NameRef(wr, MSIR.InsnOperand(i, 1));
        END;
        CASE MSIR.InsnTypeTest(i) OF
        | MSIR.TypeTest.Exact   => Wr.PutText(wr, ", exact");
        | MSIR.TypeTest.Subtype => Wr.PutText(wr, ", subtype");
        | MSIR.TypeTest.Null    => Wr.PutText(wr, ", null");
        END;
        Wr.PutText(wr, ", uid 0x" & Fmt.Unsigned(MSIR.InsnTypeUid(i)));
        IF op = MSIR.Op.Narrow THEN
          Wr.PutText(wr, ", code " & Fmt.Int(MSIR.InsnCheckCode(i)));
        END;
    | MSIR.Op.Case =>
        VAR lo, hi: INTEGER;
        BEGIN
          MSIR.InsnCaseBounds(i, lo, hi);
          Wr.PutText(wr, " ");
          NameRef(wr, MSIR.InsnOperand(i, 0));
          Wr.PutText(wr, " in [" & Fmt.Int(lo) & ".." & Fmt.Int(hi)
                         & "], default " & MSIR.BlockLabel(MSIR.InsnCaseDefault(i))
                         & " {\n");
          FOR k := 0 TO MSIR.InsnCaseLabelCount(i) - 1 DO
            VAR cs := MSIR.InsnCaseLabel(i, k);
            BEGIN
              Wr.PutText(wr, "    | " & Fmt.Int(cs.lo));
              IF cs.hi # cs.lo THEN Wr.PutText(wr, ".." & Fmt.Int(cs.hi)) END;
              Wr.PutText(wr, " => " & MSIR.BlockLabel(cs.block) & "\n");
            END;
          END;
          Wr.PutText(wr, "  }");
        END;
    | MSIR.Op.Typecase =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, " {\n");
        FOR k := 0 TO MSIR.InsnTypecaseClauseCount(i) - 1 DO
          VAR cl := MSIR.InsnTypecaseClause(i, k);
          BEGIN
            Wr.PutText(wr, "    | ");
            IF cl.isElse THEN
              Wr.PutText(wr, "ELSE");
            ELSE
              Type(wr, cl.targetType);
            END;
            Wr.PutText(wr, " => ");
            Wr.PutText(wr, MSIR.BlockLabel(cl.block));
            Wr.PutText(wr, "\n");
          END;
        END;
        Wr.PutText(wr, "  }");
    | MSIR.Op.Invoke =>
        Wr.PutText(wr, " ");
        Wr.PutText(wr, MSIR.ProcName(MSIR.InsnCallee(i)));
        Wr.PutText(wr, "(");
        FOR k := 0 TO nOps - 1 DO
          IF k > 0 THEN Wr.PutText(wr, ", ") END;
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        Wr.PutText(wr, ")");
        IF res # NIL THEN
          Wr.PutText(wr, " -> ");
          Type(wr, MSIR.ValueType(res));
        END;
    | MSIR.Op.Raise =>
        Wr.PutText(wr, " ");
        IF MSIR.InsnExcDesc(i) # NIL
          THEN Wr.PutText(wr, MSIR.ExcDescName(MSIR.InsnExcDesc(i)));
          ELSE Wr.PutText(wr, "<nil>");
        END;
        FOR k := 0 TO nOps - 1 DO
          Wr.PutText(wr, ", ");
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        Wr.PutText(wr, ", line " & Fmt.Int(MSIR.InsnSrcLine(i)));
    | MSIR.Op.UnwindTo =>
        Wr.PutText(wr, " ");
        BrTargetWithArgs(wr, i, 0);
    | MSIR.Op.RetThroughEnvelope =>
        IF nOps > 0 THEN
          Wr.PutText(wr, " ");
          NameRef(wr, MSIR.InsnOperand(i, 0));
        END;
    | MSIR.Op.OpenArraySize =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.OpenArrayElemAddr =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        FOR k := 1 TO nOps - 1 DO
          Wr.PutText(wr, ", ");
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        PutSlot(wr, i);
    | MSIR.Op.SubscriptCheck, MSIR.Op.ShapeCheck =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, ", code " & Fmt.Int(MSIR.InsnCheckCode(i)));
    | MSIR.Op.Fault =>
        Wr.PutText(wr, " code " & Fmt.Int(MSIR.InsnCheckCode(i)));
    | MSIR.Op.CovCount =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", " & Fmt.Int(MSIR.InsnCheckCode(i)));
    | MSIR.Op.CovRegister =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.NilCheck =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        CASE MSIR.InsnNilNeed(i) OF
        | MSIR.NilNeed.Always =>
        | MSIR.NilNeed.Deref  => Wr.PutText(wr, ", deref");
        | MSIR.NilNeed.Access => Wr.PutText(wr, ", access");
        END;
        Wr.PutText(wr, ", code " & Fmt.Int(MSIR.InsnCheckCode(i)));
    | MSIR.Op.RangeCheck =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 2));
        IF MSIR.InsnCheckUnsigned(i) THEN Wr.PutText(wr, ", unsigned") END;
        Wr.PutText(wr, ", code " & Fmt.Int(MSIR.InsnCheckCode(i)));
    | MSIR.Op.Convert =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, " to ");
        Type(wr, MSIR.InsnTargetType(i));
    | MSIR.Op.SIToFP, MSIR.Op.FPToSI,
      MSIR.Op.FPExt,  MSIR.Op.FPTrunc,
      MSIR.Op.ZExt,   MSIR.Op.SExt, MSIR.Op.INarrow =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, " to ");
        Type(wr, MSIR.ValueType(MSIR.InsnResult(i)));
    | MSIR.Op.SetUnion, MSIR.Op.SetIntersect,
      MSIR.Op.SetDifference, MSIR.Op.SetSymDifference, MSIR.Op.SetMember =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.SetSingleton, MSIR.Op.SetRange =>
        Wr.PutText(wr, " ");
        Type(wr, MSIR.InsnTargetType(i));
        FOR k := 0 TO MSIR.InsnOperandCount(i) - 1 DO
          Wr.PutText(wr, ", ");
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
    | MSIR.Op.LandingPad =>
        IF MSIR.InsnIsCleanup(i) THEN
          Wr.PutText(wr, " cleanup");
        ELSE
          Wr.PutText(wr, " catch _ZTI6_M3Exc");
        END;
    | MSIR.Op.ExtractValue =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        Wr.PutText(wr, Fmt.Int(MSIR.InsnExtractIdx(i)));
    | MSIR.Op.Resume =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.PtrAdd =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", " & Fmt.Int(MSIR.InsnExtractIdx(i)));
    | MSIR.Op.FieldAddr =>
        (* field.addr %base, off, record|object|objdata uid.name#index *)
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", " & Fmt.Int(MSIR.InsnExtractIdx(i)) & ", "
                       & FieldInName[MSIR.InsnFieldIn(i)]
                       & " 0x" & UidText(MSIR.InsnTypeUid(i)) & ".");
        IF MSIR.InsnFieldName(i) # NIL THEN
          Wr.PutText(wr, MSIR.InsnFieldName(i));
        END;
        Wr.PutText(wr, "#" & Fmt.Int(MSIR.InsnFieldIndex(i)));
        PutSlot(wr, i);
    | MSIR.Op.PtrAddDyn =>
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
    | MSIR.Op.CallIndirect, MSIR.Op.InvokeIndirect =>
        (* ops[0]=fn, ops[1..n-1]=args *)
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, "(");
        FOR k := 1 TO nOps - 1 DO
          IF k > 1 THEN Wr.PutText(wr, ", ") END;
          Wr.PutText(wr, ParamModeText(MSIR.InsnArgMode(i, k - 1)));
          NameRef(wr, MSIR.InsnOperand(i, k));
        END;
        Wr.PutText(wr, ")");
        IF MSIR.InsnBrTarget(i, 0) # NIL THEN
          Wr.PutText(wr, " to ");
          Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, 0)));
          Wr.PutText(wr, " unwind ");
          Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, 1)));
        END;
    | MSIR.Op.AtomicFence =>
        Wr.PutText(wr, " " & OrderText[MSIR.InsnMemOrder(i)]);
    | MSIR.Op.AtomicLoad =>
        Wr.PutText(wr, " " & OrderText[MSIR.InsnMemOrder(i)]);
        AtomicBarrier(wr, i);
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
    | MSIR.Op.AtomicStore =>
        Wr.PutText(wr, " " & OrderText[MSIR.InsnMemOrder(i)]);
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        IF nOps = 3 THEN
          Wr.PutText(wr, " [container=");
          NameRef(wr, MSIR.InsnOperand(i, 2));
          Wr.PutText(wr, "]");
        END;
    | MSIR.Op.AtomicRMW =>
        Wr.PutText(wr, " " & RMWText[MSIR.InsnAtomicOp(i)]
                         & " " & OrderText[MSIR.InsnMemOrder(i)]);
        AtomicBarrier(wr, i);
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        IF nOps = 3 THEN
          Wr.PutText(wr, " [container=");
          NameRef(wr, MSIR.InsnOperand(i, 2));
          Wr.PutText(wr, "]");
        END;
    | MSIR.Op.AtomicCmpXchg =>
        Wr.PutText(wr, " " & OrderText[MSIR.InsnMemOrder(i)]
                         & " " & OrderText[MSIR.InsnMemOrder2(i)]);
        Wr.PutText(wr, " ");
        NameRef(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, ", ");
        NameRef(wr, MSIR.InsnOperand(i, 2));
        IF nOps = 4 THEN
          Wr.PutText(wr, " [container=");
          NameRef(wr, MSIR.InsnOperand(i, 3));
          Wr.PutText(wr, "]");
        END;
    ELSE (* no extra operands printed for other ops *)
    END;
    Wr.PutText(wr, "\n");
  END Insn;

PROCEDURE Block(wr: Wr.T;  b: MSIR.Block) =
  VAR n := MSIR.BlockParamCount(b);
  BEGIN
    Wr.PutText(wr, MSIR.BlockLabel(b));
    IF n > 0 THEN
      Wr.PutText(wr, "(");
      FOR j := 0 TO n - 1 DO
        IF j > 0 THEN Wr.PutText(wr, ", ") END;
        VAR v := MSIR.BlockParamValue(b, j);
        BEGIN
          Wr.PutText(wr, MSIR.ValueName(v));
          Wr.PutText(wr, ": ");
          Type(wr, MSIR.ValueType(v));
        END;
      END;
      Wr.PutText(wr, ")");
    END;
    VAR s := MSIR.BlockScope(b);
    BEGIN
      IF s # NIL AND MSIR.ScopeIndex(s) # 0 THEN
        Wr.PutText(wr, " [s" & Fmt.Int(MSIR.ScopeIndex(s)) & "]");
      END;
    END;
    Wr.PutText(wr, ":\n");
    FOR k := 0 TO MSIR.BlockInsnCount(b) - 1 DO
      Insn(wr, MSIR.BlockInsn(b, k));
    END;
  END Block;

PROCEDURE ParamModeText(m: MSIR.ParamMode): TEXT =
  BEGIN
    CASE m OF
    | MSIR.ParamMode.ByValue   => RETURN "";
    | MSIR.ParamMode.Var       => RETURN "var ";
    | MSIR.ParamMode.Readonly  => RETURN "readonly ";
    | MSIR.ParamMode.Result    => RETURN "result ";
    | MSIR.ParamMode.Copied    => RETURN "copied ";
    END;
  END ParamModeText;

(* The procedure's EH scopes other than the root, one per line:
     scope s1: except in s0, entry L; Exc -> H1, else -> H2
     scope s2: handler of s1 in s0, entry H1
     scope s3: finally in s0, entry L; finally F
     scope s4: finally code of s3 in s0, entry F *)
PROCEDURE Scopes(wr: Wr.T;  p: MSIR.Proc) =
  VAR s: MSIR.Scope;
  BEGIN
    FOR k := 1 TO MSIR.ProcScopeCount(p) - 1 DO
      s := MSIR.ProcScopeAt(p, k);
      Wr.PutText(wr, "  scope s" & Fmt.Int(k) & ": ");
      CASE MSIR.ScopeKindOf(s) OF
      | MSIR.ScopeKind.Proc        => Wr.PutText(wr, "proc");
      | MSIR.ScopeKind.Except      => Wr.PutText(wr, "except");
      | MSIR.ScopeKind.Finally     => Wr.PutText(wr, "finally");
      | MSIR.ScopeKind.Handler     => Wr.PutText(wr, "handler");
      | MSIR.ScopeKind.FinallyCode => Wr.PutText(wr, "finally code");
      END;
      IF MSIR.ScopeOwner(s) # NIL THEN
        Wr.PutText(wr, " of s" & Fmt.Int(MSIR.ScopeIndex(MSIR.ScopeOwner(s))));
      END;
      IF MSIR.ScopeParent(s) # NIL THEN
        Wr.PutText(wr, " in s" & Fmt.Int(MSIR.ScopeIndex(MSIR.ScopeParent(s))));
      END;
      Wr.PutText(wr, ", entry " & LabelOf(MSIR.ScopeEntry(s)));
      CASE MSIR.ScopeKindOf(s) OF
      | MSIR.ScopeKind.Finally =>
          Wr.PutText(wr, "; finally " & LabelOf(MSIR.ScopeFinally(s)));
          IF MSIR.ScopeIsLock(s) THEN Wr.PutText(wr, "; lock") END;
          IF MSIR.ScopeCleanup(s) # NIL THEN
            Wr.PutText(wr, "; cleanup @" & MSIR.ProcName(MSIR.ScopeCleanup(s)));
          END;
      | MSIR.ScopeKind.Except =>
          Wr.PutText(wr, ";");
          FOR h := 0 TO MSIR.ScopeHandlerCount(s) - 1 DO
            VAR hd := MSIR.ScopeHandler(s, h);
            BEGIN
              IF h > 0 THEN Wr.PutText(wr, ",") END;
              IF hd.exc = NIL
                THEN Wr.PutText(wr, " else");
                ELSE Wr.PutText(wr, " " & MSIR.ExcDescName(hd.exc));
              END;
              Wr.PutText(wr, " -> " & LabelOf(hd.entry));
            END;
          END;
      ELSE
      END;
      Wr.PutText(wr, "\n");
    END;
  END Scopes;

PROCEDURE LabelOf(b: MSIR.Block): TEXT =
  BEGIN
    IF b = NIL THEN RETURN "<nil>" END;
    RETURN MSIR.BlockLabel(b);
  END LabelOf;

PROCEDURE CcText(cc: MSIR.CallingConvention): TEXT =
  BEGIN
    CASE cc OF
    | MSIR.CallingConvention.M3     => RETURN "m3";
    | MSIR.CallingConvention.C      => RETURN "c";
    | MSIR.CallingConvention.WinAPI => RETURN "winapi";
    END;
  END CcText;

PROCEDURE LinkageText(l: MSIR.Linkage): TEXT =
  BEGIN
    CASE l OF
    | MSIR.Linkage.External => RETURN "external";
    | MSIR.Linkage.Internal => RETURN "internal";
    END;
  END LinkageText;

PROCEDURE ProcAttrs(wr: Wr.T;  p: MSIR.Proc) =
  VAR
    nRaises := MSIR.ProcRaisesCount(p);
  BEGIN
    IF MSIR.ProcChecksRaises(p) THEN
      Wr.PutText(wr, "  raises {");
      FOR i := 0 TO nRaises - 1 DO
        IF i > 0 THEN Wr.PutText(wr, ", ") END;
        Wr.PutText(wr, MSIR.ExcDescName(MSIR.ProcRaises(p, i)));
      END;
      Wr.PutText(wr, "}\n");
    END;
    IF MSIR.ProcIsNoReturn(p) THEN
      Wr.PutText(wr, "  noreturn\n");
    END;
    IF MSIR.ProcGetLinkage(p) # MSIR.Linkage.External THEN
      Wr.PutText(wr, "  linkage ");
      Wr.PutText(wr, LinkageText(MSIR.ProcGetLinkage(p)));
      Wr.PutText(wr, "\n");
    END;
    IF MSIR.ProcGetCallingConvention(p) # MSIR.CallingConvention.M3 THEN
      Wr.PutText(wr, "  cc ");
      Wr.PutText(wr, CcText(MSIR.ProcGetCallingConvention(p)));
      Wr.PutText(wr, "\n");
    END;
  END ProcAttrs;

PROCEDURE Proc(wr: Wr.T;  p: MSIR.Proc) =
  VAR n := MSIR.ProcParamCount(p);
  BEGIN
    Wr.PutText(wr, "proc ");
    Wr.PutText(wr, MSIR.ProcName(p));
    Wr.PutText(wr, "(");
    FOR i := 0 TO n - 1 DO
      IF i > 0 THEN Wr.PutText(wr, ", ") END;
      VAR v    := MSIR.ProcParam(p, i);
          mode := MSIR.ProcParamMode(p, i);
          vt   := MSIR.ValueType(v);
      BEGIN
        Wr.PutText(wr, ParamModeText(mode));
        Wr.PutText(wr, MSIR.ValueName(v));
        Wr.PutText(wr, ": ");
        (* For any mode but VALUE the param is ptr T internally; print
           the element type T, since the mode implies the indirection. *)
        IF mode # MSIR.ParamMode.ByValue
           AND MSIR.Kind(vt) = MSIR.TypeKind.Ptr THEN
          Type(wr, MSIR.EltType(vt));
        ELSE
          Type(wr, vt);
        END;
      END;
    END;
    Wr.PutText(wr, ") -> ");
    Type(wr, MSIR.ProcResultType(p));
    Wr.PutText(wr, "\n");
    ProcAttrs(wr, p);
    Scopes(wr, p);
    FOR k := 0 TO MSIR.ProcBlockCount(p) - 1 DO
      Block(wr, MSIR.ProcBlock(p, k));
    END;
    Wr.PutText(wr, "\n");
  END Proc;

(* The type table (O24), by GlobalUID:
     type 0x<uid> record <name>, <bits> bits, align <align>
       #<index> <name> @<offset> :<bits> <type> [packed] [0x<uid>]
       pad @<offset> :<bits>
     type 0x<uid> object <name>, super 0x<uid>|-, data @<offset>|@dyn
     type 0x<uid> object <name>, opaque
     type 0x<uid> array <len> x <type>, stride <bits> [packed], align <align>
     type 0x<uid> openarray rank <rank> of <type>, stride <bits> [packed]
   in bits; a field's 0x<uid> is that of a type it holds inline. *)
PROCEDURE Types(wr: Wr.T;  m: MSIR.Module) =
  VAR n := MSIR.ModuleTypeCount(m);  t: MSIR.T;  k: INTEGER;
  PROCEDURE Held(ft: MSIR.T) =
    BEGIN
      IF ft # NIL AND MSIR.TypeUID(ft) # 0
         AND MSIR.Kind(ft) IN SET OF MSIR.TypeKind {MSIR.TypeKind.Struct,
                                                    MSIR.TypeKind.FixedArray,
                                                    MSIR.TypeKind.OpenArray} THEN
        Wr.PutText(wr, " 0x" & UidText(MSIR.TypeUID(ft)));
      END;
    END Held;
  PROCEDURE Fields(READONLY f: MSIR.Field) =
    BEGIN
      IF f.name = NIL OR Text.Length(f.name) = 0 THEN
        Wr.PutText(wr, "  pad @" & Fmt.Int(f.offset) & " :"
                       & Fmt.Int(f.bitSize) & "\n");
        RETURN;
      END;
      Wr.PutText(wr, "  #" & Fmt.Int(k) & " " & f.name & " @"
                     & Fmt.Int(f.offset) & " :" & Fmt.Int(f.bitSize) & " ");
      Type(wr, f.type);
      IF f.offset MOD 8 # 0 OR f.bitSize MOD 8 # 0 THEN
        Wr.PutText(wr, " packed");
      END;
      Held(f.type);
      Wr.PutText(wr, "\n");
      INC(k);
    END Fields;
  PROCEDURE Stride(elt: MSIR.T) =
    VAR bits := MSIR.ArrayStride(t);  a: INTEGER;
    BEGIN
      IF bits = 0 THEN bits := MSIRLayout.Size(elt, a) * 8 END;
      Wr.PutText(wr, ", stride " & Fmt.Int(bits));
      IF MSIR.ArrayStride(t) # 0 THEN Wr.PutText(wr, " packed") END;
    END Stride;
  BEGIN
    FOR i := 0 TO n - 1 DO
      t := MSIR.ModuleTypeAt(m, i);
      Wr.PutText(wr, "type 0x" & UidText(MSIR.TypeUID(t)) & " ");
      CASE MSIR.Kind(t) OF
      | MSIR.TypeKind.Struct =>
          Wr.PutText(wr, "record");
          IF MSIR.StructName(t) # NIL AND Text.Length(MSIR.StructName(t)) > 0 THEN
            Wr.PutText(wr, " " & MSIR.StructName(t));
          END;
          VAR end := 0;
          BEGIN
            FOR j := 0 TO MSIR.StructFieldCount(t) - 1 DO
              WITH f = MSIR.StructField(t, j) DO
                end := MAX(end, f.offset + f.bitSize);
              END;
            END;
            Wr.PutText(wr, ", " & Fmt.Int(end) & " bits, align "
                           & Fmt.Int(MSIR.TypeAlign(t)) & "\n");
          END;
          k := 0;
          FOR j := 0 TO MSIR.StructFieldCount(t) - 1 DO
            Fields(MSIR.StructField(t, j));
          END;
      | MSIR.TypeKind.Object =>
          Wr.PutText(wr, "object " & MSIR.ObjectName(t));
          IF MSIR.ObjectSuper(t) = NIL AND MSIR.ObjectDataOffset(t) < 0 THEN
            Wr.PutText(wr, ", opaque\n");
          ELSE
            Wr.PutText(wr, ", super");
            IF MSIR.ObjectSuper(t) = NIL
              THEN Wr.PutText(wr, " -");
              ELSE Wr.PutText(wr, " 0x" & UidText(MSIR.TypeUID(MSIR.ObjectSuper(t))));
            END;
            IF MSIR.ObjectDataOffset(t) < 0
              THEN Wr.PutText(wr, ", data @dyn\n");
              ELSE Wr.PutText(wr, ", data @" & Fmt.Int(MSIR.ObjectDataOffset(t)) & "\n");
            END;
          END;
          k := 0;
          FOR j := 0 TO MSIR.ObjectFieldCount(t) - 1 DO
            Fields(MSIR.ObjectField(t, j));
          END;
      | MSIR.TypeKind.FixedArray =>
          Wr.PutText(wr, "array " & Fmt.Int(MSIR.FixedArrayLen(t)) & " x ");
          Type(wr, MSIR.FixedArrayElt(t));
          Held(MSIR.FixedArrayElt(t));
          Stride(MSIR.FixedArrayElt(t));
          Wr.PutText(wr, ", align " & Fmt.Int(MSIR.TypeAlign(t)) & "\n");
      | MSIR.TypeKind.OpenArray =>
          Wr.PutText(wr, "openarray rank " & Fmt.Int(MSIR.OpenArrayRank(t)) & " of ");
          Type(wr, MSIR.OpenArrayElt(t));
          Held(MSIR.OpenArrayElt(t));
          Stride(MSIR.OpenArrayElt(t));
          Wr.PutText(wr, "\n");
      ELSE
          Wr.PutText(wr, "?\n");
      END;
    END;
    IF n > 0 THEN Wr.PutText(wr, "\n") END;
  END Types;

PROCEDURE Module(wr: Wr.T;  m: MSIR.Module) =
  VAR
    nGlobal := MSIR.ModuleGlobalCount(m);
    nProc   := MSIR.ModuleProcCount(m);
  BEGIN
    Wr.PutText(wr, "module ");
    Wr.PutText(wr, MSIR.ModuleName(m));
    Wr.PutText(wr, "\n");
    IF MSIR.ModuleTypedMemory(m) THEN
      (* O25: the field.addrs of these types' fields promise nothing *)
      Wr.PutText(wr, "typed memory");
      FOR k := 0 TO MSIR.ModulePunnedCount(m) - 1 DO
        IF k = 0 THEN Wr.PutText(wr, ", punned ") ELSE Wr.PutText(wr, " ") END;
        Wr.PutText(wr, "0x" & UidText(MSIR.ModulePunned(m, k)));
      END;
      Wr.PutText(wr, "\n");
    END;
    Wr.PutText(wr, "\n");
    Types(wr, m);
    FOR i := 0 TO nGlobal - 1 DO
      VAR g := MSIR.ModuleGlobal(m, i);
      BEGIN
        Wr.PutText(wr, "global ");
        Wr.PutText(wr, MSIR.GlobalName(g));
        Wr.PutText(wr, " : ");
        IF MSIR.GlobalIsTraced(g) THEN
          Wr.PutText(wr, "gc_slot ");
        END;
        Type(wr, MSIR.GlobalType(g));
        Wr.PutText(wr, "\n");
      END;
    END;
    IF nGlobal > 0 THEN Wr.PutText(wr, "\n") END;
    FOR k := 0 TO nProc - 1 DO
      Proc(wr, MSIR.ModuleProc(m, k));
    END;
  END Module;

BEGIN
END MSIRPrinter.
