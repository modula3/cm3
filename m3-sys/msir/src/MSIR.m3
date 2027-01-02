(* See MSIR.i3 *)

MODULE MSIR;

IMPORT RefSeq, Fmt, Text, Target, TFloat, M3RT, TextIntTbl, TInt, TWord;

(*------------------------------------------------------------------- Types *)

REVEAL T = BRANDED "MSIR.T" REF RECORD
  kind:       TypeKind;
  bits:       INTEGER     := 0;        (* scalar widths *)
  signedOdd:  BOOLEAN     := FALSE;    (* IWide of 64 bits or fewer: signed (TIS) *)
  elt:        T           := NIL;      (* Ptr / GcRef / GcSlot / OpenArray *)
  structName: TEXT        := NIL;
  fields:     REF ARRAY OF Field := NIL;
  objSuper:         T                  := NIL;   (* Object: super; NIL if root *)
  openArrayRank:    INTEGER             := 0;    (* OpenArray *)
  arrayLen:         INTEGER              := 0;    (* FixedArray length *)
  arrayLo:          INTEGER              := 0;    (* FixedArray: the index's lower bound *)
  typeUID:          INTEGER              := 0;    (* CM3 GlobalUID fingerprint; 0 = unset *)
  align:            INTEGER              := 0;    (* M3's alignment in bits; 0 = unstated *)
  whole:            BOOLEAN              := FALSE; (* SetTypeWhole *)
  held:             REF ARRAY OF Field   := NIL;  (* SetRecordBytes *)
  dataOffset:       INTEGER              := -1;   (* Object: bits to its fields; -1 = unknown *)
  stride:           INTEGER              := 0;    (* arrays: element stride in bits; 0 = elt's size *)
  labels:           REF ARRAY OF TEXT   := NIL;  (* Enum label names, index = ordinal *)
END;

PROCEDURE NewType(k: TypeKind): T =
  VAR t := NEW(T);
  BEGIN
    t.kind := k;
    RETURN t;
  END NewType;

PROCEDURE TVoid(): T =
  BEGIN RETURN NewType(TypeKind.Void) END TVoid;

PROCEDURE TI1(): T =
  BEGIN RETURN NewType(TypeKind.I1) END TI1;

PROCEDURE TI(bits: INTEGER): T =
  VAR t := NEW(T);
  BEGIN
    CASE bits OF
    | 8  => t.kind := TypeKind.I8;
    | 16 => t.kind := TypeKind.I16;
    | 32 => t.kind := TypeKind.I32;
    | 64 => t.kind := TypeKind.I64;
    ELSE   t.kind := TypeKind.IWide;   (* arbitrary-width integer: i128, i256, etc. *)
    END;
    t.bits := bits;
    RETURN t;
  END TI;

PROCEDURE TIS(bits: INTEGER): T =
  VAR t := TI(bits);
  BEGIN
    IF t.kind = TypeKind.IWide AND bits <= 64 THEN t.signedOdd := TRUE END;
    RETURN t;
  END TIS;

PROCEDURE IsSignedInt(t: T): BOOLEAN =
  BEGIN
    RETURN t # NIL
       AND ((TypeKind.I8 <= t.kind AND t.kind <= TypeKind.I64)
            OR (t.kind = TypeKind.IWide AND t.signedOdd));
  END IsSignedInt;

PROCEDURE TWideSet(bits: INTEGER): T =
  VAR t := NEW(T);
  BEGIN
    t.kind := TypeKind.IWide;
    t.bits := bits;
    RETURN t;
  END TWideSet;

PROCEDURE TW(bits: INTEGER): T =
  VAR t := NEW(T);
  BEGIN
    CASE bits OF
    | 8  => t.kind := TypeKind.W8;
    | 16 => t.kind := TypeKind.W16;
    | 32 => t.kind := TypeKind.W32;
    | 64 => t.kind := TypeKind.W64;
    ELSE  <* ASSERT FALSE, "TW: invalid bit width" *>
    END;
    t.bits := bits;
    RETURN t;
  END TW;

PROCEDURE TF(bits: INTEGER): T =
  VAR t := NEW(T);
  BEGIN
    CASE bits OF
    | 32  => t.kind := TypeKind.F32;
    | 64  => t.kind := TypeKind.F64;
    | 128 => t.kind := TypeKind.F128;
    ELSE   <* ASSERT FALSE, "TF: invalid bit width" *>
    END;
    t.bits := bits;
    RETURN t;
  END TF;

PROCEDURE TPtr(elt: T): T =
  VAR t := NewType(TypeKind.Ptr);
  BEGIN t.elt := elt; RETURN t END TPtr;

PROCEDURE TGcRef(elt: T): T =
  VAR t := NewType(TypeKind.GcRef);
  BEGIN t.elt := elt; RETURN t END TGcRef;

PROCEDURE TGcSlot(elt: T): T =
  VAR t := NewType(TypeKind.GcSlot);
  BEGIN t.elt := elt; RETURN t END TGcSlot;

PROCEDURE TStruct(name: TEXT;  READONLY fields: ARRAY OF Field): T =
  VAR
    t := NewType(TypeKind.Struct);
    fs := NEW(REF ARRAY OF Field, NUMBER(fields));
  BEGIN
    t.structName := name;
    FOR i := FIRST(fields) TO LAST(fields) DO fs[i] := fields[i] END;
    t.fields := fs;
    RETURN t;
  END TStruct;

PROCEDURE TObject(name: TEXT;
                  super: T;
                  READONLY fields:  ARRAY OF Field): T =
  VAR
    t  := NewType(TypeKind.Object);
    fs := NEW(REF ARRAY OF Field,  NUMBER(fields));
  BEGIN
    t.structName       := name;
    t.objSuper         := super;
    FOR i := FIRST(fields)  TO LAST(fields)  DO fs[i] := fields[i]  END;
    t.fields     := fs;
    RETURN t;
  END TObject;

PROCEDURE TOpenArray(rank: INTEGER;  elt: T): T =
  VAR t := NewType(TypeKind.OpenArray);
  BEGIN
    <* ASSERT rank >= 1, "TOpenArray: rank must be >= 1" *>
    t.openArrayRank := rank;
    t.elt           := elt;
    RETURN t;
  END TOpenArray;

PROCEDURE TFixedArray(len: INTEGER;  elt: T): T =
  VAR t := NewType(TypeKind.FixedArray);
  BEGIN
    <* ASSERT len >= 0, "TFixedArray: length must be >= 0" *>
    t.arrayLen := len;
    t.elt      := elt;
    RETURN t;
  END TFixedArray;

PROCEDURE TLandingPad(): T =
  VAR t := NewType(TypeKind.Struct);
      fs := NEW(REF ARRAY OF Field, 2);
  BEGIN
    fs[0].name := "excobj"; fs[0].type := TPtr(TVoid()); fs[0].offset := 0;
    fs[1].name := "sel";    fs[1].type := TI(32);        fs[1].offset := 0;
    t.structName := "lpad_t";
    t.fields     := fs;
    RETURN t;
  END TLandingPad;

PROCEDURE Kind(t: T): TypeKind = BEGIN RETURN t.kind END Kind;

PROCEDURE IsLarge(t: T): BOOLEAN =
  BEGIN
    RETURN t # NIL
       AND (t.kind IN SET OF TypeKind {TypeKind.Struct, TypeKind.FixedArray}
            OR (t.kind = TypeKind.IWide AND t.bits > Target.Word.size));
  END IsLarge;

PROCEDURE Equal(a, b: T): BOOLEAN =
  BEGIN
    IF a = b THEN RETURN TRUE END;
    IF a = NIL OR b = NIL THEN RETURN FALSE END;
    IF a.kind # b.kind THEN
      (* I-kind and W-kind of the same bit-width lower to the same LLVM iN type.
         Treat them as equal so that mixed signed/unsigned usage of the same
         storage width (e.g. CHAR=W8 value returned from a proc declared before
         CHAR→TW8, or passed to a formal typed with TI8) does not cause spurious
         type mismatches.  The signedness is only relevant for SExt vs ZExt in
         CoerceToMSIR; at the LLVM IR level iN is iN regardless of sign. *)
      IF BitWidth(a) > 0 AND BitWidth(a) = BitWidth(b) AND
         ((a.kind >= TypeKind.I1  AND a.kind <= TypeKind.I64 AND
           b.kind >= TypeKind.W8  AND b.kind <= TypeKind.W64) OR
          (a.kind >= TypeKind.W8  AND a.kind <= TypeKind.W64 AND
           b.kind >= TypeKind.I1  AND b.kind <= TypeKind.I64)) THEN
        RETURN TRUE;
      END;
      RETURN FALSE;
    END;
    CASE a.kind OF
    | TypeKind.Ptr, TypeKind.GcRef, TypeKind.GcSlot =>
        RETURN Equal(a.elt, b.elt);
    | TypeKind.Struct =>
        (* Always compare structurally: struct names are cosmetic.
           BITS X FOR T produces a different name than T but identical layout. *)
        IF a.fields = NIL AND b.fields = NIL THEN RETURN TRUE END;
        IF a.fields = NIL OR b.fields = NIL THEN RETURN FALSE END;
        IF NUMBER(a.fields^) # NUMBER(b.fields^) THEN RETURN FALSE END;
        FOR i := 0 TO LAST(a.fields^) DO
          IF NOT Text.Equal(a.fields[i].name, b.fields[i].name) THEN
            RETURN FALSE
          END;
          IF NOT Equal(a.fields[i].type, b.fields[i].type) THEN
            RETURN FALSE
          END;
        END;
        RETURN TRUE;
    | TypeKind.Object =>
        RETURN Text.Equal(a.structName, b.structName);
    | TypeKind.OpenArray =>
        IF a.openArrayRank # b.openArrayRank THEN RETURN FALSE END;
        RETURN Equal(a.elt, b.elt);
    | TypeKind.FixedArray =>
        IF a.arrayLen # b.arrayLen THEN RETURN FALSE END;
        RETURN Equal(a.elt, b.elt);
    ELSE
        RETURN a.bits = b.bits;
    END;
  END Equal;

PROCEDURE EltType(t: T): T = BEGIN RETURN t.elt END EltType;
PROCEDURE StructName(t: T): TEXT = BEGIN RETURN t.structName END StructName;
PROCEDURE StructFieldCount(t: T): INTEGER =
  BEGIN
    IF t.fields = NIL THEN RETURN 0 END;
    RETURN NUMBER(t.fields^);
  END StructFieldCount;
PROCEDURE StructField(t: T; i: INTEGER): Field =
  BEGIN RETURN t.fields[i] END StructField;
PROCEDURE BitWidth(t: T): INTEGER =
  BEGIN
    CASE t.kind OF
    | TypeKind.I1 => RETURN 1;
    | TypeKind.I8, TypeKind.I16, TypeKind.I32, TypeKind.I64,
      TypeKind.IWide,
      TypeKind.W8, TypeKind.W16, TypeKind.W32, TypeKind.W64,
      TypeKind.F32, TypeKind.F64, TypeKind.F128,
      TypeKind.Enum => RETURN t.bits;
    ELSE RETURN -1
    END;
  END BitWidth;

PROCEDURE IsFloat(k: TypeKind): BOOLEAN =
  BEGIN
    RETURN k = TypeKind.F32 OR k = TypeKind.F64 OR k = TypeKind.F128;
  END IsFloat;

PROCEDURE TEnum(name: TEXT;  bits: INTEGER;  READONLY labels: ARRAY OF TEXT): T =
  VAR t  := NewType(TypeKind.Enum);
      ls := NEW(REF ARRAY OF TEXT, NUMBER(labels));
  BEGIN
    t.structName := name;
    t.bits       := bits;
    FOR i := FIRST(labels) TO LAST(labels) DO ls[i] := labels[i] END;
    t.labels := ls;
    RETURN t;
  END TEnum;

PROCEDURE EnumLabelCount(t: T): INTEGER =
  BEGIN
    IF t.labels = NIL THEN RETURN 0 END;
    RETURN NUMBER(t.labels^);
  END EnumLabelCount;

PROCEDURE EnumLabel(t: T;  i: INTEGER): TEXT =
  BEGIN RETURN t.labels[i] END EnumLabel;

PROCEDURE SetTypeUID(t: T; uid: INTEGER) = BEGIN t.typeUID := uid END SetTypeUID;
PROCEDURE SetTypeAlign(t: T; bits: INTEGER) = BEGIN t.align := bits END SetTypeAlign;
PROCEDURE TypeAlign(t: T): INTEGER =
  BEGIN IF t = NIL THEN RETURN 0 END; RETURN t.align END TypeAlign;
PROCEDURE SetRecordBytes(t: T;  READONLY held: ARRAY OF Field) =
  BEGIN
    <* ASSERT t.kind = TypeKind.FixedArray *>
    t.held := NEW(REF ARRAY OF Field, NUMBER(held));
    t.held^ := held;
  END SetRecordBytes;

PROCEDURE IsRecord(t: T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND (t.kind = TypeKind.Struct OR t.held # NIL);
  END IsRecord;

PROCEDURE RecordBytes(t: T): REF ARRAY OF Field =
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    RETURN t.held;
  END RecordBytes;

PROCEDURE SetTypeWhole(t: T; whole: BOOLEAN) = BEGIN t.whole := whole END SetTypeWhole;
PROCEDURE TypeWhole(t: T): BOOLEAN =
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    IF t.whole THEN RETURN TRUE END;
    CASE t.kind OF
    | TypeKind.Ptr, TypeKind.GcRef, TypeKind.GcSlot => RETURN TRUE;
    | TypeKind.FixedArray => RETURN TypeWhole(t.elt);
    | TypeKind.Struct =>
        IF t.fields = NIL THEN RETURN FALSE END;
        FOR i := 0 TO LAST(t.fields^) DO
          IF TypeWhole(t.fields[i].type) THEN RETURN TRUE END;
        END;
        RETURN FALSE;
    ELSE RETURN FALSE;
    END;
  END TypeWhole;
PROCEDURE TypeUID(t: T): INTEGER = BEGIN RETURN t.typeUID END TypeUID;

PROCEDURE ObjectName(t: T): TEXT = BEGIN RETURN t.structName END ObjectName;
PROCEDURE ObjectSuper(t: T): T = BEGIN RETURN t.objSuper END ObjectSuper;
PROCEDURE ObjectFieldCount(t: T): INTEGER =
  BEGIN
    IF t.fields = NIL THEN RETURN 0 END;
    RETURN NUMBER(t.fields^);
  END ObjectFieldCount;
PROCEDURE ObjectField(t: T;  i: INTEGER): Field =
  BEGIN RETURN t.fields[i] END ObjectField;
PROCEDURE SetObjectDataOffset(t: T;  bits: INTEGER) =
  BEGIN t.dataOffset := bits END SetObjectDataOffset;
PROCEDURE ObjectDataOffset(t: T): INTEGER = BEGIN RETURN t.dataOffset END ObjectDataOffset;
PROCEDURE SetArrayStride(t: T;  bits: INTEGER) = BEGIN t.stride := bits END SetArrayStride;
PROCEDURE ArrayStride(t: T): INTEGER = BEGIN RETURN t.stride END ArrayStride;
PROCEDURE OpenArrayRank(t: T): INTEGER = BEGIN RETURN t.openArrayRank END OpenArrayRank;
PROCEDURE OpenArrayElt(t: T): T        = BEGIN RETURN t.elt           END OpenArrayElt;
PROCEDURE FixedArrayLen(t: T): INTEGER = BEGIN RETURN t.arrayLen      END FixedArrayLen;
PROCEDURE FixedArrayElt(t: T): T       = BEGIN RETURN t.elt           END FixedArrayElt;
PROCEDURE FixedArrayLo(t: T): INTEGER  = BEGIN RETURN t.arrayLo       END FixedArrayLo;
PROCEDURE SetFixedArrayLo(t: T; lo: INTEGER) = BEGIN t.arrayLo := lo  END SetFixedArrayLo;

(*----------------------------------------------------------------- Values *)

REVEAL Value = BRANDED "MSIR.Value" REF RECORD
  type:        T          := NIL;
  name:        TEXT       := NIL;
  dope:        REF ARRAY OF Value := NIL;  (* NoteDope *)
  vKind:       ValueKind;
  intVal:      INTEGER    := 0;      (* ConstInt: tVal, if intFits *)
  tVal:        Target.Int := TInt.Zero;  (* ConstInt: the value *)
  intFits:     BOOLEAN    := TRUE;
  floatVal:    Target.Float;           (* ConstFloat *)
  proc:        Proc       := NIL;     (* Param, ConstProc *)
  paramIdx:    INTEGER    := -1;
  block:       Block      := NIL;     (* BlockParam *)
  bparamIdx:   INTEGER    := -1;
  insn:        Insn       := NIL;     (* InsnResult *)
  textUid:     INTEGER    := -1;      (* ConstTextLit *)
  textChars:   TEXT       := NIL;     (* ConstTextLit *)
  textCnt:     INTEGER    := 0;       (* ConstTextLit *)
  structOff:   INTEGER    := -1;      (* StructFieldRef: byte offset in @Mod_M3_info *)
  constFields: REF ARRAY OF Value := NIL;  (* ConstStruct *)
  note:        REFANY     := NIL;     (* ValueNote *)
END;

PROCEDURE ConstInt(t: T;  v: INTEGER): Value =
  VAR
    val := NEW(Value);
  BEGIN
    val.type   := t;
    val.vKind  := ValueKind.ConstInt;
    val.intVal := v;
    EVAL TInt.FromInt(v, val.tVal);
    val.name   := Fmt.Int(v);
    RETURN val;
  END ConstInt;

PROCEDURE ConstIntT(t: T;  READONLY v: Target.Int): Value =
  VAR
    val := NEW(Value);
  BEGIN
    val.type    := t;
    val.vKind   := ValueKind.ConstInt;
    val.tVal    := v;
    val.intFits := TInt.ToInt(v, val.intVal);
    val.name    := TInt.ToText(v);
    RETURN val;
  END ConstIntT;

PROCEDURE IntExtreme(w: [1..64];  lo, unsigned: BOOLEAN): Target.Int =
  VAR x: Target.Int;
  BEGIN
    IF unsigned THEN
      IF lo THEN RETURN TInt.Zero END;
      TWord.LeftShift(TInt.MOne, w, x);
      TWord.Not(x, x);
    ELSE
      TWord.LeftShift(TInt.MOne, w - 1, x);
      IF NOT lo THEN TWord.Not(x, x) END;
    END;
    RETURN x;
  END IntExtreme;

PROCEDURE ConstBool(v: BOOLEAN): Value =
  BEGIN
    IF v THEN RETURN ConstInt(TI1(), 1) ELSE RETURN ConstInt(TI1(), 0) END;
  END ConstBool;

PROCEDURE ConstNil(t: T): Value =
  VAR val := NEW(Value);
  BEGIN
    val.type  := t;
    val.vKind := ValueKind.ConstNil;
    val.name  := "nil";
    RETURN val;
  END ConstNil;

PROCEDURE ConstFloat(t: T;  READONLY v: Target.Float): Value =
  VAR val := NEW(Value);
      buf : ARRAY [0..63] OF CHAR;
      len : INTEGER;
  BEGIN
    val.type     := t;
    val.vKind    := ValueKind.ConstFloat;
    val.floatVal := v;
    len := TFloat.ToChars(v, buf);
    val.name := Text.FromChars(SUBARRAY(buf, 0, len));
    RETURN val;
  END ConstFloat;

PROCEDURE GetFloatVal(v: Value;  VAR f: Target.Float) =
  BEGIN
    f := v.floatVal;
  END GetFloatVal;

PROCEDURE ConstProcRef(p: Proc): Value =
  VAR val := NEW(Value);
  BEGIN
    val.type  := TPtr(TVoid());
    val.vKind := ValueKind.ConstProc;
    val.proc  := p;
    val.name  := "@" & ProcName(p);
    RETURN val;
  END ConstProcRef;

PROCEDURE GetConstProc(v: Value): Proc =
  BEGIN
    RETURN v.proc;
  END GetConstProc;

PROCEDURE ConstZero(t: T): Value =
  BEGIN
    CASE Kind(t) OF
    | TypeKind.I1                        => RETURN ConstBool(FALSE);
    | TypeKind.I8, TypeKind.I16,
      TypeKind.I32, TypeKind.I64,
      TypeKind.IWide,
      TypeKind.W8, TypeKind.W16,
      TypeKind.W32, TypeKind.W64        => RETURN ConstInt(t, 0);
    | TypeKind.Enum                      => RETURN ConstInt(t, 0);
    | TypeKind.Ptr, TypeKind.GcRef,
      TypeKind.GcSlot                   => RETURN ConstNil(t);
    | TypeKind.F32                       => RETURN ConstFloat(t, TFloat.ZeroR);
    | TypeKind.F64                       => RETURN ConstFloat(t, TFloat.ZeroL);
    | TypeKind.F128                      => RETURN ConstFloat(t, TFloat.ZeroX);
    | TypeKind.FixedArray,
      TypeKind.Struct                    => RETURN ConstNil(t);
      (* Emitter outputs "zeroinitializer" for ConstNil with aggregate types. *)
    ELSE                                   RETURN NIL;
    END;
  END ConstZero;

PROCEDURE ValueDefInsn(v: Value): Insn =
  BEGIN
    IF v = NIL THEN RETURN NIL END;
    RETURN v.insn;
  END ValueDefInsn;

PROCEDURE RetypeValue(v: Value;  t: T): Value =
  VAR w := NEW(Value);
  BEGIN
    w.type        := t;
    w.name        := v.name;
    w.vKind       := v.vKind;
    w.intVal      := v.intVal;
    w.tVal        := v.tVal;
    w.intFits     := v.intFits;
    (* floatVal intentionally omitted: RetypeValue is never called on ConstFloat values *)
    w.proc        := v.proc;
    w.paramIdx    := v.paramIdx;
    w.block       := v.block;
    w.bparamIdx   := v.bparamIdx;
    w.insn        := v.insn;
    w.textUid     := v.textUid;
    w.textChars   := v.textChars;
    w.textCnt     := v.textCnt;
    w.structOff   := v.structOff;
    w.constFields := v.constFields;
    w.dope        := v.dope;
    RETURN w;
  END RetypeValue;

PROCEDURE StructFieldRef(infoName: TEXT;  byteOffset: INTEGER;  t: T): Value =
  VAR v := NEW(Value);
  BEGIN
    v.type      := t;
    v.vKind     := ValueKind.StructFieldRef;
    v.name      := "@" & infoName;   (* base global name *)
    v.structOff := byteOffset;
    RETURN v;
  END StructFieldRef;

PROCEDURE GetStructFieldOffset(v: Value): INTEGER =
  BEGIN RETURN v.structOff END GetStructFieldOffset;

PROCEDURE ConstTextLit(uid: INTEGER;  chars: TEXT;  cnt: INTEGER): Value =
  VAR val := NEW(Value);
  BEGIN
    val.type      := TGcRef(TVoid());  (* TEXT = traced ref *)
    val.vKind     := ValueKind.ConstTextLit;
    val.textUid   := uid;
    val.textChars := chars;
    val.textCnt   := cnt;
    val.name      := "@textlit_" & Fmt.Int(uid);  (* LLVM global name for emit *)
    RETURN val;
  END ConstTextLit;

PROCEDURE GetTextLitUID  (v: Value): INTEGER = BEGIN RETURN v.textUid   END GetTextLitUID;
PROCEDURE GetTextLitChars(v: Value): TEXT    = BEGIN RETURN v.textChars  END GetTextLitChars;
PROCEDURE GetTextLitCnt  (v: Value): INTEGER = BEGIN RETURN v.textCnt   END GetTextLitCnt;

PROCEDURE ConstStruct(t: T; READONLY fields: ARRAY OF Value): Value =
  VAR val := NEW(Value);
      n   := NUMBER(fields);
  BEGIN
    val.type        := t;
    val.vKind       := ValueKind.ConstStruct;
    val.name        := "<const-struct>";
    val.constFields := NEW(REF ARRAY OF Value, n);
    FOR i := 0 TO n - 1 DO val.constFields[i] := fields[i] END;
    RETURN val;
  END ConstStruct;

PROCEDURE ConstAggArray(t: T; READONLY elts: ARRAY OF Value): Value =
  VAR val := NEW(Value);
      n   := NUMBER(elts);
  BEGIN
    val.type        := t;
    val.vKind       := ValueKind.ConstAggArray;
    val.name        := "<const-array>";
    val.constFields := NEW(REF ARRAY OF Value, n);
    FOR i := 0 TO n - 1 DO val.constFields[i] := elts[i] END;
    RETURN val;
  END ConstAggArray;

PROCEDURE GetConstStructField(v: Value; i: INTEGER): Value =
  BEGIN RETURN v.constFields[i] END GetConstStructField;

PROCEDURE GetConstStructFieldCount(v: Value): INTEGER =
  BEGIN
    IF v.constFields = NIL THEN RETURN 0 END;
    RETURN NUMBER(v.constFields^);
  END GetConstStructFieldCount;

PROCEDURE ValueType(v: Value): T = BEGIN RETURN v.type END ValueType;
PROCEDURE ValueName(v: Value): TEXT = BEGIN RETURN v.name END ValueName;

PROCEDURE GetValueKind(v: Value): ValueKind = BEGIN RETURN v.vKind END GetValueKind;
PROCEDURE GetIntVal(v: Value): INTEGER =
  BEGIN
    <* ASSERT v.intFits *>
    RETURN v.intVal;
  END GetIntVal;

PROCEDURE GetTIntVal(v: Value): Target.Int = BEGIN RETURN v.tVal END GetTIntVal;

PROCEDURE IntValFits(v: Value): BOOLEAN = BEGIN RETURN v.intFits END IntValFits;

(*------------------------------------------------------------------- Insn *)

REVEAL Insn = BRANDED "MSIR.Insn" REF RECORD
  op:        Op;
  isCopy:    BOOLEAN := FALSE;   (* Alloca: MarkCopy *)
  block:     Block := NIL;
  result:    Value := NIL;
  operands:  REF ARRAY OF Value := NIL;

  (* opcode-specific extras *)
  cmpPred:   CmpPred;
  fcmpPred:  FCmpPred;
  br0Tgt:    Block := NIL;
  br0Args:   REF ARRAY OF Value := NIL;
  br1Tgt:    Block := NIL;
  br1Args:   REF ARRAY OF Value := NIL;
  usual:     Usual := Usual.Unknown;   (* CondBr *)
  once:      BOOLEAN := FALSE;         (* Load, Store, Call: InsnOnce *)
  callee:    Proc  := NIL;
  targetType: T    := NIL;        (* Alloca, New, Narrow, Istype, Convert *)
  selector:   TEXT := NIL;        (* method: the method's name *)
  typecaseClauses: REF ARRAY OF TypecaseClause := NIL;
  caseLabels: REF ARRAY OF CaseLabel := NIL;  (* Case; br0Tgt is the default *)
  caseMin, caseMax: INTEGER := 0;           (* Case: the selector's bounds *)
  extractIdx: INTEGER := 0;       (* ExtractValue: field index *)
  isCleanup:  BOOLEAN := FALSE;   (* LandingPad: cleanup vs. catch *)
  memOrder:  MemOrder    := MemOrder.SeqCst;   (* atomic ops *)
  memOrder2: MemOrder    := MemOrder.SeqCst;   (* AtomicCmpXchg failure ordering *)
  atomicOp:  AtomicRMWOp := AtomicRMWOp.Xchg; (* AtomicRMW op code *)
  dbgType:   DbgT := NIL;         (* Alloca: the variable's debug type *)
  dbgArg:    INTEGER := 0;        (* Alloca: VALUE formal's 1-based number *)
  dbgLine:   INTEGER := 0;        (* Alloca: the variable's declaration line *)
  dbgIndirect := FALSE;           (* Alloca: holds the variable's address *)
  srcLine:   INTEGER     := 0;                 (* source line when emitted; 0 = unknown *)
  callConv:  CallingConvention := CallingConvention.M3;  (* CallIndirect: the callee's *)
  argModes:  REF ARRAY OF ParamMode := NIL;  (* CallIndirect: its args' *)
  unbarriered: BOOLEAN := FALSE;  (* Load: see BuildUnbarrieredLoad *)
  atomicBarrier := BarrierDecision.Undecided; (* AtomicLoad, AtomicRMW *)
  checkCode:   INTEGER := 0;      (* check ops: M3CG.RuntimeError code *)
  checkUnsigned: BOOLEAN := FALSE; (* range_check: unsigned compare *)
  nilNeed:   NilNeed := NilNeed.Always;  (* nil_check *)
  typeTest:    TypeTest := TypeTest.Exact; (* istype, narrow *)
  typeUid:     INTEGER := 0;                (* istype, narrow, new, method *)
  methodOff:   INTEGER := 0;                (* method: suite byte offset *)
  allocKind:   AllocKind := AllocKind.TracedRef; (* new, openarray.new *)
  blockMap:    GcMapBytes := NIL; (* GcLoadBlock: element gc map *)
  blockStride: INTEGER := 0;      (* GcLoadBlock: element stride, bytes *)
  fieldIn:   FieldIn := FieldIn.Record;     (* field.addr *)
  fieldIndex: INTEGER := 0;                  (* field.addr *)
  slotKind:  SlotKind := SlotKind.None;      (* field.addr, *.elem_addr *)
  slotUid:   INTEGER := 0;                   (* field.addr, *.elem_addr *)
  exc:       ExcDesc     := NIL;               (* Raise *)
END;

PROCEDURE InsnOp(i: Insn): Op = BEGIN RETURN i.op END InsnOp;
PROCEDURE InsnExcDesc(i: Insn): ExcDesc = BEGIN RETURN i.exc END InsnExcDesc;
PROCEDURE InsnResult(i: Insn): Value = BEGIN RETURN i.result END InsnResult;
PROCEDURE InsnOperandCount(i: Insn): INTEGER =
  BEGIN
    IF i.operands = NIL THEN RETURN 0 END;
    RETURN NUMBER(i.operands^);
  END InsnOperandCount;
PROCEDURE InsnOperand(i: Insn; k: INTEGER): Value =
  BEGIN RETURN i.operands[k] END InsnOperand;
PROCEDURE InsnCmpPred(i: Insn): CmpPred =
  BEGIN RETURN i.cmpPred END InsnCmpPred;
PROCEDURE InsnFCmpPred(i: Insn): FCmpPred =
  BEGIN RETURN i.fcmpPred END InsnFCmpPred;
PROCEDURE InsnBrTarget(i: Insn; k: INTEGER): Block =
  BEGIN
    IF k = 0 THEN RETURN i.br0Tgt ELSE RETURN i.br1Tgt END;
  END InsnBrTarget;
PROCEDURE InsnBrArgCount(i: Insn; k: INTEGER): INTEGER =
  VAR a: REF ARRAY OF Value;
  BEGIN
    IF k = 0 THEN a := i.br0Args ELSE a := i.br1Args END;
    IF a = NIL THEN RETURN 0 ELSE RETURN NUMBER(a^) END;
  END InsnBrArgCount;
PROCEDURE InsnBrArg(i: Insn; k, j: INTEGER): Value =
  BEGIN
    IF k = 0 THEN RETURN i.br0Args[j] ELSE RETURN i.br1Args[j] END;
  END InsnBrArg;
PROCEDURE InsnCallee(i: Insn): Proc = BEGIN RETURN i.callee END InsnCallee;
PROCEDURE InsnTargetType(i: Insn): T = BEGIN RETURN i.targetType END InsnTargetType;
PROCEDURE InsnSelector(i: Insn): TEXT = BEGIN RETURN i.selector END InsnSelector;
PROCEDURE InsnExtractIdx(i: Insn): INTEGER = BEGIN RETURN i.extractIdx END InsnExtractIdx;
PROCEDURE InsnIsCleanup(i: Insn): BOOLEAN = BEGIN RETURN i.isCleanup END InsnIsCleanup;

PROCEDURE MarkCopy(alloca: Value) =
  BEGIN
    IF alloca # NIL AND alloca.insn # NIL AND alloca.insn.op = Op.Alloca THEN
      alloca.insn.isCopy := TRUE;
    END;
  END MarkCopy;

PROCEDURE InsnIsCopy(i: Insn): BOOLEAN = BEGIN RETURN i.isCopy END InsnIsCopy;
PROCEDURE InsnMemOrder(i: Insn): MemOrder = BEGIN RETURN i.memOrder END InsnMemOrder;
PROCEDURE InsnMemOrder2(i: Insn): MemOrder = BEGIN RETURN i.memOrder2 END InsnMemOrder2;
PROCEDURE InsnAtomicOp(i: Insn): AtomicRMWOp = BEGIN RETURN i.atomicOp END InsnAtomicOp;
PROCEDURE InsnAtomicBarrier(i: Insn): BarrierDecision =
  BEGIN RETURN i.atomicBarrier END InsnAtomicBarrier;
PROCEDURE SetCurrentSrcLine(line: INTEGER) =
  BEGIN currentSrcLine := line END SetCurrentSrcLine;
PROCEDURE InsnSrcLine(i: Insn): INTEGER =
  BEGIN RETURN i.srcLine END InsnSrcLine;
PROCEDURE InsnUnbarriered(i: Insn): BOOLEAN =
  BEGIN RETURN i.unbarriered END InsnUnbarriered;
PROCEDURE HoldsGcRef(t: T): BOOLEAN =
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    CASE Kind(t) OF
    | TypeKind.GcRef => RETURN TRUE;
    | TypeKind.FixedArray => RETURN HoldsGcRef(FixedArrayElt(t));
    | TypeKind.Struct =>
        FOR k := 0 TO StructFieldCount(t) - 1 DO
          IF HoldsGcRef(StructField(t, k).type) THEN RETURN TRUE END;
        END;
        RETURN FALSE;
    ELSE RETURN FALSE;
    END;
  END HoldsGcRef;

PROCEDURE InsnCheckCode(i: Insn): INTEGER =
  BEGIN RETURN i.checkCode END InsnCheckCode;
PROCEDURE InsnCheckUnsigned(i: Insn): BOOLEAN =
  BEGIN RETURN i.checkUnsigned END InsnCheckUnsigned;
PROCEDURE InsnTypeTest(i: Insn): TypeTest =
  BEGIN RETURN i.typeTest END InsnTypeTest;
PROCEDURE InsnTypeUid(i: Insn): INTEGER =
  BEGIN RETURN i.typeUid END InsnTypeUid;
PROCEDURE InsnMethodOffset(i: Insn): INTEGER =
  BEGIN RETURN i.methodOff END InsnMethodOffset;

PROCEDURE BuildMethod(b: Block;  name: TEXT;  obj, holder: Value;
                      off: INTEGER;  selector: TEXT;  uid: INTEGER): Value =
  VAR i := NEW(Insn);  ops: REF ARRAY OF Value;
  BEGIN
    i.op := Op.Method;
    i.methodOff := off;  i.selector := selector;  i.typeUid := uid;
    IF holder = NIL THEN
      ops := NEW(REF ARRAY OF Value, 1);
    ELSE
      ops := NEW(REF ARRAY OF Value, 2);  ops[1] := holder;
    END;
    ops[0] := obj;
    i.operands := ops;
    i.result := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildMethod;

PROCEDURE InsnAllocKind(i: Insn): AllocKind =
  BEGIN RETURN i.allocKind END InsnAllocKind;
PROCEDURE InsnBlockMap(i: Insn): GcMapBytes =
  BEGIN RETURN i.blockMap END InsnBlockMap;
PROCEDURE InsnBlockStride(i: Insn): INTEGER =
  BEGIN RETURN i.blockStride END InsnBlockStride;
PROCEDURE InsnTypecaseClauseCount(i: Insn): INTEGER =
  BEGIN
    IF i.typecaseClauses = NIL THEN RETURN 0 END;
    RETURN NUMBER(i.typecaseClauses^);
  END InsnTypecaseClauseCount;
PROCEDURE InsnTypecaseClause(i: Insn;  k: INTEGER): TypecaseClause =
  BEGIN RETURN i.typecaseClauses[k] END InsnTypecaseClause;
PROCEDURE InsnCaseDefault(i: Insn): Block =
  BEGIN RETURN i.br0Tgt END InsnCaseDefault;
PROCEDURE InsnCaseLabelCount(i: Insn): INTEGER =
  BEGIN
    IF i.caseLabels = NIL THEN RETURN 0 END;
    RETURN NUMBER(i.caseLabels^);
  END InsnCaseLabelCount;
PROCEDURE InsnCaseLabel(i: Insn;  k: INTEGER): CaseLabel =
  BEGIN RETURN i.caseLabels[k] END InsnCaseLabel;
PROCEDURE InsnCaseBounds(i: Insn;  VAR selMin, selMax: INTEGER) =
  BEGIN selMin := i.caseMin;  selMax := i.caseMax END InsnCaseBounds;

(*------------------------------------------------------------------ Block *)

REVEAL Block = BRANDED "MSIR.Block" REF RECORD
  label:       TEXT;
  params:      REF ARRAY OF BlockParam := NIL;
  paramValues: REF ARRAY OF Value      := NIL;
  insns:       RefSeq.T;                          (* elements: Insn *)
  proc:        Proc := NIL;
  scope:       Scope := NIL;                      (* NIL: the proc's root *)
END;

PROCEDURE pctName(name: TEXT): TEXT =
  BEGIN
    IF Text.Length(name) > 0 AND Text.GetChar(name, 0) = '%' THEN
      RETURN name;
    END;
    RETURN "%" & name;
  END pctName;

PROCEDURE NewBlock(label: TEXT;
                   READONLY params: ARRAY OF BlockParam): Block =
  VAR
    b  := NEW(Block);
    n  := NUMBER(params);
    ps := NEW(REF ARRAY OF BlockParam, n);
    vs := NEW(REF ARRAY OF Value,       n);
  BEGIN
    b.label := label;
    b.insns := NEW(RefSeq.T).init();
    FOR i := 0 TO n - 1 DO
      ps[i] := params[i];
      ps[i].name := pctName(params[i].name);
      VAR v := NEW(Value);
      BEGIN
        v.type      := params[i].type;
        v.name      := ps[i].name;
        v.vKind     := ValueKind.BlockParam;
        v.block     := b;
        v.bparamIdx := i;
        vs[i] := v;
      END;
    END;
    b.params      := ps;
    b.paramValues := vs;
    RETURN b;
  END NewBlock;

PROCEDURE BlockLabel(b: Block): TEXT = BEGIN RETURN b.label END BlockLabel;
PROCEDURE BlockParamCount(b: Block): INTEGER =
  BEGIN
    IF b.params = NIL THEN RETURN 0 END;
    RETURN NUMBER(b.params^);
  END BlockParamCount;
PROCEDURE BlockParamValue(b: Block; i: INTEGER): Value =
  BEGIN RETURN b.paramValues[i] END BlockParamValue;
PROCEDURE BlockInsnCount(b: Block): INTEGER =
  BEGIN RETURN b.insns.size() END BlockInsnCount;
PROCEDURE BlockInsn(b: Block; i: INTEGER): Insn =
  BEGIN RETURN b.insns.get(i) END BlockInsn;

(*-------------------------------------------------------------- Procedure *)

REVEAL Proc = BRANDED "MSIR.Proc" REF RECORD
  name:        TEXT;
  params:      REF ARRAY OF Param := NIL;
  paramValues: REF ARRAY OF Value := NIL;
  result:      T := NIL;
  items:       RefSeq.T;                          (* elements: Block *)
  scopes:      RefSeq.T;                          (* elements: Scope; 0 = root *)
  nameCounter: INTEGER := 0;
  raises:      REF ARRAY OF ExcDesc := NIL;  (* NIL: no RAISES check *)
  noReturn:    BOOLEAN := FALSE;
  linkage:     Linkage := Linkage.External;
  cc:          CallingConvention := CallingConvention.M3;
  external:    BOOLEAN := FALSE;  (* an <*EXTERNAL*> C function *)
  resultDbg:   DbgT    := NIL;    (* an external stub's record result *)
  srcFile:     TEXT    := NIL;   (* source filename; NIL = no location *)
  srcLine:     INTEGER := 0;     (* 1-based line number; 0 = no location *)
  paramDbg:    REF ARRAY OF DbgT := NIL;  (* by-reference formals' debug types *)
  paramDbgLine: REF ARRAY OF INTEGER := NIL;  (* ... and declaration lines *)
  paramDbgVal: REF ARRAY OF DbgT := NIL;  (* captured values' debug types *)
END;

(*------------------------------------------------------------ Debug types *)

REVEAL DbgT = BRANDED "MSIR.DbgT" REF RECORD
  kind:   DbgKind;
  name:   TEXT := NIL;
  enc:    DbgEncoding := DbgEncoding.Signed;
  bits:   INTEGER := 0;
  base:   DbgT := NIL;
  labels: REF ARRAY OF TEXT := NIL;
  fields: REF ARRAY OF DbgField := NIL;
  lo, count: INTEGER := 0;
  msirT:  T := NIL;
  uid:    INTEGER := 0;
  (* for M3CG's type declarations (B52) *)
  hasBounds := FALSE;            (* a subrange: [tlo .. thi] of domain *)
  tlo, thi: Target.Int;
  domain: INTEGER := 0;          (* the UID of the subrange's base type *)
  isRef := FALSE;                (* a REF or UNTRACED REF *)
  traced := FALSE;
  brand: TEXT := NIL;
  seq := 0;                      (* DbgSeq *)
  obj: DbgObj := NIL;            (* an object type (DbgSetObject) *)
  setOf: DbgT := NIL;            (* a set type: its domain (DbgSetSetOf) *)
  openOf: DbgT := NIL;           (* an open array: its element (DbgSetOpenOf) *)
  stride := 0;                   (* a packed fixed array's element bits *)
  sig: DbgProcSig := NIL;        (* a procedure type (DbgSetProcSig) *)
END;

VAR dbgSeq := 0;

PROCEDURE DbgSeq (d: DbgT): INTEGER =
  BEGIN
    IF d.seq = 0 THEN INC (dbgSeq);  d.seq := dbgSeq END;
    RETURN d.seq;
  END DbgSeq;

PROCEDURE DbgSetSubrange (d: DbgT;  READONLY lo, hi: Target.Int;  domain: INTEGER) =
  BEGIN d.hasBounds := TRUE;  d.tlo := lo;  d.thi := hi;  d.domain := domain END DbgSetSubrange;

PROCEDURE DbgSubrange (d: DbgT;  VAR lo, hi: Target.Int;  VAR domain: INTEGER): BOOLEAN =
  BEGIN
    IF NOT d.hasBounds THEN RETURN FALSE END;
    lo := d.tlo;  hi := d.thi;  domain := d.domain;
    RETURN TRUE;
  END DbgSubrange;

PROCEDURE DbgSetProcSig (d: DbgT;  sig: DbgProcSig) =
  BEGIN d.sig := sig END DbgSetProcSig;

PROCEDURE DbgProcSigOf (d: DbgT): DbgProcSig =
  BEGIN RETURN d.sig END DbgProcSigOf;

PROCEDURE DbgSetArrayStride (d: DbgT;  bits: INTEGER) =
  BEGIN d.stride := bits END DbgSetArrayStride;

PROCEDURE DbgArrayStride (d: DbgT): INTEGER =
  BEGIN RETURN d.stride END DbgArrayStride;

PROCEDURE DbgSetOpenOf (d: DbgT;  elt: DbgT) =
  BEGIN d.openOf := elt END DbgSetOpenOf;

PROCEDURE DbgOpenOf (d: DbgT): DbgT =
  BEGIN RETURN d.openOf END DbgOpenOf;

PROCEDURE DbgSetSetOf (d: DbgT;  domain: DbgT) =
  BEGIN d.setOf := domain END DbgSetSetOf;

PROCEDURE DbgSetOf (d: DbgT): DbgT =
  BEGIN RETURN d.setOf END DbgSetOf;

PROCEDURE DbgSetRef (d: DbgT;  traced: BOOLEAN;  brand: TEXT) =
  BEGIN d.isRef := TRUE;  d.traced := traced;  d.brand := brand END DbgSetRef;

PROCEDURE DbgSetObject (d: DbgT;  o: DbgObj) = BEGIN d.obj := o END DbgSetObject;
PROCEDURE DbgObject (d: DbgT): DbgObj = BEGIN RETURN d.obj END DbgObject;

PROCEDURE DbgRef (d: DbgT;  VAR traced: BOOLEAN;  VAR brand: TEXT): BOOLEAN =
  BEGIN
    traced := d.traced;  brand := d.brand;
    RETURN d.isRef;
  END DbgRef;

PROCEDURE DbgBasic (name: TEXT;  enc: DbgEncoding;  bits: INTEGER): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Basic, name := name, enc := enc, bits := bits) END DbgBasic;

PROCEDURE DbgEnum (name: TEXT;  bits: INTEGER;  READONLY labels: ARRAY OF TEXT): DbgT =
  VAR d := NEW (DbgT, kind := DbgKind.Enum, name := name, bits := bits,
                labels := NEW (REF ARRAY OF TEXT, NUMBER (labels)));
  BEGIN d.labels^ := labels;  RETURN d END DbgEnum;

PROCEDURE DbgAlias (name: TEXT;  base: DbgT): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Alias, name := name, base := base) END DbgAlias;

PROCEDURE DbgPointer (name: TEXT;  target: DbgT): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Pointer, name := name, base := target) END DbgPointer;

PROCEDURE DbgStruct (name: TEXT;  bits: INTEGER): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Struct, name := name, bits := bits) END DbgStruct;

PROCEDURE DbgStructSetFields (d: DbgT;  READONLY fields: ARRAY OF DbgField) =
  BEGIN
    d.fields := NEW (REF ARRAY OF DbgField, NUMBER (fields));
    d.fields^ := fields;
  END DbgStructSetFields;

PROCEDURE DbgSetBase (d: DbgT;  base: DbgT) = BEGIN d.base := base END DbgSetBase;
PROCEDURE DbgSetName (d: DbgT;  name: TEXT) = BEGIN d.name := name END DbgSetName;
PROCEDURE DbgSetUID (d: DbgT;  uid: INTEGER) = BEGIN d.uid := uid END DbgSetUID;
PROCEDURE DbgUID (d: DbgT): INTEGER = BEGIN RETURN d.uid END DbgUID;

PROCEDURE DbgArray (elt: DbgT;  lo, count: INTEGER): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Array, base := elt, lo := lo, count := count) END DbgArray;

PROCEDURE DbgProc (name: TEXT): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.Proc, name := name) END DbgProc;

PROCEDURE DbgFromType (t: T): DbgT =
  BEGIN RETURN NEW (DbgT, kind := DbgKind.FromType, msirT := t) END DbgFromType;

PROCEDURE DbgKindOf (d: DbgT): DbgKind = BEGIN RETURN d.kind END DbgKindOf;
PROCEDURE DbgName (d: DbgT): TEXT = BEGIN RETURN d.name END DbgName;
PROCEDURE DbgEnc (d: DbgT): DbgEncoding = BEGIN RETURN d.enc END DbgEnc;
PROCEDURE DbgBits (d: DbgT): INTEGER = BEGIN RETURN d.bits END DbgBits;
PROCEDURE DbgBase (d: DbgT): DbgT = BEGIN RETURN d.base END DbgBase;
PROCEDURE DbgLabelCount (d: DbgT): INTEGER =
  BEGIN IF d.labels = NIL THEN RETURN 0 END;  RETURN NUMBER (d.labels^) END DbgLabelCount;
PROCEDURE DbgLabel (d: DbgT;  i: INTEGER): TEXT = BEGIN RETURN d.labels[i] END DbgLabel;
PROCEDURE DbgFieldCount (d: DbgT): INTEGER =
  BEGIN IF d.fields = NIL THEN RETURN 0 END;  RETURN NUMBER (d.fields^) END DbgFieldCount;
PROCEDURE DbgFieldAt (d: DbgT;  i: INTEGER): DbgField = BEGIN RETURN d.fields[i] END DbgFieldAt;
PROCEDURE DbgArrayLo (d: DbgT): INTEGER = BEGIN RETURN d.lo END DbgArrayLo;
PROCEDURE DbgArrayCount (d: DbgT): INTEGER = BEGIN RETURN d.count END DbgArrayCount;
PROCEDURE DbgMSIRType (d: DbgT): T = BEGIN RETURN d.msirT END DbgMSIRType;

PROCEDURE SetAllocaDbg (alloca: Value;  d: DbgT;  argNo: INTEGER := 0;
                        line: INTEGER := 0;  indirect := FALSE) =
  BEGIN
    IF alloca = NIL OR alloca.insn = NIL OR alloca.insn.op # Op.Alloca THEN RETURN END;
    alloca.insn.dbgType := d;
    alloca.insn.dbgArg := argNo;
    alloca.insn.dbgLine := line;
    alloca.insn.dbgIndirect := indirect;
  END SetAllocaDbg;

PROCEDURE AllocaDbgIndirect (i: Insn): BOOLEAN =
  BEGIN RETURN i.dbgIndirect END AllocaDbgIndirect;

PROCEDURE AllocaDbgLine (i: Insn): INTEGER = BEGIN RETURN i.dbgLine END AllocaDbgLine;

PROCEDURE AllocaDbgType (i: Insn): DbgT = BEGIN RETURN i.dbgType END AllocaDbgType;
PROCEDURE AllocaDbgArg (i: Insn): INTEGER = BEGIN RETURN i.dbgArg END AllocaDbgArg;

PROCEDURE SetParamDbgType (p: Proc;  i: INTEGER;  d: DbgT;  line: INTEGER := 0) =
  BEGIN
    IF p = NIL OR p.params = NIL OR i < 0 OR i > LAST (p.params^) THEN RETURN END;
    IF p.paramDbg = NIL THEN
      p.paramDbg := NEW (REF ARRAY OF DbgT, NUMBER (p.params^));
      p.paramDbgLine := NEW (REF ARRAY OF INTEGER, NUMBER (p.params^));
      FOR k := 0 TO LAST (p.paramDbgLine^) DO p.paramDbgLine[k] := 0 END;
    END;
    p.paramDbg[i] := d;
    p.paramDbgLine[i] := line;
  END SetParamDbgType;

PROCEDURE ParamDbgLine (p: Proc;  i: INTEGER): INTEGER =
  BEGIN
    IF p.paramDbgLine = NIL OR i < 0 OR i > LAST (p.paramDbgLine^) THEN RETURN 0 END;
    RETURN p.paramDbgLine[i];
  END ParamDbgLine;

PROCEDURE ParamDbgType (p: Proc;  i: INTEGER): DbgT =
  BEGIN
    IF p.paramDbg = NIL OR i < 0 OR i > LAST (p.paramDbg^) THEN RETURN NIL END;
    RETURN p.paramDbg[i];
  END ParamDbgType;

PROCEDURE SetParamDbgValue (p: Proc;  i: INTEGER;  d: DbgT) =
  BEGIN
    IF p = NIL OR p.params = NIL OR i < 0 OR i > LAST (p.params^) THEN RETURN END;
    IF p.paramDbgVal = NIL THEN
      p.paramDbgVal := NEW (REF ARRAY OF DbgT, NUMBER (p.params^));
    END;
    p.paramDbgVal[i] := d;
  END SetParamDbgValue;

PROCEDURE ParamDbgValue (p: Proc;  i: INTEGER): DbgT =
  BEGIN
    IF p.paramDbgVal = NIL OR i < 0 OR i > LAST (p.paramDbgVal^) THEN RETURN NIL END;
    RETURN p.paramDbgVal[i];
  END ParamDbgValue;

(*-------------------------------------------------------------- EH scopes *)

REVEAL Scope = BRANDED "MSIR.Scope" REF RECORD
  kind:     ScopeKind;
  parent:   Scope := NIL;
  owner:    Scope := NIL;
  index:    INTEGER := 0;
  entry:    Block := NIL;
  handlers: RefSeq.T := NIL;                      (* elements: REF Handler *)
  finally:  Block := NIL;
  lock:     BOOLEAN := FALSE;
  cleanup:  Proc := NIL;
  env:      Value := NIL;
  mutex:    Value := NIL;
END;

TYPE HandlerRef = REF Handler;

PROCEDURE ProcScope(p: Proc): Scope =
  BEGIN RETURN p.scopes.get(0) END ProcScope;

PROCEDURE NewScope(p: Proc;  kind: ScopeKind;  parent: Scope;
                   owner: Scope := NIL): Scope =
  VAR s := NEW(Scope, kind := kind, parent := parent, owner := owner,
               index := p.scopes.size(), handlers := NEW(RefSeq.T).init());
  BEGIN
    <* ASSERT kind # ScopeKind.Proc AND parent # NIL *>
    p.scopes.addhi(s);
    RETURN s;
  END NewScope;

PROCEDURE ProcScopeCount(p: Proc): INTEGER =
  BEGIN RETURN p.scopes.size() END ProcScopeCount;
PROCEDURE ProcMayReraise(p: Proc): BOOLEAN =
  VAR s: Scope;  n: INTEGER;
  BEGIN
    FOR k := 1 TO p.scopes.size() - 1 DO
      s := p.scopes.get(k);
      CASE s.kind OF
      | ScopeKind.Finally => RETURN TRUE;
      | ScopeKind.Except =>
          n := ScopeHandlerCount(s);
          IF n = 0 OR ScopeHandler(s, n - 1).exc # NIL THEN RETURN TRUE END;
      ELSE
      END;
    END;
    RETURN FALSE;
  END ProcMayReraise;

PROCEDURE ProcScopeAt(p: Proc;  i: INTEGER): Scope =
  BEGIN RETURN p.scopes.get(i) END ProcScopeAt;

PROCEDURE ScopeKindOf(s: Scope): ScopeKind = BEGIN RETURN s.kind END ScopeKindOf;
PROCEDURE ScopeParent(s: Scope): Scope = BEGIN RETURN s.parent END ScopeParent;
PROCEDURE ScopeOwner(s: Scope): Scope = BEGIN RETURN s.owner END ScopeOwner;
PROCEDURE ScopeIndex(s: Scope): INTEGER = BEGIN RETURN s.index END ScopeIndex;
PROCEDURE ScopeSetEntry(s: Scope;  b: Block) = BEGIN s.entry := b END ScopeSetEntry;
PROCEDURE ScopeEntry(s: Scope): Block = BEGIN RETURN s.entry END ScopeEntry;

PROCEDURE ScopeAddHandler(s: Scope;  exc: ExcDesc;  entry: Block) =
  BEGIN
    s.handlers.addhi(NEW(HandlerRef, exc := exc, entry := entry));
  END ScopeAddHandler;
PROCEDURE ScopeHandlerCount(s: Scope): INTEGER =
  BEGIN RETURN s.handlers.size() END ScopeHandlerCount;
PROCEDURE ScopeHandler(s: Scope;  i: INTEGER): Handler =
  BEGIN RETURN NARROW(s.handlers.get(i), HandlerRef)^ END ScopeHandler;

PROCEDURE ScopeSetFinally(s: Scope;  entry: Block) =
  BEGIN s.finally := entry END ScopeSetFinally;
PROCEDURE ScopeFinally(s: Scope): Block = BEGIN RETURN s.finally END ScopeFinally;

PROCEDURE ScopeSetLock(s: Scope) = BEGIN s.lock := TRUE END ScopeSetLock;
PROCEDURE ScopeIsLock(s: Scope): BOOLEAN = BEGIN RETURN s.lock END ScopeIsLock;
PROCEDURE ScopeSetCleanup(s: Scope;  q: Proc;  env: Value) =
  BEGIN s.cleanup := q;  s.env := env END ScopeSetCleanup;
PROCEDURE ScopeCleanup(s: Scope): Proc = BEGIN RETURN s.cleanup END ScopeCleanup;
PROCEDURE ScopeCleanupEnv(s: Scope): Value = BEGIN RETURN s.env END ScopeCleanupEnv;
PROCEDURE ScopeSetMutex(s: Scope;  mu: Value) = BEGIN s.mutex := mu END ScopeSetMutex;
PROCEDURE ScopeMutex(s: Scope): Value = BEGIN RETURN s.mutex END ScopeMutex;

PROCEDURE ScopeIsAncestor(a, s: Scope): BOOLEAN =
  BEGIN
    WHILE s # NIL DO
      IF s = a THEN RETURN TRUE END;
      s := s.parent;
    END;
    RETURN FALSE;
  END ScopeIsAncestor;

PROCEDURE BlockScope(b: Block): Scope =
  BEGIN
    IF b.scope = NIL AND b.proc # NIL THEN RETURN ProcScope(b.proc) END;
    RETURN b.scope;
  END BlockScope;
PROCEDURE BlockSetScope(b: Block;  s: Scope) = BEGIN b.scope := s END BlockSetScope;

PROCEDURE NewProc(name: TEXT;
                  READONLY params: ARRAY OF Param;
                  result: T): Proc =
  VAR
    p  := NEW(Proc);
    n  := NUMBER(params);
    ps := NEW(REF ARRAY OF Param, n);
    vs := NEW(REF ARRAY OF Value, n);
  BEGIN
    p.name   := name;
    p.result := result;
    p.items  := NEW(RefSeq.T).init();
    p.scopes := NEW(RefSeq.T).init();
    p.scopes.addhi(NEW(Scope, kind := ScopeKind.Proc, index := 0,
                       handlers := NEW(RefSeq.T).init()));
    FOR i := 0 TO n - 1 DO
      ps[i] := params[i];
      VAR v := NEW(Value);
      BEGIN
        v.type     := params[i].type;
        v.name     := params[i].name;
        v.vKind    := ValueKind.Param;
        v.proc     := p;
        v.paramIdx := i;
        vs[i] := v;
      END;
    END;
    p.params      := ps;
    p.paramValues := vs;
    RETURN p;
  END NewProc;

PROCEDURE ProcSetParams(p: Proc;  READONLY params: ARRAY OF Param) =
(* Replace p's parameter list (and rebuild its param Values).  Used when a
   bodyless forward stub — created by a call site that knew only the source
   formals — is reused as the real definition, which also has lambda-lifted
   capture params: the stub's narrower param list must be widened to match. *)
  VAR
    n  := NUMBER(params);
    ps := NEW(REF ARRAY OF Param, n);
    vs := NEW(REF ARRAY OF Value, n);
  BEGIN
    FOR i := 0 TO n - 1 DO
      ps[i] := params[i];
      VAR v := NEW(Value);
      BEGIN
        v.type     := params[i].type;
        v.name     := params[i].name;
        v.vKind    := ValueKind.Param;
        v.proc     := p;
        v.paramIdx := i;
        vs[i] := v;
      END;
    END;
    p.params      := ps;
    p.paramValues := vs;
  END ProcSetParams;

PROCEDURE ProcName(p: Proc): TEXT = BEGIN RETURN p.name END ProcName;
PROCEDURE ProcParamCount(p: Proc): INTEGER =
  BEGIN
    IF p.params = NIL THEN RETURN 0 END;
    RETURN NUMBER(p.params^);
  END ProcParamCount;
PROCEDURE ProcParam    (p: Proc; i: INTEGER): Value    = BEGIN RETURN p.paramValues[i]       END ProcParam;
PROCEDURE ProcParamName(p: Proc; i: INTEGER): TEXT     = BEGIN RETURN p.params[i].name        END ProcParamName;
PROCEDURE ProcParamMode(p: Proc; i: INTEGER): ParamMode =
  BEGIN RETURN p.params[i].mode END ProcParamMode;
PROCEDURE ProcResultType(p: Proc): T = BEGIN RETURN p.result END ProcResultType;
PROCEDURE ProcEntry(p: Proc): Block =
  BEGIN
    <* ASSERT p.items.size() > 0, "ProcEntry: no blocks" *>
    RETURN p.items.get(0);
  END ProcEntry;
PROCEDURE ProcBlockCount(p: Proc): INTEGER =
  BEGIN RETURN p.items.size() END ProcBlockCount;
PROCEDURE ProcBlock(p: Proc; i: INTEGER): Block =
  BEGIN RETURN p.items.get(i) END ProcBlock;
PROCEDURE ProcAddBlock(p: Proc; b: Block) =
  BEGIN
    b.proc := p;
    p.items.addhi(b);
  END ProcAddBlock;
PROCEDURE ProcSetRaises(p: Proc;  READONLY excs: ARRAY OF ExcDesc) =
  VAR n := NUMBER(excs);  rs := NEW(REF ARRAY OF ExcDesc, n);
  BEGIN
    FOR i := 0 TO n - 1 DO rs[i] := excs[i] END;
    p.raises := rs;
  END ProcSetRaises;

PROCEDURE ProcChecksRaises(p: Proc): BOOLEAN =
  BEGIN RETURN p.raises # NIL END ProcChecksRaises;

PROCEDURE ProcRaisesCount(p: Proc): INTEGER =
  BEGIN
    IF p.raises = NIL THEN RETURN 0 END;
    RETURN NUMBER(p.raises^);
  END ProcRaisesCount;

PROCEDURE ProcRaises(p: Proc;  i: INTEGER): ExcDesc =
  BEGIN RETURN p.raises[i] END ProcRaises;

PROCEDURE ProcSetNoReturn(p: Proc;  v: BOOLEAN) =
  BEGIN p.noReturn := v END ProcSetNoReturn;
PROCEDURE ProcIsNoReturn(p: Proc): BOOLEAN =
  BEGIN RETURN p.noReturn END ProcIsNoReturn;

PROCEDURE ProcSetLinkage(p: Proc;  l: Linkage) =
  BEGIN p.linkage := l END ProcSetLinkage;
PROCEDURE ProcGetLinkage(p: Proc): Linkage =
  BEGIN RETURN p.linkage END ProcGetLinkage;

PROCEDURE ProcSetCallingConvention(p: Proc;  cc: CallingConvention) =
  BEGIN p.cc := cc END ProcSetCallingConvention;
PROCEDURE ProcGetCallingConvention(p: Proc): CallingConvention =
  BEGIN RETURN p.cc END ProcGetCallingConvention;

PROCEDURE ProcSetExternal(p: Proc;  v: BOOLEAN) =
  BEGIN p.external := v END ProcSetExternal;
PROCEDURE ProcIsExternal(p: Proc): BOOLEAN =
  BEGIN RETURN p.external END ProcIsExternal;
PROCEDURE ProcSetResultDbg(p: Proc;  d: DbgT) =
  BEGIN p.resultDbg := d END ProcSetResultDbg;
PROCEDURE ProcResultDbg(p: Proc): DbgT =
  BEGIN RETURN p.resultDbg END ProcResultDbg;

PROCEDURE ProcSetSrcLoc(p: Proc;  file: TEXT;  line: INTEGER) =
  BEGIN p.srcFile := file; p.srcLine := line END ProcSetSrcLoc;
PROCEDURE ProcSrcFile(p: Proc): TEXT =
  BEGIN RETURN p.srcFile END ProcSrcFile;
PROCEDURE ProcSrcLine(p: Proc): INTEGER =
  BEGIN RETURN p.srcLine END ProcSrcLine;


(*--------------------------------------------------------------- Module *)

REVEAL Module = BRANDED "MSIR.Module" REF RECORD
  name:        TEXT;
  isInterface: BOOLEAN := FALSE;
  typedMemory: BOOLEAN := FALSE;                   (* O25 *)
  punned:      REF ARRAY OF INTEGER := NIL;        (* sorted GlobalUIDs *)
  nPunned:     INTEGER := 0;
  types:       REF ARRAY OF T := NIL;              (* by increasing TypeUID *)
  nTypes:      INTEGER := 0;
  triple:      TEXT := NIL;
  datalayout:  TEXT := NIL;
  srcFile:     TEXT := NIL;  (* source file, for RT0.ModuleInfo.file *)
  incomplete:  TEXT := NIL;  (* see ModuleSetIncomplete *)
  procs:      RefSeq.T;                            (* elements: Proc *)
  globals:    RefSeq.T;                            (* elements: Global *)
  globalInits: RefSeq.T;                           (* elements: GlobalInit —
     compile-time-constant initial values for embedded user globals, applied by
     an early global constructor (see MSIRToLLVM); needed because @Mod_M3_info's
     user region is a zero blob and some globals (e.g. RTType's InfoMap tables)
     are used before any module body runs. *)
  excDescs:      RefSeq.T;                         (* elements: ExcDesc *)
  importBinders: RefSeq.T;                         (* elements: TEXT binder names *)
  exports: RefSeq.T;                               (* elements: TEXT interface names *)
  typeDescs:     RefSeq.T;                         (* elements: TypeDesc *)
  retainedDbg:   RefSeq.T;                         (* elements: DbgT *)
  typeRels:      RefSeq.T;                         (* elements: TypeRel *)
  dbgGlobals:    RefSeq.T;                         (* elements: DbgGlobal *)
  textLiterals:  RefSeq.T;                         (* elements: TextLit *)
  textLitIndex:  TextIntTbl.T;                     (* LitKey -> uid *)
  constArrays:   RefSeq.T;                         (* elements: ConstArray *)
  nextGlobalOff: INTEGER := 0;  (* byte offset for next embedded user global *)
  gcFlags: INTEGER := 3;  (* see SetModuleGcFlags *)
  moduleGcMap: GcMapBytes := NIL;  (* front-end TipeMap bytes for RT0.ModuleInfo
     gc_map/var_map — full Type.GenMap descent over the module's traced globals
     (aggregates included, indirect globals via PushPtr/Return), replacing the
     emitter's naive one-Ref-per-scalar scan which missed standalone (indirect)
     globals entirely (Text.fromCharCache: moved TEXT never updated → stale). *)
  (* The runtime procedures, bound by MSIREmit from RunTyme; NIL = not used
     by the module (both lowerings refuse an unbound one it needs). *)
  rtHooks            : ARRAY RtHook OF Proc;  (* NIL until bound *)
  typeLinks    : REF ARRAY OF TypeLink    := NIL;
  nTypeLinks   : INTEGER                  := 0;
  revelations  : REF ARRAY OF Revelation := NIL;
  nRevelations : INTEGER                  := 0;
END;


REVEAL Global = BRANDED "MSIR.Global" REF RECORD
  name:         TEXT;
  type:         T;
  isTraced:     BOOLEAN;
  isExternal:   BOOLEAN  := FALSE;
  byteOffset:   INTEGER  := -1;   (* -1 = standalone global; >=0 = offset in @Mod_M3_info *)
  refValue:     Value    := NIL;
  backingBytes: INTEGER  := 0;    (* >0: emit as [N x i8] zeroinitializer backing storage *)
  isWeak:       BOOLEAN  := FALSE; (* TRUE => emit weak linkage: an interface-
                                      exported var re-defined by its same-name
                                      implementation module, so the interface
                                      unit's strong def wins at link.  Module-
                                      private globals stay strong (FALSE). *)
  isPrivate:    BOOLEAN  := FALSE; (* TRUE => internal linkage: compiler-
                                      generated per-unit data. *)
END;

PROCEDURE NewGlobal(name: TEXT;  type: T;  isTraced: BOOLEAN;
                    isExternal: BOOLEAN := FALSE): Global =
  VAR
    g := NEW(Global);
    v := NEW(Value);
  BEGIN
    g.name       := name;
    g.type       := type;
    g.isTraced   := isTraced;
    g.isExternal := isExternal;
    v.name       := name;
    v.vKind      := ValueKind.GlobalRef;
    IF isTraced THEN
      v.type := TGcSlot(type);
    ELSE
      v.type := TPtr(type);
    END;
    g.refValue := v;
    RETURN g;
  END NewGlobal;

PROCEDURE GlobalName       (g: Global): TEXT    = BEGIN RETURN g.name       END GlobalName;
PROCEDURE GlobalType       (g: Global): T       = BEGIN RETURN g.type       END GlobalType;
PROCEDURE GlobalSetWeak    (g: Global) = BEGIN g.isWeak := TRUE END GlobalSetWeak;
PROCEDURE GlobalIsWeak     (g: Global): BOOLEAN = BEGIN RETURN g.isWeak     END GlobalIsWeak;
PROCEDURE GlobalSetPrivate (g: Global) = BEGIN g.isPrivate := TRUE END GlobalSetPrivate;
PROCEDURE GlobalIsPrivate  (g: Global): BOOLEAN = BEGIN RETURN g.isPrivate END GlobalIsPrivate;
PROCEDURE GlobalIsTraced   (g: Global): BOOLEAN = BEGIN RETURN g.isTraced   END GlobalIsTraced;
PROCEDURE GlobalIsExternal    (g: Global): BOOLEAN = BEGIN RETURN g.isExternal    END GlobalIsExternal;
PROCEDURE GlobalByteOffset    (g: Global): INTEGER = BEGIN RETURN g.byteOffset END GlobalByteOffset;
PROCEDURE GlobalSetStructField(g: Global;  byteOff: INTEGER;  ref: Value) =
  BEGIN g.byteOffset := byteOff; g.refValue := ref END GlobalSetStructField;
PROCEDURE GlobalValue(g: Global): Value         = BEGIN RETURN g.refValue       END GlobalValue;
PROCEDURE GlobalSetBackingBytes(g: Global; n: INTEGER) = BEGIN g.backingBytes := n END GlobalSetBackingBytes;
PROCEDURE GlobalBackingBytes   (g: Global): INTEGER    = BEGIN RETURN g.backingBytes END GlobalBackingBytes;
PROCEDURE GlobalAddrValue      (g: Global): Value =
  (* Return a ptr-typed Value whose LLVM lowering is @GlobalName.  Uses the
     StructFieldRef kind with byteOffset=0, which MSIRToLLVM lowers as
     getelementptr i8, ptr @Name, i64 0 — equivalent to @Name as a ptr. *)
  VAR v := NEW(Value);
  BEGIN
    v.type      := TPtr(TVoid());
    v.vKind     := ValueKind.StructFieldRef;
    v.name      := "@" & g.name;   (* the info-global name: "@Name" *)
    v.structOff := 0;
    RETURN v;
  END GlobalAddrValue;

PROCEDURE ModuleAddGlobal(m: Module;  g: Global) =
  BEGIN
    FOR i := 0 TO m.globals.size() - 1 DO
      IF m.globals.get(i) = g THEN RETURN END;
    END;
    m.globals.addhi(g)
  END ModuleAddGlobal;

TYPE GlobalInitRec = BRANDED "MSIR.GlobalInit" REF RECORD
  byteOff : INTEGER;
  val     : Value;
END;

(* One entry per object method that has a proc default (own methods AND
   overrides of inherited methods).  The emitted linkProc stores `proc` into
   the object's defaultMethods vtable at byte offset `declBase + offBytes`,
   where declBase is the DECLARING type's method-region base — a
   compile-time constant when known, else loaded at runtime from the
   declaring type's typecell OTC_methodOffset (declUID). *)
TYPE MethodInitRec = BRANDED "MSIR.MethodInit" REF RECORD
  proc          : TEXT;
  offBytes      : INTEGER;   (* method.offset within its declaring type, bytes *)
  declBaseKnown : BOOLEAN;
  declBase      : INTEGER;   (* declaring type method base (bytes), if known *)
  declUID       : INTEGER;   (* declaring type UID (runtime methodOffset load) *)
END;

PROCEDURE AddTypeDescMethodInit(d: TypeDesc;  proc: TEXT;  offBytes: INTEGER;
                                declBaseKnown: BOOLEAN;  declBase: INTEGER;
                                declUID: INTEGER) =
  BEGIN
    IF d.methodInits = NIL THEN d.methodInits := NEW(RefSeq.T).init() END;
    d.methodInits.addhi(NEW(MethodInitRec, proc := proc, offBytes := offBytes,
                            declBaseKnown := declBaseKnown, declBase := declBase,
                            declUID := declUID));
  END AddTypeDescMethodInit;

PROCEDURE TypeDescMethodInitCount(d: TypeDesc): INTEGER =
  BEGIN IF d.methodInits = NIL THEN RETURN 0 END; RETURN d.methodInits.size() END
  TypeDescMethodInitCount;

PROCEDURE TypeDescMethodInitProc(d: TypeDesc; i: INTEGER): TEXT =
  BEGIN RETURN NARROW(d.methodInits.get(i), MethodInitRec).proc END
  TypeDescMethodInitProc;

PROCEDURE TypeDescMethodInitOff(d: TypeDesc; i: INTEGER): INTEGER =
  BEGIN RETURN NARROW(d.methodInits.get(i), MethodInitRec).offBytes END
  TypeDescMethodInitOff;

PROCEDURE TypeDescMethodInitBaseKnown(d: TypeDesc; i: INTEGER): BOOLEAN =
  BEGIN RETURN NARROW(d.methodInits.get(i), MethodInitRec).declBaseKnown END
  TypeDescMethodInitBaseKnown;

PROCEDURE TypeDescMethodInitBase(d: TypeDesc; i: INTEGER): INTEGER =
  BEGIN RETURN NARROW(d.methodInits.get(i), MethodInitRec).declBase END
  TypeDescMethodInitBase;

PROCEDURE TypeDescMethodInitDeclUID(d: TypeDesc; i: INTEGER): INTEGER =
  BEGIN RETURN NARROW(d.methodInits.get(i), MethodInitRec).declUID END
  TypeDescMethodInitDeclUID;

PROCEDURE SetTypeDescUseLinkProc(d: TypeDesc; b: BOOLEAN) =
  BEGIN d.useLinkProc := b END SetTypeDescUseLinkProc;

PROCEDURE TypeDescUseLinkProc(d: TypeDesc): BOOLEAN =
  BEGIN RETURN d.useLinkProc END TypeDescUseLinkProc;

PROCEDURE ModuleAddGlobalInit(m: Module;  byteOff: INTEGER;  val: Value) =
  BEGIN
    FOR i := 0 TO m.globalInits.size() - 1 DO
      IF NARROW(m.globalInits.get(i), GlobalInitRec).byteOff = byteOff THEN
        RETURN  (* already recorded at this offset *)
      END;
    END;
    m.globalInits.addhi(NEW(GlobalInitRec, byteOff := byteOff, val := val));
  END ModuleAddGlobalInit;

PROCEDURE ModuleGlobalInitCount(m: Module): INTEGER =
  BEGIN RETURN m.globalInits.size() END ModuleGlobalInitCount;

PROCEDURE ModuleGlobalInitOffset(m: Module;  i: INTEGER): INTEGER =
  BEGIN RETURN NARROW(m.globalInits.get(i), GlobalInitRec).byteOff END
  ModuleGlobalInitOffset;

PROCEDURE ModuleGlobalInitValue(m: Module;  i: INTEGER): Value =
  BEGIN RETURN NARROW(m.globalInits.get(i), GlobalInitRec).val END
  ModuleGlobalInitValue;
PROCEDURE ModuleGlobalCount(m: Module): INTEGER =
  BEGIN RETURN m.globals.size() END ModuleGlobalCount;
PROCEDURE ModuleGlobal(m: Module;  i: INTEGER): Global =
  BEGIN RETURN m.globals.get(i) END ModuleGlobal;

(*---------------------------------------------- ConstArray *)

REVEAL ConstArray = BRANDED "MSIR.ConstArray" REF RECORD
  name:    TEXT;
  eltType: T;
  elts:    REF ARRAY OF Value;
  ptrVal:  Value;
  writable := FALSE;
END;

PROCEDURE NewConstArray(name: TEXT; eltType: T;
                        READONLY elts: ARRAY OF Value): ConstArray =
  VAR ca := NEW(ConstArray);  v := NEW(Value);  n := NUMBER(elts);
  BEGIN
    ca.name    := name;
    ca.eltType := eltType;
    ca.elts    := NEW(REF ARRAY OF Value, n);
    ca.elts^   := elts;
    v.type     := TPtr(TFixedArray(n, eltType));
    v.vKind    := ValueKind.InsnResult;
    v.name     := "@" & name;
    ca.ptrVal  := v;
    RETURN ca;
  END NewConstArray;

PROCEDURE ConstArrayName    (ca: ConstArray): TEXT    = BEGIN RETURN ca.name    END ConstArrayName;
PROCEDURE ConstArrayEltType (ca: ConstArray): T       = BEGIN RETURN ca.eltType END ConstArrayEltType;
PROCEDURE ConstArrayEltCount(ca: ConstArray): INTEGER =
  BEGIN RETURN NUMBER(ca.elts^) END ConstArrayEltCount;
PROCEDURE ConstArrayElt (ca: ConstArray; i: INTEGER): Value =
  BEGIN RETURN ca.elts^[i] END ConstArrayElt;
PROCEDURE ConstArrayValue(ca: ConstArray): Value = BEGIN RETURN ca.ptrVal END ConstArrayValue;
PROCEDURE ConstArraySetWritable(ca: ConstArray) = BEGIN ca.writable := TRUE END ConstArraySetWritable;
PROCEDURE ConstArrayIsWritable(ca: ConstArray): BOOLEAN = BEGIN RETURN ca.writable END ConstArrayIsWritable;

PROCEDURE ModuleAddConstArray(m: Module; ca: ConstArray) =
  BEGIN m.constArrays.addhi(ca) END ModuleAddConstArray;
PROCEDURE ModuleConstArrayCount(m: Module): INTEGER =
  BEGIN RETURN m.constArrays.size() END ModuleConstArrayCount;
PROCEDURE ModuleConstArray(m: Module; i: INTEGER): ConstArray =
  BEGIN RETURN m.constArrays.get(i) END ModuleConstArray;

PROCEDURE ModuleNoteGlobal(m: Module;  endByteOff: INTEGER) =
(* Record that a user global extends to endByteOff (= byteOffset + byteSize) in
   the module struct, growing the struct to contain it.  Used when globals are
   placed at the front-end's canonical Variable offset (so cross-module
   importers, which read at that offset, agree) rather than MSIR's dense
   ModuleAllocGlobal packing. *)
  BEGIN
    IF endByteOff > m.nextGlobalOff THEN m.nextGlobalOff := endByteOff END;
  END ModuleNoteGlobal;

PROCEDURE ModuleSetIncomplete(m: Module;  reason: TEXT) =
  BEGIN
    IF m.incomplete = NIL THEN m.incomplete := reason END;
  END ModuleSetIncomplete;

PROCEDURE ModuleIncomplete(m: Module): TEXT =
  BEGIN
    RETURN m.incomplete;
  END ModuleIncomplete;

PROCEDURE ModuleGlobalStructSize(m: Module): INTEGER =
  BEGIN
    IF m.nextGlobalOff = 0 THEN
      RETURN M3RT.MI_SIZE DIV Target.Char.size;
    END;
    RETURN m.nextGlobalOff;
  END ModuleGlobalStructSize;

(*---------------------------------------------- exception descriptors *)

REVEAL ExcDesc = BRANDED "MSIR.ExcDesc" REF RECORD
  name    : TEXT;
  uid     : INTEGER;
  display : TEXT := NIL;  (* human-readable qualified name, e.g. "Main.a" *)
  ptrVal  : Value := NIL;  (* cached ptr value *)
  argType : T := NIL;      (* the argument's type; NIL if none *)
  argByRef: BOOLEAN := FALSE;
  boxCell:  Value := NIL;     (* by reference: the box's typecell (D35) *)
  boxLinked: BOOLEAN := FALSE; (* boxCell is a type link to the typecell *)
  implicit: BOOLEAN := FALSE; (* declared <*IMPLICIT*> *)
END;

PROCEDURE NewExcDesc(name: TEXT;  uid: INTEGER;  display: TEXT := NIL;
                     argType: T := NIL;  argByRef := FALSE;
                     implicit := FALSE): ExcDesc =
  VAR d := NEW(ExcDesc);  v := NEW(Value);
  BEGIN
    d.implicit := implicit;
    d.argType := argType;
    d.argByRef := argByRef;
    d.name    := name;
    d.uid     := uid;
    d.display := display;
    (* Use a bare InsnResult-style value with the full @symbol name so
       LLOpVal emits it as-is without going through LLGlobalSym. *)
    v.type  := TPtr(TVoid());
    v.name  := "@" & name;
    v.vKind := ValueKind.InsnResult;
    d.ptrVal := v;
    RETURN d;
  END NewExcDesc;

PROCEDURE ExcDescName (d: ExcDesc): TEXT    = BEGIN RETURN d.name   END ExcDescName;
PROCEDURE ExcDescUID  (d: ExcDesc): INTEGER = BEGIN RETURN d.uid    END ExcDescUID;
PROCEDURE ExcDescDisplay (d: ExcDesc): TEXT = BEGIN RETURN d.display END ExcDescDisplay;
PROCEDURE ExcDescImplicit (d: ExcDesc): BOOLEAN = BEGIN RETURN d.implicit END ExcDescImplicit;
PROCEDURE ExcDescValue(d: ExcDesc): Value   = BEGIN RETURN d.ptrVal END ExcDescValue;
PROCEDURE ExcDescArgType(d: ExcDesc): T     = BEGIN RETURN d.argType END ExcDescArgType;
PROCEDURE ExcDescArgByRef(d: ExcDesc): BOOLEAN = BEGIN RETURN d.argByRef END ExcDescArgByRef;
PROCEDURE SetExcDescBoxCell(d: ExcDesc;  cell: Value;  linked: BOOLEAN) =
  BEGIN d.boxCell := cell;  d.boxLinked := linked END SetExcDescBoxCell;
PROCEDURE ExcDescBoxCell(d: ExcDesc): Value =
  BEGIN RETURN d.boxCell END ExcDescBoxCell;
PROCEDURE ExcDescBoxLinked(d: ExcDesc): BOOLEAN =
  BEGIN RETURN d.boxLinked END ExcDescBoxLinked;
PROCEDURE SetExcDescArg(d: ExcDesc;  argType: T;  argByRef: BOOLEAN) =
  BEGIN
    d.argType := argType;
    d.argByRef := argByRef;
  END SetExcDescArg;

PROCEDURE ModuleAddExcDesc  (m: Module;  d: ExcDesc) = BEGIN m.excDescs.addhi(d) END ModuleAddExcDesc;
PROCEDURE ModuleExcDescCount(m: Module): INTEGER     = BEGIN RETURN m.excDescs.size() END ModuleExcDescCount;
PROCEDURE ModuleExcDesc     (m: Module;  i: INTEGER): ExcDesc =
  BEGIN RETURN m.excDescs.get(i) END ModuleExcDesc;

(*---------------------------------------------- type descriptors *)

REVEAL TypeDesc = BRANDED "MSIR.TypeDesc" REF RECORD
  name          : TEXT;
  userName      : TEXT := NIL;  (* user-visible name for TC_name *)
  initProcName  : TEXT := NIL;  (* OBJ: field-default init proc LLVM symbol *)
  uid           : INTEGER;
  fp            : ARRAY [0..7] OF [0..255];  (* Fingerprint.T bytes, in memory order *)
  isTraced      : BOOLEAN;
  kind          : INTEGER;  (* ORD(RT0.TypeKind) *)
  dataSize      : INTEGER;  (* bytes *)
  dataAlignment : INTEGER;  (* bytes *)
  parentUID     : INTEGER;  (* OBJ: parent fingerprint *)
  methods       : REF ARRAY OF TEXT;  (* OBJ: vtable function names *)
  methodBytes   : INTEGER;  (* OBJ: vtable byte size; -1 = derive from methods *)
  useLinkProc   : BOOLEAN  := FALSE;  (* OBJ: emit defaultMethods=NIL + a
                                         linkProc from methodInits (handles overrides of
                                         inherited methods; RTLinker copies parent first) *)
  methodInits   : RefSeq.T := NIL;    (* OBJ: elements MethodInitRec (see below) *)
  nDimensions   : INTEGER := 0;  (* Array: open array rank *)
  elementSize   : INTEGER := 0;  (* Array: element byte size *)
  gcMap         : GcMapBytes := NIL;  (* refs-only RTMapOp bytes for TC_gc_map *)
  typeMap       : GcMapBytes := NIL;  (* full RTMapOp bytes for TC_type_map *)
  pickleDesc    : GcMapBytes := NIL;  (* RTTipe bytes for TC_type_desc *)
  brand         : GcMapBytes := NIL;  (* brand characters, for TC_brand *)
  brandCharBytes: INTEGER    := 1;
  ptrVal        : Value := NIL;
END;

PROCEDURE NewTypeDesc(name: TEXT; uid: INTEGER; isTraced: BOOLEAN;
                      kind: INTEGER; dataSize: INTEGER;
                      dataAlignment: INTEGER;
                      parentUID: INTEGER := 0;
                      READONLY methods: ARRAY OF TEXT := ARRAY OF TEXT{};
                      methodBytes: INTEGER := -1): TypeDesc =
  VAR d := NEW(TypeDesc);  v := NEW(Value);
      ms := NEW(REF ARRAY OF TEXT, NUMBER(methods));
  BEGIN
    FOR i := 0 TO NUMBER(methods) - 1 DO ms[i] := methods[i] END;
    d.name          := name;
    d.uid           := uid;
    d.isTraced      := isTraced;
    d.kind          := kind;
    d.dataSize      := dataSize;
    d.dataAlignment := dataAlignment;
    d.parentUID     := parentUID;
    d.methods       := ms;
    d.methodBytes   := methodBytes;
    v.type  := TPtr(TVoid());
    v.name  := "@" & name;
    v.vKind := ValueKind.InsnResult;  (* emitted as @name *)
    d.ptrVal := v;
    RETURN d;
  END NewTypeDesc;

PROCEDURE TypeDescName       (d: TypeDesc): TEXT    = BEGIN RETURN d.name          END TypeDescName;
PROCEDURE TypeDescValue      (d: TypeDesc): Value   = BEGIN RETURN d.ptrVal        END TypeDescValue;
PROCEDURE TypeDescUID        (d: TypeDesc): INTEGER = BEGIN RETURN d.uid           END TypeDescUID;
PROCEDURE SetTypeDescFP(d: TypeDesc; READONLY b: ARRAY OF [0..255]) =
  BEGIN
    FOR i := 0 TO MIN(7, LAST(b)) DO d.fp[i] := b[i] END;
  END SetTypeDescFP;
PROCEDURE TypeDescFPByte(d: TypeDesc; i: INTEGER): INTEGER =
  BEGIN RETURN d.fp[i] END TypeDescFPByte;
PROCEDURE TypeDescTraced     (d: TypeDesc): BOOLEAN = BEGIN RETURN d.isTraced      END TypeDescTraced;
PROCEDURE TypeDescKind       (d: TypeDesc): INTEGER = BEGIN RETURN d.kind          END TypeDescKind;
PROCEDURE TypeDescSize       (d: TypeDesc): INTEGER = BEGIN RETURN d.dataSize      END TypeDescSize;
PROCEDURE TypeDescAlign      (d: TypeDesc): INTEGER = BEGIN RETURN d.dataAlignment END TypeDescAlign;
PROCEDURE TypeDescParentUID  (d: TypeDesc): INTEGER = BEGIN RETURN d.parentUID     END TypeDescParentUID;
PROCEDURE SetTypeDescUserName(d: TypeDesc; name: TEXT) = BEGIN d.userName := name      END SetTypeDescUserName;
PROCEDURE TypeDescUserName   (d: TypeDesc): TEXT    = BEGIN RETURN d.userName          END TypeDescUserName;
PROCEDURE SetTypeDescInitProc (d: TypeDesc; procName: TEXT) = BEGIN d.initProcName := procName   END SetTypeDescInitProc;
PROCEDURE TypeDescInitProcName(d: TypeDesc): TEXT            = BEGIN RETURN d.initProcName        END TypeDescInitProcName;
PROCEDURE TypeDescMethodBytes(d: TypeDesc): INTEGER =
  BEGIN
    IF d.methodBytes >= 0 THEN RETURN d.methodBytes END;
    IF d.methods = NIL THEN RETURN 0 END;
    RETURN NUMBER(d.methods^) * Target.Address.bytes;
  END TypeDescMethodBytes;
PROCEDURE TypeDescMethodCount(d: TypeDesc): INTEGER =
  BEGIN
    IF d.methods = NIL THEN RETURN 0 END;
    RETURN NUMBER(d.methods^);
  END TypeDescMethodCount;
PROCEDURE TypeDescMethod(d: TypeDesc; i: INTEGER): TEXT =
  BEGIN RETURN d.methods[i] END TypeDescMethod;

PROCEDURE TypeDescSetArrayInfo(d: TypeDesc; nDimensions, elementSize: INTEGER) =
  BEGIN d.nDimensions := nDimensions;  d.elementSize := elementSize END TypeDescSetArrayInfo;
PROCEDURE SetModuleGcMap(m: Module; bytes: GcMapBytes) =
  BEGIN m.moduleGcMap := bytes END SetModuleGcMap;
PROCEDURE ModuleGcMap(m: Module): GcMapBytes =
  BEGIN RETURN m.moduleGcMap END ModuleGcMap;
PROCEDURE SetModuleGcFlags(m: Module; flags: INTEGER) =
  BEGIN m.gcFlags := flags END SetModuleGcFlags;
PROCEDURE ModuleGcFlags(m: Module): INTEGER =
  BEGIN RETURN m.gcFlags END ModuleGcFlags;

PROCEDURE SetTypeDescGcMap(d: TypeDesc; bytes: GcMapBytes) =
  BEGIN d.gcMap := bytes END SetTypeDescGcMap;
PROCEDURE TypeDescGcMap(d: TypeDesc): GcMapBytes =
  BEGIN RETURN d.gcMap END TypeDescGcMap;
PROCEDURE SetTypeDescTypeMap(d: TypeDesc; bytes: GcMapBytes) =
  BEGIN d.typeMap := bytes END SetTypeDescTypeMap;
PROCEDURE TypeDescTypeMap(d: TypeDesc): GcMapBytes =
  BEGIN RETURN d.typeMap END TypeDescTypeMap;
PROCEDURE SetTypeDescPickleDesc(d: TypeDesc; bytes: GcMapBytes) =
  BEGIN d.pickleDesc := bytes END SetTypeDescPickleDesc;
PROCEDURE TypeDescPickleDesc(d: TypeDesc): GcMapBytes =
  BEGIN RETURN d.pickleDesc END TypeDescPickleDesc;
PROCEDURE SetTypeDescBrand(d: TypeDesc; chars: GcMapBytes; charBytes: INTEGER) =
  BEGIN d.brand := chars;  d.brandCharBytes := charBytes END SetTypeDescBrand;
PROCEDURE TypeDescBrand(d: TypeDesc; VAR charBytes: INTEGER): GcMapBytes =
  BEGIN charBytes := d.brandCharBytes;  RETURN d.brand END TypeDescBrand;
PROCEDURE TypeDescNDimensions(d: TypeDesc): INTEGER =
  BEGIN RETURN d.nDimensions END TypeDescNDimensions;
PROCEDURE TypeDescElementSize(d: TypeDesc): INTEGER =
  BEGIN RETURN d.elementSize END TypeDescElementSize;

PROCEDURE TypeCellRef (name: TEXT): Value =
  VAR v := NEW(Value);
  BEGIN
    v.type  := TPtr(TVoid());
    v.name  := "@" & name;
    v.vKind := ValueKind.InsnResult;
    RETURN v;
  END TypeCellRef;

PROCEDURE ModuleAddTypeDesc  (m: Module;  d: TypeDesc) = BEGIN m.typeDescs.addhi(d) END ModuleAddTypeDesc;
TYPE TypeRel = REF RECORD isReveal: BOOLEAN;  a, b: INTEGER END;

PROCEDURE ModuleAddOpaque (m: Module;  uid, superUID: INTEGER) =
  BEGIN
    m.typeRels.addhi(NEW(TypeRel, isReveal := FALSE, a := uid, b := superUID));
  END ModuleAddOpaque;

PROCEDURE ModuleAddReveal (m: Module;  lhsUID, rhsUID: INTEGER) =
  BEGIN
    m.typeRels.addhi(NEW(TypeRel, isReveal := TRUE, a := lhsUID, b := rhsUID));
  END ModuleAddReveal;

PROCEDURE ModuleTypeRelCount (m: Module): INTEGER =
  BEGIN RETURN m.typeRels.size() END ModuleTypeRelCount;

PROCEDURE ModuleTypeRel (m: Module;  i: INTEGER;
                         VAR isReveal: BOOLEAN;  VAR a, b: INTEGER) =
  VAR r: TypeRel := m.typeRels.get(i);
  BEGIN
    isReveal := r.isReveal;  a := r.a;  b := r.b;
  END ModuleTypeRel;

PROCEDURE ModuleRetainDbgType (m: Module;  d: DbgT) =
  BEGIN m.retainedDbg.addhi(d) END ModuleRetainDbgType;
TYPE DbgGlobal = REF RECORD
    name: TEXT;  d: DbgT;  line: INTEGER;  sym: TEXT;  byteOff: INTEGER;
  END;

PROCEDURE ModuleAddDbgGlobal (m: Module;  name: TEXT;  d: DbgT;
                              line: INTEGER;  sym: TEXT;  byteOff: INTEGER) =
  BEGIN
    m.dbgGlobals.addhi(NEW(DbgGlobal, name := name, d := d, line := line,
                           sym := sym, byteOff := byteOff));
  END ModuleAddDbgGlobal;

PROCEDURE ModuleDbgGlobalCount (m: Module): INTEGER =
  BEGIN RETURN m.dbgGlobals.size() END ModuleDbgGlobalCount;

PROCEDURE ModuleDbgGlobal (m: Module;  i: INTEGER;
                           VAR name: TEXT;  VAR d: DbgT;  VAR line: INTEGER;
                           VAR sym: TEXT;  VAR byteOff: INTEGER) =
  VAR g: DbgGlobal := m.dbgGlobals.get(i);
  BEGIN
    name := g.name;  d := g.d;  line := g.line;  sym := g.sym;
    byteOff := g.byteOff;
  END ModuleDbgGlobal;

PROCEDURE ModuleRetainedDbgTypeCount (m: Module): INTEGER =
  BEGIN RETURN m.retainedDbg.size() END ModuleRetainedDbgTypeCount;
PROCEDURE ModuleRetainedDbgType (m: Module;  i: INTEGER): DbgT =
  BEGIN RETURN m.retainedDbg.get(i) END ModuleRetainedDbgType;
PROCEDURE ModuleTypeDescCount(m: Module): INTEGER      = BEGIN RETURN m.typeDescs.size() END ModuleTypeDescCount;
PROCEDURE ModuleTypeDesc     (m: Module;  i: INTEGER): TypeDesc =
  BEGIN RETURN m.typeDescs.get(i) END ModuleTypeDesc;

TYPE TextLit = REF RECORD  (* added by TextExpr (ModuleAddTextLit) *)
  chars : TEXT;
  cnt   : INTEGER;
END;

PROCEDURE ModuleAddTextLit(m: Module;  chars: TEXT;  cnt: INTEGER): INTEGER =
  VAR n: INTEGER;
      key := Fmt.Int(cnt) & ":" & chars;  (* cnt < 0 marks a wide literal *)
  BEGIN
    IF m.textLitIndex.get(key, n) THEN RETURN n END;
    n := m.textLiterals.size();
    m.textLiterals.addhi(NEW(TextLit, chars := chars, cnt := cnt));
    EVAL m.textLitIndex.put(key, n);
    RETURN n;
  END ModuleAddTextLit;
PROCEDURE ModuleTextLitCount(m: Module): INTEGER =
  BEGIN RETURN m.textLiterals.size() END ModuleTextLitCount;
PROCEDURE ModuleTextLitChars(m: Module;  i: INTEGER): TEXT =
  BEGIN RETURN NARROW(m.textLiterals.get(i), TextLit).chars END ModuleTextLitChars;
PROCEDURE ModuleTextLitCnt(m: Module;  i: INTEGER): INTEGER =
  BEGIN RETURN NARROW(m.textLiterals.get(i), TextLit).cnt END ModuleTextLitCnt;


(*---------------------------------------------- type links (cell_ptrs) *)

REVEAL TypeLink = BRANDED "MSIR.TypeLink" REF RECORD
  name : TEXT;
  uid  : INTEGER;
END;

PROCEDURE NewTypeLink(name: TEXT; uid: INTEGER): TypeLink =
  VAR tl := NEW(TypeLink);
  BEGIN tl.name := name; tl.uid := uid; RETURN tl END NewTypeLink;

PROCEDURE TypeLinkName(tl: TypeLink): TEXT =
  BEGIN RETURN tl.name END TypeLinkName;

PROCEDURE TypeLinkUID(tl: TypeLink): INTEGER =
  BEGIN RETURN tl.uid END TypeLinkUID;

PROCEDURE ModuleAddTypeLink(m: Module; tl: TypeLink) =
  BEGIN
    IF m.typeLinks = NIL OR m.nTypeLinks >= NUMBER(m.typeLinks^) THEN
      VAR n  := MAX(8, 2 * m.nTypeLinks);
          nb := NEW(REF ARRAY OF TypeLink, n);
      BEGIN
        IF m.typeLinks # NIL THEN
          SUBARRAY(nb^, 0, m.nTypeLinks) := SUBARRAY(m.typeLinks^, 0, m.nTypeLinks);
        END;
        m.typeLinks := nb;
      END;
    END;
    m.typeLinks[m.nTypeLinks] := tl;
    INC(m.nTypeLinks);
  END ModuleAddTypeLink;

PROCEDURE ModuleTypeLinkCount(m: Module): INTEGER =
  BEGIN RETURN m.nTypeLinks END ModuleTypeLinkCount;

PROCEDURE ModuleTypeLink(m: Module; i: INTEGER): TypeLink =
  BEGIN RETURN m.typeLinks[i] END ModuleTypeLink;

(*----------------------------------------------- Revelation --------------------*)

REVEAL Revelation = BRANDED "MSIR.Revelation" REF RECORD
  lhsUID: INTEGER;
  rhsUID: INTEGER;
  partial: BOOLEAN;
END;

PROCEDURE NewRevelation(lhsUID, rhsUID: INTEGER;  partial := FALSE): Revelation =
  VAR r := NEW(Revelation);
  BEGIN
    r.lhsUID := lhsUID;  r.rhsUID := rhsUID;  r.partial := partial;
    RETURN r;
  END NewRevelation;

PROCEDURE RevelationIsPartial(r: Revelation): BOOLEAN =
  BEGIN RETURN r.partial END RevelationIsPartial;

PROCEDURE RevelationLhsUID(r: Revelation): INTEGER =
  BEGIN RETURN r.lhsUID END RevelationLhsUID;

PROCEDURE RevelationRhsUID(r: Revelation): INTEGER =
  BEGIN RETURN r.rhsUID END RevelationRhsUID;

PROCEDURE ModuleAddRevelation(m: Module; r: Revelation) =
  BEGIN
    IF m.revelations = NIL OR m.nRevelations >= NUMBER(m.revelations^) THEN
      VAR n  := MAX(4, 2 * m.nRevelations);
          nb := NEW(REF ARRAY OF Revelation, n);
      BEGIN
        IF m.revelations # NIL THEN
          SUBARRAY(nb^, 0, m.nRevelations) := SUBARRAY(m.revelations^, 0, m.nRevelations);
        END;
        m.revelations := nb;
      END;
    END;
    m.revelations[m.nRevelations] := r;
    INC(m.nRevelations);
  END ModuleAddRevelation;

PROCEDURE ModuleRevelationCount(m: Module): INTEGER =
  BEGIN RETURN m.nRevelations END ModuleRevelationCount;

PROCEDURE ModuleRevelation(m: Module; i: INTEGER): Revelation =
  BEGIN RETURN m.revelations[i] END ModuleRevelation;

PROCEDURE ModuleAddImportBinder  (m: Module;  binder: TEXT) =
  BEGIN
    (* Deduplicate: skip if already registered. *)
    FOR i := 0 TO m.importBinders.size() - 1 DO
      IF Text.Equal(m.importBinders.get(i), binder) THEN RETURN END;
    END;
    m.importBinders.addhi(binder);
  END ModuleAddImportBinder;
PROCEDURE ModuleImportBinderCount(m: Module): INTEGER =
  BEGIN RETURN m.importBinders.size() END ModuleImportBinderCount;
PROCEDURE ModuleImportBinder(m: Module;  i: INTEGER): TEXT =
  BEGIN RETURN m.importBinders.get(i) END ModuleImportBinder;

PROCEDURE ModuleAddExport(m: Module;  name: TEXT) =
  BEGIN
    FOR i := 0 TO m.exports.size() - 1 DO
      IF Text.Equal(m.exports.get(i), name) THEN RETURN END;
    END;
    m.exports.addhi(name);
  END ModuleAddExport;
PROCEDURE ModuleExportCount(m: Module): INTEGER =
  BEGIN RETURN m.exports.size() END ModuleExportCount;
PROCEDURE ModuleExport(m: Module;  i: INTEGER): TEXT =
  BEGIN RETURN m.exports.get(i) END ModuleExport;

PROCEDURE NewModule(name: TEXT): Module =
  VAR m := NEW(Module);
  BEGIN
    m.name          := name;
    m.procs         := NEW(RefSeq.T).init();
    m.globals       := NEW(RefSeq.T).init();
    m.globalInits   := NEW(RefSeq.T).init();
    m.excDescs      := NEW(RefSeq.T).init();
    m.importBinders := NEW(RefSeq.T).init();
    m.exports       := NEW(RefSeq.T).init();
    m.typeDescs      := NEW(RefSeq.T).init();
    m.retainedDbg    := NEW(RefSeq.T).init();
    m.typeRels       := NEW(RefSeq.T).init();
    m.dbgGlobals     := NEW(RefSeq.T).init();
    m.textLiterals   := NEW(RefSeq.T).init();
    m.textLitIndex   := NEW(TextIntTbl.Default).init();
    m.constArrays    := NEW(RefSeq.T).init();
    m.nextGlobalOff  := 0;  (* lazily initialised to MI_SIZE on first allocation *)
    RETURN m;
  END NewModule;

PROCEDURE ModuleName(m: Module): TEXT = BEGIN RETURN m.name END ModuleName;
PROCEDURE ModuleInfoName(m: Module): TEXT =
(* The RT0 ModuleInfo struct symbol for m: <Name>_I3_info for an interface unit,
   <Name>_M3_info for a module unit.  A MODULE Z EXPORTS Z produces BOTH units
   with the same Name, so the interface (which owns the exported interface VARs'
   storage) and the module must use DISTINCT info-struct symbols — mirroring the
   C backend's I_<intf> vs M_<mod> data segments (Module.MainBodySuffix/DataName
   index by t.interface).  When they collided (_M3_info for both) an importer's
   RT0 import chain resolved to the smaller module struct and read an interface
   VAR off the end of it (p280 TestSet SIGSEGV). *)
  BEGIN
    IF m.isInterface THEN RETURN m.name & "_I3_info"
    ELSE RETURN m.name & "_M3_info" END;
  END ModuleInfoName;
PROCEDURE ModuleSrcFile(m: Module): TEXT = BEGIN RETURN m.srcFile END ModuleSrcFile;
PROCEDURE ModuleSetSrcFile(m: Module;  f: TEXT) =
  BEGIN IF m.srcFile = NIL THEN m.srcFile := f END END ModuleSetSrcFile;
PROCEDURE ModuleSetIsInterface(m: Module;  isInterface: BOOLEAN) =
  BEGIN m.isInterface := isInterface END ModuleSetIsInterface;
PROCEDURE ModuleIsInterface(m: Module): BOOLEAN =
  BEGIN RETURN m.isInterface END ModuleIsInterface;

PROCEDURE ModuleSetTypedMemory(m: Module;  typed: BOOLEAN) =
  BEGIN m.typedMemory := typed END ModuleSetTypedMemory;
PROCEDURE ModuleTypedMemory(m: Module): BOOLEAN =
  BEGIN RETURN m.typedMemory END ModuleTypedMemory;

(* where uid is in m.punned[0 .. nPunned-1], or would go *)
PROCEDURE PunnedPlace(m: Module;  uid: INTEGER): INTEGER =
  VAR lo := 0;  hi := m.nPunned;  mid: INTEGER;
  BEGIN
    WHILE lo < hi DO
      mid := (lo + hi) DIV 2;
      IF m.punned[mid] < uid THEN lo := mid + 1 ELSE hi := mid END;
    END;
    RETURN lo;
  END PunnedPlace;

PROCEDURE ModuleAddPunned(m: Module;  uid: INTEGER) =
  VAR k := PunnedPlace(m, uid);  bigger: REF ARRAY OF INTEGER;
  BEGIN
    IF k < m.nPunned AND m.punned[k] = uid THEN RETURN END;
    IF m.punned = NIL THEN
      m.punned := NEW(REF ARRAY OF INTEGER, 16);
    ELSIF m.nPunned = NUMBER(m.punned^) THEN
      bigger := NEW(REF ARRAY OF INTEGER, 2 * m.nPunned);
      SUBARRAY(bigger^, 0, m.nPunned) := m.punned^;
      m.punned := bigger;
    END;
    FOR j := m.nPunned - 1 TO k BY -1 DO m.punned[j + 1] := m.punned[j] END;
    m.punned[k] := uid;
    INC(m.nPunned);
  END ModuleAddPunned;

PROCEDURE ModuleIsPunned(m: Module;  uid: INTEGER): BOOLEAN =
  VAR k := PunnedPlace(m, uid);
  BEGIN
    RETURN k < m.nPunned AND m.punned[k] = uid;
  END ModuleIsPunned;

PROCEDURE ModulePunnedCount(m: Module): INTEGER =
  BEGIN RETURN m.nPunned END ModulePunnedCount;
PROCEDURE ModulePunned(m: Module;  i: INTEGER): INTEGER =
  BEGIN RETURN m.punned[i] END ModulePunned;

(* where the type of uid is in m.types[0 .. nTypes-1], or would go *)
PROCEDURE TypePlace(m: Module;  uid: INTEGER): INTEGER =
  VAR lo := 0;  hi := m.nTypes;  mid: INTEGER;
  BEGIN
    WHILE lo < hi DO
      mid := (lo + hi) DIV 2;
      IF m.types[mid].typeUID < uid THEN lo := mid + 1 ELSE hi := mid END;
    END;
    RETURN lo;
  END TypePlace;

PROCEDURE ModuleAddType(m: Module;  t: T) =
  VAR k: INTEGER;  bigger: REF ARRAY OF T;
  BEGIN
    <* ASSERT t # NIL AND t.typeUID # 0
              AND t.kind IN SET OF TypeKind {TypeKind.Struct, TypeKind.Object,
                                             TypeKind.FixedArray,
                                             TypeKind.OpenArray} *>
    k := TypePlace(m, t.typeUID);
    IF k < m.nTypes AND m.types[k].typeUID = t.typeUID THEN RETURN END;
    IF m.types = NIL THEN
      m.types := NEW(REF ARRAY OF T, 16);
    ELSIF m.nTypes = NUMBER(m.types^) THEN
      bigger := NEW(REF ARRAY OF T, 2 * m.nTypes);
      SUBARRAY(bigger^, 0, m.nTypes) := m.types^;
      m.types := bigger;
    END;
    FOR j := m.nTypes - 1 TO k BY -1 DO m.types[j + 1] := m.types[j] END;
    m.types[k] := t;
    INC(m.nTypes);
  END ModuleAddType;

PROCEDURE ModuleType(m: Module;  uid: INTEGER): T =
  VAR k := TypePlace(m, uid);
  BEGIN
    IF k < m.nTypes AND m.types[k].typeUID = uid THEN RETURN m.types[k] END;
    RETURN NIL;
  END ModuleType;

PROCEDURE ModuleTypeCount(m: Module): INTEGER =
  BEGIN RETURN m.nTypes END ModuleTypeCount;
PROCEDURE ModuleTypeAt(m: Module;  i: INTEGER): T =
  BEGIN RETURN m.types[i] END ModuleTypeAt;

PROCEDURE SetModuleTarget(m: Module;  triple, datalayout: TEXT) =
  BEGIN m.triple := triple;  m.datalayout := datalayout END SetModuleTarget;
PROCEDURE ModuleTriple(m: Module): TEXT =
  BEGIN RETURN m.triple END ModuleTriple;
PROCEDURE ModuleDataLayout(m: Module): TEXT =

  BEGIN RETURN m.datalayout END ModuleDataLayout;

PROCEDURE SetModuleRtHook(m: Module;  h: RtHook;  p: Proc) =
  BEGIN m.rtHooks[h] := p END SetModuleRtHook;
PROCEDURE ModuleRtHook(m: Module;  h: RtHook): Proc =
  BEGIN RETURN m.rtHooks[h] END ModuleRtHook;

PROCEDURE ModuleAddProc(m: Module;  p: Proc) =
  BEGIN m.procs.addhi(p) END ModuleAddProc;
PROCEDURE ModuleProcCount(m: Module): INTEGER =
  BEGIN RETURN m.procs.size() END ModuleProcCount;
PROCEDURE ModuleProc(m: Module; i: INTEGER): Proc =
  BEGIN RETURN m.procs.get(i) END ModuleProc;

(*---------------------------------------------------------------- Builders *)

VAR currentSrcLine: INTEGER := 0;

PROCEDURE freshName(p: Proc): TEXT =
  BEGIN
    INC(p.nameCounter);
    (* Use "t" prefix so LLVM does not treat these as unnamed-temporary slot
       numbers, which must be assigned sequentially counting all values. *)
    RETURN "%t" & Fmt.Int(p.nameCounter);
  END freshName;

PROCEDURE finalName(b: Block;  name: TEXT): TEXT =
  BEGIN
    IF Text.Length(name) = 0 THEN
      IF b = NIL OR b.proc = NIL THEN RETURN "%anon" END;
      RETURN freshName(b.proc)
    END;
    IF Text.GetChar(name, 0) = '%' THEN RETURN name END;
    RETURN "%" & name;
  END finalName;

PROCEDURE makeResult(b: Block;  type: T;  name: TEXT;  i: Insn): Value =
  VAR v := NEW(Value);
  BEGIN
    v.type  := type;
    v.name  := finalName(b, name);
    v.vKind := ValueKind.InsnResult;
    v.insn  := i;
    RETURN v;
  END makeResult;

PROCEDURE addInsn(b: Block;  i: Insn) =
  BEGIN
    (* the current line, unless the builder gave one (check ops, raise) *)
    IF i.srcLine = 0 THEN i.srcLine := currentSrcLine END;
    i.block := b;
    b.insns.addhi(i);
  END addInsn;

PROCEDURE binOpType(x, y: Value): T =
  BEGIN
    <* ASSERT Equal(x.type, y.type), "MSIR: binop operand type mismatch" *>
    RETURN x.type;
  END binOpType;

PROCEDURE buildBin(b: Block;  op: Op;  name: TEXT;  x, y: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := op;
    ops[0] := x; ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, binOpType(x, y), name, i);
    addInsn(b, i);
    RETURN i.result;
  END buildBin;

PROCEDURE BuildCheckedArith(b: Block;  name: TEXT;  op: Op;  x, y: Value;
                            code, line: INTEGER): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT op IN SET OF Op {Op.IAddOvf, Op.ISubOvf, Op.IMulOvf} *>
    i.op := op;
    i.checkCode := code;  i.srcLine := line;
    ops[0] := x; ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, binOpType(x, y), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildCheckedArith;

PROCEDURE BuildOverflows(b: Block;  name: TEXT;  op: Op;  x, y: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT op IN SET OF Op {Op.IAddOverflows, Op.ISubOverflows,
                               Op.IMulOverflows} *>
    i.op := op;
    ops[0] := x; ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, TI1(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildOverflows;

PROCEDURE BuildIAdd(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IAdd, name, x, y) END BuildIAdd;
PROCEDURE BuildISub(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.ISub, name, x, y) END BuildISub;
PROCEDURE BuildIMul(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IMul, name, x, y) END BuildIMul;
PROCEDURE BuildIDiv(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IDiv, name, x, y) END BuildIDiv;
PROCEDURE BuildIMod(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IMod, name, x, y) END BuildIMod;

PROCEDURE BuildIAnd(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IAnd, name, x, y) END BuildIAnd;
PROCEDURE BuildIOr(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IOr, name, x, y) END BuildIOr;
PROCEDURE BuildIXor(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IXor, name, x, y) END BuildIXor;
PROCEDURE BuildIShl(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IShl, name, x, y) END BuildIShl;
PROCEDURE BuildILShr(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.ILShr, name, x, y) END BuildILShr;
PROCEDURE BuildIAShr(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IAShr, name, x, y) END BuildIAShr;
PROCEDURE BuildIUDiv(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IUDiv, name, x, y) END BuildIUDiv;
PROCEDURE BuildIUMod(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IUMod, name, x, y) END BuildIUMod;
PROCEDURE BuildIRotL(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IRotL, name, x, y) END BuildIRotL;
PROCEDURE BuildIRotR(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.IRotR, name, x, y) END BuildIRotR;

PROCEDURE BuildSelect(b: Block; name: TEXT; cond, ifTrue, ifFalse: Value): Value =
  VAR
    i   := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 3);
  BEGIN
    i.op := Op.Select;
    ops[0] := cond; ops[1] := ifTrue; ops[2] := ifFalse;
    i.operands := ops;
    i.result := makeResult(b, ifTrue.type, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildSelect;

PROCEDURE BuildICmp(b: Block; name: TEXT; pred: CmpPred; x, y: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := Op.ICmp;
    i.cmpPred := pred;
    ops[0] := x; ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, TI1(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildICmp;

PROCEDURE BuildFAdd(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.FAdd, name, x, y) END BuildFAdd;
PROCEDURE BuildFSub(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.FSub, name, x, y) END BuildFSub;
PROCEDURE BuildFMul(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.FMul, name, x, y) END BuildFMul;
PROCEDURE BuildFDiv(b: Block; name: TEXT; x, y: Value): Value =
  BEGIN RETURN buildBin(b, Op.FDiv, name, x, y) END BuildFDiv;

PROCEDURE BuildFNeg(b: Block; name: TEXT; x: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.FNeg;
    ops[0] := x;
    i.operands := ops;
    i.result := makeResult(b, x.type, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildFNeg;

PROCEDURE BuildFCmp(b: Block; name: TEXT; pred: FCmpPred; x, y: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := Op.FCmp;
    i.fcmpPred := pred;
    ops[0] := x; ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, TI1(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildFCmp;

PROCEDURE BuildAtomicFence(b: Block; order: MemOrder) =
  VAR i := NEW(Insn);
  BEGIN
    i.op       := Op.AtomicFence;
    i.memOrder := order;
    i.result   := NIL;
    addInsn(b, i);
  END BuildAtomicFence;

PROCEDURE BuildAtomicLoad(b: Block; name: TEXT; elemType: T; ptr: Value;
                          order: MemOrder;
                          barrier := BarrierDecision.Undecided): Value =
  VAR i := NEW(Insn); ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    <* ASSERT barrier # BarrierDecision.Read
              OR Kind(elemType) = TypeKind.GcRef,
       "BuildAtomicLoad: a read barrier needs a gc_ref result" *>
    i.op         := Op.AtomicLoad;
    i.atomicBarrier := barrier;
    ops[0]       := ptr;
    i.operands   := ops;
    i.targetType := elemType;
    i.memOrder   := order;
    i.result     := makeResult(b, elemType, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildAtomicLoad;

PROCEDURE BuildAtomicStore(b: Block; value: Value; ptr: Value; order: MemOrder;
                            container: Value := NIL) =
  VAR i    := NEW(Insn);
      n    : INTEGER;
      ops  : REF ARRAY OF Value;
  BEGIN
    IF container = NIL THEN n := 2 ELSE n := 3 END;
    ops        := NEW(REF ARRAY OF Value, n);
    i.op       := Op.AtomicStore;
    ops[0]     := value;
    ops[1]     := ptr;
    IF container # NIL THEN ops[2] := container END;
    i.operands := ops;
    i.memOrder := order;
    i.result   := NIL;
    addInsn(b, i);
  END BuildAtomicStore;

PROCEDURE BuildAtomicRMW(b: Block; name: TEXT; op: AtomicRMWOp; ptr: Value;
                          val: Value; order: MemOrder;
                          container: Value := NIL;
                          barrier := BarrierDecision.Undecided): Value =
  VAR i        := NEW(Insn);
      elemType := ValueType(val);
      n        : INTEGER;
      ops      : REF ARRAY OF Value;
  BEGIN
    <* ASSERT barrier # BarrierDecision.Read
              OR op = AtomicRMWOp.Xchg AND Kind(elemType) = TypeKind.GcRef,
       "BuildAtomicRMW: a read barrier needs an xchg with a gc_ref result" *>
    i.atomicBarrier := barrier;
    IF container = NIL THEN n := 2 ELSE n := 3 END;
    ops          := NEW(REF ARRAY OF Value, n);
    i.op         := Op.AtomicRMW;
    ops[0]       := ptr;
    ops[1]       := val;
    IF container # NIL THEN ops[2] := container END;
    i.operands   := ops;
    i.atomicOp   := op;
    i.targetType := elemType;
    i.memOrder   := order;
    i.result     := makeResult(b, elemType, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildAtomicRMW;

PROCEDURE BuildAtomicCmpXchg(b: Block; name: TEXT; elemType: T; varPtr: Value;
                              expectedPtr: Value; desired: Value;
                              succOrder: MemOrder; failOrder: MemOrder;
                              container: Value := NIL): Value =
  VAR i    := NEW(Insn);
      n    : INTEGER;
      ops  : REF ARRAY OF Value;
  BEGIN
    IF container = NIL THEN n := 3 ELSE n := 4 END;
    ops          := NEW(REF ARRAY OF Value, n);
    i.op         := Op.AtomicCmpXchg;
    ops[0]       := varPtr;
    ops[1]       := expectedPtr;
    ops[2]       := desired;
    IF container # NIL THEN ops[3] := container END;
    i.operands   := ops;
    i.targetType := elemType;
    i.memOrder   := succOrder;
    i.memOrder2  := failOrder;
    i.result     := makeResult(b, TI1(), name, i);  (* returns i1 success flag *)
    addInsn(b, i);
    RETURN i.result;
  END BuildAtomicCmpXchg;

PROCEDURE buildCast(b: Block;  op: Op;  name: TEXT;  x: Value;  dstType: T): Value =
  VAR
    i   := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op      := op;
    ops[0]    := x;
    i.operands := ops;
    i.result  := makeResult(b, dstType, name, i);
    addInsn(b, i);
    RETURN i.result;
  END buildCast;

PROCEDURE BuildSIToFP (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN RETURN buildCast(b, Op.SIToFP,  name, x, dstType) END BuildSIToFP;
PROCEDURE BuildFPToSI (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN RETURN buildCast(b, Op.FPToSI,  name, x, dstType) END BuildFPToSI;
PROCEDURE BuildFPExt  (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN RETURN buildCast(b, Op.FPExt,   name, x, dstType) END BuildFPExt;
PROCEDURE BuildFPTrunc(b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN RETURN buildCast(b, Op.FPTrunc, name, x, dstType) END BuildFPTrunc;
PROCEDURE BuildZExt   (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN
    IF Equal(x.type, dstType) THEN RETURN x END;
    (* Same-width different-sign (e.g. W8→I8): no LLVM cast needed; retype. *)
    IF BitWidth(x.type) = BitWidth(dstType) THEN RETURN RetypeValue(x, dstType) END;
    RETURN buildCast(b, Op.ZExt,    name, x, dstType)
  END BuildZExt;
PROCEDURE BuildSExt   (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN
    IF Equal(x.type, dstType) THEN RETURN x END;
    IF BitWidth(x.type) = BitWidth(dstType) THEN RETURN RetypeValue(x, dstType) END;
    RETURN buildCast(b, Op.SExt,    name, x, dstType)
  END BuildSExt;
PROCEDURE BuildINarrow  (b: Block; name: TEXT; x: Value; dstType: T): Value =
  BEGIN
    IF Equal(x.type, dstType) THEN RETURN x END;
    IF BitWidth(x.type) = BitWidth(dstType) THEN RETURN RetypeValue(x, dstType) END;
    RETURN buildCast(b, Op.INarrow,   name, x, dstType)
  END BuildINarrow;

PROCEDURE BuildFPFloor    (b: Block; name: TEXT; x: Value): Value =
  BEGIN RETURN buildCast(b, Op.FPFloor,     name, x, x.type) END BuildFPFloor;
PROCEDURE BuildFPCeil     (b: Block; name: TEXT; x: Value): Value =
  BEGIN RETURN buildCast(b, Op.FPCeil,      name, x, x.type) END BuildFPCeil;
PROCEDURE BuildFPRound    (b: Block; name: TEXT; x: Value): Value =
  BEGIN RETURN buildCast(b, Op.FPRound,     name, x, x.type) END BuildFPRound;
PROCEDURE BuildFPAbs      (b: Block; name: TEXT; x: Value): Value =
  BEGIN RETURN buildCast(b, Op.FPAbs,       name, x, x.type) END BuildFPAbs;

PROCEDURE BuildLoad(b: Block; name: TEXT; type: T; addr: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.Load;
    ops[0] := addr;
    i.operands := ops;
    i.result := makeResult(b, type, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildLoad;

PROCEDURE BuildUnbarrieredLoad(b: Block; name: TEXT; type: T; addr: Value)
  : Value =
  VAR r := BuildLoad(b, name, type, addr);
  BEGIN
    <* ASSERT HoldsGcRef(type),
       "BuildUnbarrieredLoad: type must be or hold a gc_ref" *>
    r.insn.unbarriered := TRUE;
    RETURN r;
  END BuildUnbarrieredLoad;

PROCEDURE BuildStore(b: Block; value: Value; addr: Value) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT value # NIL *>
    <* ASSERT addr  # NIL *>
    i.op := Op.Store;
    ops[0] := value; ops[1] := addr;
    i.operands := ops;
    addInsn(b, i);
  END BuildStore;

PROCEDURE copyArgs(READONLY args: ARRAY OF Value): REF ARRAY OF Value =
  VAR r := NEW(REF ARRAY OF Value, NUMBER(args));
  BEGIN
    FOR k := FIRST(args) TO LAST(args) DO r[k] := args[k] END;
    RETURN r;
  END copyArgs;

PROCEDURE BuildBr(b: Block; target: Block;
                  READONLY args: ARRAY OF Value) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Br;
    i.br0Tgt  := target;
    i.br0Args := copyArgs(args);
    addInsn(b, i);
  END BuildBr;

PROCEDURE BuildCondBr(b: Block; cond: Value;
                      ifTrue: Block;   READONLY trueArgs:  ARRAY OF Value;
                      ifFalse: Block;  READONLY falseArgs: ARRAY OF Value;
                      usual := Usual.Unknown) =
  (* LLVM requires i1 for `br i1`. Auto-truncate any wider integer (e.g. i64
     from a widened BOOLEAN variable) to i1 before emitting the branch. *)
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
    condI1 := cond;
  BEGIN
    IF Kind(ValueType(cond)) # TypeKind.I1 THEN
      condI1 := BuildINarrow(b, "", cond, TI1());
    END;
    i.op := Op.CondBr;
    ops[0] := condI1;
    i.operands := ops;
    i.br0Tgt  := ifTrue;
    i.br0Args := copyArgs(trueArgs);
    i.br1Tgt  := ifFalse;
    i.br1Args := copyArgs(falseArgs);
    i.usual   := usual;
    addInsn(b, i);
  END BuildCondBr;

PROCEDURE InsnUsual(i: Insn): Usual = BEGIN RETURN i.usual END InsnUsual;

PROCEDURE InsnSetOnce(i: Insn) =
  BEGIN
    <* ASSERT i.op IN SET OF Op {Op.Load, Op.Store, Op.Call} *>
    i.once := TRUE;
  END InsnSetOnce;

PROCEDURE InsnOnce(i: Insn): BOOLEAN = BEGIN RETURN i.once END InsnOnce;

PROCEDURE BuildRet(b: Block; value: Value) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Ret;
    IF value # NIL THEN
      i.operands := NEW(REF ARRAY OF Value, 1);
      i.operands[0] := value;
    END;
    addInsn(b, i);
  END BuildRet;

PROCEDURE BuildUnreachable(b: Block) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Unreachable;
    addInsn(b, i);
  END BuildUnreachable;

PROCEDURE BuildCall(b: Block; name: TEXT; callee: Proc;
                    READONLY args: ARRAY OF Value): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Call;
    i.callee := callee;
    i.operands := copyArgs(args);
    IF Kind(callee.result) # TypeKind.Void THEN
      i.result := makeResult(b, callee.result, name, i);
    END;
    addInsn(b, i);
    RETURN i.result;
  END BuildCall;

(*-------------------------------------------------- Object / RTTI builders *)

PROCEDURE BuildAlloca(b: Block;  name: TEXT;  type: T): Value =
  VAR i := NEW(Insn);  entry := b;
  BEGIN
    IF b = NIL THEN RETURN NIL END;
    i.op := Op.Alloca;
    i.targetType := type;
    i.extractIdx := 1;   (* count = 1 initially *)
    (* Hoist the alloca to the entry block.  A fixed-size alloca depends only on
       its type, so it is safe to define once at function entry — and necessary:
       an alloca left in a loop body reserves fresh stack on EVERY iteration
       (LLVM does not reclaim it until the function returns), overflowing the
       stack in long-running loops (p227: a ~4M-iteration loop with per-body
       temps SIGSEGV'd).  Stores/loads through the pointer stay in place; only
       the stack reservation moves.  Prepend so it precedes the entry block's
       terminator. *)
    IF b.proc # NIL AND b.proc.items.size() > 0
       AND ISTYPE(b.proc.items.get(0), Block) THEN
      entry := NARROW(b.proc.items.get(0), Block);
    END;
    i.result := makeResult(entry, TPtr(type), name, i);
    i.srcLine := currentSrcLine;
    i.block := entry;
    entry.insns.addlo(i);
    RETURN i.result;
  END BuildAlloca;

PROCEDURE BuildAllocaDyn(b: Block;  name: TEXT;  byteCount: Value): Value =
  VAR i    := NEW(Insn);
      ops  := NEW(REF ARRAY OF Value, 1);
  BEGIN
    IF b = NIL THEN RETURN NIL END;
    ops[0]       := byteCount;
    i.op         := Op.AllocaDyn;
    i.operands   := ops;
    i.result     := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildAllocaDyn;

PROCEDURE AllocaSetCount(v: Value;  count: INTEGER) =
  (* v must be the result of BuildAlloca.  Patches extractIdx to the new count. *)
  BEGIN
    IF v = NIL OR v.insn = NIL OR v.insn.op # Op.Alloca THEN RETURN END;
    v.insn.extractIdx := MAX(1, count);
  END AllocaSetCount;

PROCEDURE BuildGcLoad(b: Block;  name: TEXT;  slot: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
    slotT := slot.type;
    eltT  : T := NIL;
  BEGIN
    <* ASSERT slotT # NIL AND Kind(slotT) = TypeKind.GcSlot,
       "BuildGcLoad: operand must be gc_slot" *>
    eltT := EltType(slotT);
    i.op := Op.GcLoad;
    ops[0] := slot;
    i.operands := ops;
    i.result := makeResult(b, TGcRef(eltT), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildGcLoad;

PROCEDURE BuildGcDirty(b: Block;  container: Value) =
  VAR
    i   := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.GcDirty;
    ops[0] := container;
    i.operands := ops;
    addInsn(b, i);
  END BuildGcDirty;

PROCEDURE BuildGcLoadBlock(b: Block;  dst: Value;  n: Value;
                           map: GcMapBytes;  stride: INTEGER) =
  VAR
    i   := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT dst # NIL AND map # NIL AND NUMBER(map^) > 0 *>
    IF n = NIL THEN n := ConstInt(TI(Target.Integer.size), 1) END;
    i.op := Op.GcLoadBlock;
    ops[0] := dst;
    ops[1] := n;
    i.operands := ops;
    i.blockMap := map;
    i.blockStride := stride;
    addInsn(b, i);
  END BuildGcLoadBlock;

PROCEDURE BuildGcStore(b: Block;  slot: Value;  value: Value;
                        container: Value := NIL) =
  VAR
    i    := NEW(Insn);
    nOps := 2 + (ORD(container # NIL));
    ops  := NEW(REF ARRAY OF Value, nOps);
  BEGIN
    <* ASSERT Kind(slot.type) = TypeKind.GcSlot,
       "BuildGcStore: slot operand must be gc_slot" *>
    i.op := Op.GcStore;
    (* ops[0]=value, ops[1]=slot — consistent with Store.
       ops[2]=container (the heap object), present only when non-NIL. *)
    ops[0] := value;
    ops[1] := slot;
    IF container # NIL THEN ops[2] := container END;
    i.operands := ops;
    addInsn(b, i);
  END BuildGcStore;

PROCEDURE BuildArrayElemAddr(b: Block;  name: TEXT;
                             arr: Value;  idx: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
    arrT := arr.type;
    arrayT: T := NIL;
    eltT:   T := NIL;
  BEGIN
    <* ASSERT arrT # NIL, "BuildArrayElemAddr: arr has no type" *>
    (* Accept either `ptr FixedArray` (alloca'd local) or a FixedArray
       value (e.g., VAR-mode formal whose value already represents the
       address). *)
    IF Kind(arrT) = TypeKind.Ptr THEN
      arrayT := arrT.elt;
    ELSE
      arrayT := arrT;
    END;
    <* ASSERT Kind(arrayT) = TypeKind.FixedArray,
       "BuildArrayElemAddr: arr must be FixedArray or ptr FixedArray" *>
    eltT := arrayT.elt;
    i.op := Op.ArrayElemAddr;
    ops[0] := arr;
    ops[1] := idx;
    i.operands := ops;
    i.result := makeResult(b, TPtr(eltT), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildArrayElemAddr;

PROCEDURE BuildNew(b: Block;  name: TEXT;  cell: Value;  kind: AllocKind;
                   uid: INTEGER;  t: T): Value =
  VAR i := NEW(Insn);  ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    <* ASSERT kind < AllocKind.TracedArray *>
    i.op := Op.New;
    i.allocKind := kind;  i.typeUid := uid;
    ops[0] := cell;  i.operands := ops;
    i.result := makeResult(b, t, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildNew;


PROCEDURE TypeTestOperands(v, cell: Value;  test: TypeTest): REF ARRAY OF Value =
  VAR ops: REF ARRAY OF Value;
  BEGIN
    IF test = TypeTest.Null THEN
      <* ASSERT cell = NIL *>
      ops := NEW(REF ARRAY OF Value, 1);
    ELSE
      <* ASSERT cell # NIL *>
      ops := NEW(REF ARRAY OF Value, 2);  ops[1] := cell;
    END;
    ops[0] := v;
    RETURN ops;
  END TypeTestOperands;

PROCEDURE BuildIstype(b: Block;  name: TEXT;  v, cell: Value;
                      test: TypeTest;  uid: INTEGER): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Istype;
    i.typeTest := test;  i.typeUid := uid;
    i.operands := TypeTestOperands(v, cell, test);
    i.result := makeResult(b, TI1(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildIstype;

PROCEDURE BuildNarrow(b: Block;  name: TEXT;  v, cell: Value;
                      test: TypeTest;  uid, code, line: INTEGER;  t: T): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Narrow;
    i.typeTest := test;  i.typeUid := uid;
    i.checkCode := code;  i.srcLine := line;
    i.operands := TypeTestOperands(v, cell, test);
    i.result := makeResult(b, t, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildNarrow;

PROCEDURE BuildTypecase(b: Block;  value: Value;
                        clauses: REF ARRAY OF TypecaseClause) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
    sawElse := FALSE;
  BEGIN
    i.op := Op.Typecase;
    ops[0] := value;
    i.operands := ops;
    FOR k := 0 TO LAST(clauses^) DO
      IF clauses[k].isElse THEN sawElse := TRUE END;
    END;
    <* ASSERT sawElse, "BuildTypecase: ELSE clause is mandatory" *>
    i.typecaseClauses := clauses;
    addInsn(b, i);
  END BuildTypecase;

PROCEDURE BuildCase(b: Block;  value: Value;  selMin, selMax: INTEGER;
                    default: Block;  cases: REF ARRAY OF CaseLabel) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    <* ASSERT default # NIL AND cases # NIL *>
    FOR k := 0 TO LAST(cases^) DO
      <* ASSERT cases[k].lo <= cases[k].hi AND cases[k].block # NIL *>
      <* ASSERT k = 0 OR cases[k-1].hi < cases[k].lo *>
    END;
    i.op := Op.Case;
    ops[0] := value;
    i.operands := ops;
    i.br0Tgt := default;
    i.caseLabels := cases;
    i.caseMin := selMin;
    i.caseMax := selMax;
    addInsn(b, i);
  END BuildCase;

(*--------------------------------------------------- EH builders / control *)

PROCEDURE BuildInvoke(b: Block;  name: TEXT;  callee: Proc;
                      READONLY args: ARRAY OF Value;
                      normalBlock: Block;  unwindBlock: Block): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op      := Op.Invoke;
    i.callee  := callee;
    i.operands := copyArgs(args);
    i.br0Tgt  := normalBlock;
    i.br1Tgt  := unwindBlock;
    IF callee.result # NIL AND Kind(callee.result) # TypeKind.Void THEN
      i.result := makeResult(b, callee.result, name, i);
    END;
    addInsn(b, i);
    RETURN i.result;
  END BuildInvoke;

PROCEDURE BuildLandingPad(b: Block;  name: TEXT;  isCleanup: BOOLEAN): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op        := Op.LandingPad;
    i.isCleanup := isCleanup;
    i.result    := makeResult(b, TLandingPad(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildLandingPad;

PROCEDURE BuildExtractValue(b: Block;  name: TEXT;
                             aggregate: Value;  idx: INTEGER): Value =
  VAR
    i    := NEW(Insn);
    ops  := NEW(REF ARRAY OF Value, 1);
    aggT := aggregate.type;
    fldT : T;
  BEGIN
    <* ASSERT aggT # NIL AND Kind(aggT) = TypeKind.Struct,
       "BuildExtractValue: aggregate must have Struct type" *>
    fldT := StructField(aggT, idx).type;
    i.op         := Op.ExtractValue;
    i.extractIdx := idx;
    ops[0]       := aggregate;
    i.operands   := ops;
    i.result     := makeResult(b, fldT, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildExtractValue;

PROCEDURE BuildResume(b: Block;  lp: Value) =
  VAR
    i   := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op       := Op.Resume;
    ops[0]     := lp;
    i.operands := ops;
    addInsn(b, i);
  END BuildResume;

PROCEDURE BuildPtrAdd(b: Block;  name: TEXT;  base: Value;  idx: INTEGER): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op         := Op.PtrAdd;
    i.operands   := NEW(REF ARRAY OF Value, 1);
    i.operands[0] := base;
    i.extractIdx := idx;   (* reuse extractIdx for the constant index *)
    (* Byte arithmetic yields an opaque pointer; element type is unknown. *)
    i.result     := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildPtrAdd;

PROCEDURE BuildFieldAddr(b: Block;  name: TEXT;  base: Value;  off: INTEGER;
                         in: FieldIn;  uid, index: INTEGER;  fieldName: TEXT;
                         fieldT: T): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op          := Op.FieldAddr;
    i.operands    := NEW(REF ARRAY OF Value, 1);
    i.operands[0] := base;
    i.extractIdx  := off;
    i.fieldIn     := in;
    i.typeUid     := uid;
    i.fieldIndex  := index;
    i.selector    := fieldName;
    i.targetType  := fieldT;
    (* a ptr, as ptr.add's: the lowerings treat the two alike *)
    i.result      := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    IF fieldT = NIL THEN RETURN i.result END;
    RETURN RetypeValue(i.result, TPtr(fieldT));
  END BuildFieldAddr;

PROCEDURE SetAddrSlot(addr: Value;  kind: SlotKind;  uid: INTEGER) =
  VAR i: Insn;
  BEGIN
    IF addr = NIL THEN RETURN END;
    i := ValueDefInsn(addr);
    IF i = NIL OR NOT i.op IN SET OF Op {Op.FieldAddr, Op.ArrayElemAddr,
                                         Op.OpenArrayElemAddr} THEN
      RETURN;
    END;
    i.slotKind := kind;
    IF kind = SlotKind.Ref THEN i.slotUid := uid ELSE i.slotUid := 0 END;
  END SetAddrSlot;

PROCEDURE InsnSlotKind(i: Insn): SlotKind = BEGIN RETURN i.slotKind END InsnSlotKind;
PROCEDURE InsnSlotUid(i: Insn): INTEGER = BEGIN RETURN i.slotUid END InsnSlotUid;

PROCEDURE InsnFieldIn(i: Insn): FieldIn = BEGIN RETURN i.fieldIn END InsnFieldIn;
PROCEDURE InsnFieldIndex(i: Insn): INTEGER =
  BEGIN RETURN i.fieldIndex END InsnFieldIndex;
PROCEDURE InsnFieldName(i: Insn): TEXT = BEGIN RETURN i.selector END InsnFieldName;

PROCEDURE BuildPtrAddDyn(b: Block;  name: TEXT;  base, offset: Value): Value =
  VAR i := NEW(Insn);
      ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := Op.PtrAddDyn;
    ops[0] := base;
    ops[1] := offset;
    i.operands := ops;
    i.result   := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildPtrAddDyn;

PROCEDURE BuildCallIndirect(b: Block;  name: TEXT;  fn: Value;  rtype: T;
                             READONLY args: ARRAY OF Value;
                             cc := CallingConvention.M3;
                             modes: REF ARRAY OF ParamMode := NIL): Value =
  VAR
    i    := NEW(Insn);
    nOps := 1 + NUMBER(args);
    ops  := NEW(REF ARRAY OF Value, nOps);
  BEGIN
    i.op       := Op.CallIndirect;
    i.callConv := cc;
    <* ASSERT modes = NIL OR NUMBER(modes^) = NUMBER(args) *>
    i.argModes := modes;
    ops[0]     := fn;    (* ops[0] = function pointer *)
    FOR k := 0 TO NUMBER(args) - 1 DO ops[1 + k] := args[k] END;
    i.operands  := ops;
    i.targetType := rtype;   (* return type stored in targetType *)
    IF rtype # NIL AND Kind(rtype) # TypeKind.Void THEN
      i.result := makeResult(b, rtype, name, i);
    END;
    addInsn(b, i);
    RETURN i.result;
  END BuildCallIndirect;

PROCEDURE BuildRaise(b: Block;  exc: ExcDesc;  arg: Value;  line: INTEGER) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Raise;
    i.exc := exc;
    i.srcLine := line;
    IF arg = NIL THEN
      i.operands := NEW(REF ARRAY OF Value, 0);
    ELSE
      i.operands := NEW(REF ARRAY OF Value, 1);
      i.operands[0] := arg;
    END;
    addInsn(b, i);
  END BuildRaise;

PROCEDURE BuildUnwindTo(b: Block;  target: Block;
                        READONLY args: ARRAY OF Value) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.UnwindTo;
    i.br0Tgt  := target;
    i.br0Args := copyArgs(args);
    addInsn(b, i);
  END BuildUnwindTo;

PROCEDURE BuildHandlerActivation(b: Block;  name: TEXT): Value =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.HandlerActivation;
    i.result := makeResult(b, TPtr(TVoid()), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildHandlerActivation;

PROCEDURE BlockTakeInsns(b: Block): REF ARRAY OF Insn =
  VAR n := b.insns.size();  r := NEW(REF ARRAY OF Insn, n);
  BEGIN
    FOR k := 0 TO n - 1 DO r[k] := b.insns.get(k) END;
    b.insns := NEW(RefSeq.T).init();
    RETURN r;
  END BlockTakeInsns;

PROCEDURE BlockAppendInsn(b: Block;  i: Insn) =
  BEGIN
    i.block := b;
    b.insns.addhi(i);
  END BlockAppendInsn;

PROCEDURE InsnMakeInvoke(i: Insn;  normal, unwind: Block) =
  BEGIN
    CASE i.op OF
    | Op.Call         => i.op := Op.Invoke;
    | Op.CallIndirect => i.op := Op.InvokeIndirect;
    ELSE <* ASSERT FALSE *>
    END;
    i.br0Tgt := normal;
    i.br1Tgt := unwind;
  END InsnMakeInvoke;

PROCEDURE InsnMakeCopy(i: Insn;  v: Value) =
  BEGIN
    i.op := Op.Convert;
    i.operands := NEW(REF ARRAY OF Value, 1);
    i.operands[0] := v;
    i.targetType := i.result.type;
  END InsnMakeCopy;

PROCEDURE InsnDropReadBarrier(i: Insn) =
  BEGIN
    <* ASSERT InsnHasReadBarrier(i) *>
    IF i.op = Op.GcLoad THEN
      i.op := Op.Load;
      i.unbarriered := TRUE;
    ELSE
      i.atomicBarrier := BarrierDecision.None;
    END;
  END InsnDropReadBarrier;

PROCEDURE InsnHasReadBarrier(i: Insn): BOOLEAN =
  BEGIN
    (* the front end decides for every atomic read of a traced reference; the
       verifier rejects one that is undecided *)
    <* ASSERT NOT (i.op = Op.AtomicLoad OR i.op = Op.AtomicRMW)
              OR i.atomicBarrier # BarrierDecision.Undecided
              OR Kind(i.result.type) # TypeKind.GcRef,
       "atomic read of a gc_ref with no read-barrier decision" *>
    RETURN i.op = Op.GcLoad
        OR (i.op = Op.AtomicLoad OR i.op = Op.AtomicRMW)
           AND i.atomicBarrier = BarrierDecision.Read;
  END InsnHasReadBarrier;

PROCEDURE BlockParamsToLoads(b: Block;  READONLY slots: ARRAY OF Value) =
  VAR old := b.insns;  i: Insn;  v: Value;
  BEGIN
    IF b.paramValues = NIL THEN RETURN END;
    <* ASSERT NUMBER(slots) = NUMBER(b.paramValues^) *>
    b.insns := NEW(RefSeq.T).init();
    FOR k := 0 TO LAST(b.paramValues^) DO
      v := b.paramValues[k];
      i := NEW(Insn, op := Op.Load, block := b, result := v);
      i.operands := NEW(REF ARRAY OF Value, 1);
      i.operands[0] := slots[k];
      v.vKind := ValueKind.InsnResult;
      v.insn := i;
      b.insns.addhi(i);
    END;
    FOR k := 0 TO old.size() - 1 DO b.insns.addhi(old.get(k)) END;
    b.params := NIL;
    b.paramValues := NIL;
  END BlockParamsToLoads;

PROCEDURE ValueBlock(v: Value): Block =
  BEGIN
    CASE v.vKind OF
    | ValueKind.InsnResult => IF v.insn # NIL THEN RETURN v.insn.block END;
    | ValueKind.BlockParam => RETURN v.block;
    ELSE
    END;
    RETURN NIL;
  END ValueBlock;

PROCEDURE ValueProc(v: Value): Proc = BEGIN RETURN v.proc END ValueProc;
PROCEDURE ValueParam(v: Value): INTEGER = BEGIN RETURN v.paramIdx END ValueParam;

PROCEDURE ValueOrigin(v: Value): Value =
  BEGIN
    CASE v.vKind OF
    | ValueKind.InsnResult =>
        IF v.insn # NIL AND v.insn.result # NIL THEN RETURN v.insn.result END;
    | ValueKind.Param =>
        IF v.proc # NIL THEN RETURN v.proc.paramValues[v.paramIdx] END;
    | ValueKind.BlockParam =>
        IF v.block.paramValues # NIL THEN
          RETURN v.block.paramValues[v.bparamIdx];
        END;
    ELSE
    END;
    RETURN v;
  END ValueOrigin;

PROCEDURE ValueNote(v: Value): REFANY = BEGIN RETURN v.note END ValueNote;
PROCEDURE SetValueNote(v: Value;  note: REFANY) = BEGIN v.note := note END SetValueNote;

PROCEDURE InsnUseCount(i: Insn): INTEGER =
  VAR n := 0;
  BEGIN
    IF i.operands # NIL THEN INC(n, NUMBER(i.operands^)) END;
    IF i.br0Args # NIL THEN INC(n, NUMBER(i.br0Args^)) END;
    IF i.br1Args # NIL THEN INC(n, NUMBER(i.br1Args^)) END;
    RETURN n;
  END InsnUseCount;

(* The array that holds i's use k, and k's index in it. *)
PROCEDURE UseSlot(i: Insn;  VAR k: INTEGER): REF ARRAY OF Value =
  BEGIN
    IF i.operands # NIL THEN
      IF k < NUMBER(i.operands^) THEN RETURN i.operands END;
      DEC(k, NUMBER(i.operands^));
    END;
    IF i.br0Args # NIL THEN
      IF k < NUMBER(i.br0Args^) THEN RETURN i.br0Args END;
      DEC(k, NUMBER(i.br0Args^));
    END;
    <* ASSERT i.br1Args # NIL AND k < NUMBER(i.br1Args^) *>
    RETURN i.br1Args;
  END UseSlot;

PROCEDURE InsnUse(i: Insn;  k: INTEGER): Value =
  VAR a := UseSlot(i, k);
  BEGIN
    RETURN a[k];
  END InsnUse;

PROCEDURE InsnSetUse(i: Insn;  k: INTEGER;  v: Value) =
  VAR a := UseSlot(i, k);
  BEGIN
    a[k] := v;
  END InsnSetUse;

PROCEDURE BlockTargets(b: Block): REF ARRAY OF Block =
  VAR n := b.insns.size();  i: Insn;  r: REF ARRAY OF Block;
  BEGIN
    IF n > 0 THEN
      i := b.insns.get(n - 1);
      CASE i.op OF
      | Op.Br, Op.UnwindTo =>
          r := NEW(REF ARRAY OF Block, 1);
          r[0] := i.br0Tgt;
          RETURN r;
      | Op.CondBr, Op.Invoke, Op.InvokeIndirect =>
          r := NEW(REF ARRAY OF Block, 2);
          r[0] := i.br0Tgt;  r[1] := i.br1Tgt;
          RETURN r;
      | Op.Typecase =>
          r := NEW(REF ARRAY OF Block, NUMBER(i.typecaseClauses^));
          FOR k := 0 TO LAST(r^) DO r[k] := i.typecaseClauses[k].block END;
          RETURN r;
      | Op.Case =>
          r := NEW(REF ARRAY OF Block, NUMBER(i.caseLabels^) + 1);
          FOR k := 0 TO LAST(r^) - 1 DO r[k] := i.caseLabels[k].block END;
          r[LAST(r^)] := i.br0Tgt;
          RETURN r;
      ELSE
      END;
    END;
    RETURN NEW(REF ARRAY OF Block, 0);
  END BlockTargets;

PROCEDURE SameConst(u, v: Value): BOOLEAN =
  BEGIN
    IF u.vKind # v.vKind THEN RETURN FALSE END;
    CASE u.vKind OF
    | ValueKind.ConstInt => RETURN TInt.EQ(u.tVal, v.tVal);
    | ValueKind.GlobalRef, ValueKind.StructFieldRef =>
        RETURN u.structOff = v.structOff
           AND u.name # NIL AND v.name # NIL AND Text.Equal(u.name, v.name);
    ELSE RETURN FALSE;
    END;
  END SameConst;

PROCEDURE ProcOrderBlocks(p: Proc;  READONLY order: ARRAY OF INTEGER) =
  VAR old := p.items;  seen := NEW(REF ARRAY OF BOOLEAN, old.size());
  BEGIN
    <* ASSERT NUMBER(order) = old.size() AND order[0] = 0 *>
    FOR k := 0 TO LAST(seen^) DO seen[k] := FALSE END;
    p.items := NEW(RefSeq.T).init(old.size());
    FOR k := 0 TO LAST(order) DO
      <* ASSERT NOT seen[order[k]] *>
      seen[order[k]] := TRUE;
      p.items.addhi(old.get(order[k]));
    END;
  END ProcOrderBlocks;

PROCEDURE ProcRemoveBlock(p: Proc;  b: Block) =
  VAR old := p.items;
  BEGIN
    <* ASSERT b.proc = p *>
    p.items := NEW(RefSeq.T).init(old.size());
    FOR k := 0 TO old.size() - 1 DO
      IF old.get(k) # b THEN p.items.addhi(old.get(k)) END;
    END;
    b.proc := NIL;
  END ProcRemoveBlock;

PROCEDURE ProcMoveScope(s: Scope;  from, to: Proc) =
  VAR old := from.scopes;  t: Scope;
  BEGIN
    <* ASSERT s.index > 0 AND old.get(s.index) = s *>
    from.scopes := NEW(RefSeq.T).init(old.size());
    FOR k := 0 TO old.size() - 1 DO
      t := old.get(k);
      IF t # s THEN
        t.index := from.scopes.size();
        from.scopes.addhi(t);
      END;
    END;
    s.index := to.scopes.size();
    to.scopes.addhi(s);
  END ProcMoveScope;

PROCEDURE ScopeSetParent(s, parent: Scope) =
  BEGIN
    s.parent := parent;
  END ScopeSetParent;

PROCEDURE ProcInheritNames(q, p: Proc) =
  BEGIN
    q.nameCounter := MAX(q.nameCounter, p.nameCounter);
  END ProcInheritNames;

PROCEDURE ProcClearScopes(p: Proc) =
  VAR root := ProcScope(p);
  BEGIN
    FOR k := 0 TO p.items.size() - 1 DO
      NARROW(p.items.get(k), Block).scope := NIL;
    END;
    p.scopes := NEW(RefSeq.T).init();
    p.scopes.addhi(root);
  END ProcClearScopes;

PROCEDURE BuildEndFinally(b: Block) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.EndFinally;
    addInsn(b, i);
  END BuildEndFinally;

PROCEDURE BuildRetThroughEnvelope(b: Block;  value: Value) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.RetThroughEnvelope;
    IF value # NIL THEN
      i.operands := NEW(REF ARRAY OF Value, 1);
      i.operands[0] := value;
    END;
    addInsn(b, i);
  END BuildRetThroughEnvelope;

(*-------------------------------------- Open arrays / runtime-check builders *)

PROCEDURE NoteDope(ptr: Value;  READONLY contents: ARRAY OF Value) =
  BEGIN
    ptr.dope  := NEW (REF ARRAY OF Value, NUMBER (contents));
    ptr.dope^ := contents;
  END NoteDope;

PROCEDURE KnownDope(ptr: Value): REF ARRAY OF Value =
  BEGIN
    RETURN ptr.dope;
  END KnownDope;

PROCEDURE DopeOf(oa: Value): REF ARRAY OF Value =
  (* The contents of the dope oa, an open array, if it was loaded from one
     that NoteDope knows. *)
  VAR d: REF ARRAY OF Value;
  BEGIN
    IF oa.vKind # ValueKind.InsnResult OR oa.insn = NIL
       OR oa.insn.op # Op.Load THEN RETURN NIL END;
    d := oa.insn.operands[0].dope;
    IF d # NIL AND NUMBER (d^) # oa.type.openArrayRank + 1 THEN RETURN NIL END;
    RETURN d;
  END DopeOf;

PROCEDURE BuildOpenArraySize(b: Block;  name: TEXT;
                             oa: Value;  dim: INTEGER): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
    dimVal := ConstInt(TI(Target.Integer.size), dim);
  BEGIN
    <* ASSERT Kind(oa.type) = TypeKind.OpenArray,
       "BuildOpenArraySize: operand must be openarray" *>
    <* ASSERT 0 <= dim AND dim < oa.type.openArrayRank,
       "BuildOpenArraySize: dim out of range" *>
    VAR d := DopeOf (oa); BEGIN
      IF d # NIL THEN RETURN d[dim + 1] END;
    END;
    i.op := Op.OpenArraySize;
    ops[0] := oa;
    ops[1] := dimVal;
    i.operands := ops;
    i.result := makeResult(b, TI(Target.Integer.size), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildOpenArraySize;

PROCEDURE BuildOpenArrayElemAddr(b: Block;  name: TEXT;
                                 oa: Value;
                                 READONLY indices: ARRAY OF Value): Value =
  VAR
    i := NEW(Insn);
    nIdx := NUMBER(indices);
    ops := NEW(REF ARRAY OF Value, 1 + nIdx);
  BEGIN
    <* ASSERT Kind(oa.type) = TypeKind.OpenArray,
       "BuildOpenArrayElemAddr: operand must be openarray" *>
    <* ASSERT nIdx = oa.type.openArrayRank,
       "BuildOpenArrayElemAddr: index count must equal rank" *>
    VAR d := DopeOf (oa);  t := oa.type.elt;  a: Value;  zero := TRUE; BEGIN
      IF d # NIL THEN
        FOR k := 0 TO nIdx - 1 DO
          zero := zero AND indices[k].vKind = ValueKind.ConstInt
                  AND indices[k].intVal = 0;
        END;
        IF zero THEN RETURN RetypeValue (d[0], TPtr (t)) END;
        FOR k := nIdx TO 1 BY -1 DO t := TFixedArray (d[k].intVal, t) END;
        a := RetypeValue (d[0], TPtr (t));
        FOR k := 0 TO nIdx - 1 DO
          a := BuildArrayElemAddr (b, "", a, indices[k]);
        END;
        RETURN a;
      END;
    END;
    i.op := Op.OpenArrayElemAddr;
    ops[0] := oa;
    FOR k := 0 TO nIdx - 1 DO ops[1 + k] := indices[k] END;
    i.operands := ops;
    i.result := makeResult(b, TPtr(oa.type.elt), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildOpenArrayElemAddr;

PROCEDURE BuildSubscriptCheck(b: Block;  idx, bound: Value;
                              code, line: INTEGER) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := Op.SubscriptCheck;
    i.checkCode := code;  i.srcLine := line;
    ops[0] := idx; ops[1] := bound;
    i.operands := ops;
    addInsn(b, i);
  END BuildSubscriptCheck;

PROCEDURE BuildShapeCheck(b: Block;  n, m: Value;  code, line: INTEGER) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    i.op := Op.ShapeCheck;
    i.checkCode := code;  i.srcLine := line;
    ops[0] := n;  ops[1] := m;
    i.operands := ops;
    addInsn(b, i);
  END BuildShapeCheck;

PROCEDURE BuildFault(b: Block;  code, line: INTEGER) =
  VAR i := NEW(Insn);
  BEGIN
    i.op := Op.Fault;
    i.checkCode := code;  i.srcLine := line;
    i.operands := NEW(REF ARRAY OF Value, 0);
    addInsn(b, i);
  END BuildFault;

PROCEDURE InsnCallConv(i: Insn): CallingConvention =
  BEGIN RETURN i.callConv END InsnCallConv;

PROCEDURE InsnArgMode(i: Insn;  k: INTEGER): ParamMode =
  BEGIN
    IF i.argModes = NIL THEN RETURN ParamMode.ByValue END;
    RETURN i.argModes[k];
  END InsnArgMode;

PROCEDURE BuildCovCount(b: Block;  table: Value;  off: INTEGER) =
  VAR i := NEW(Insn);  ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.CovCount;
    i.checkCode := off;
    ops[0] := table;
    i.operands := ops;
    addInsn(b, i);
  END BuildCovCount;

PROCEDURE BuildCovRegister(b: Block;  table: Value) =
  VAR i := NEW(Insn);  ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.CovRegister;
    ops[0] := table;
    i.operands := ops;
    addInsn(b, i);
  END BuildCovRegister;

PROCEDURE InsnNilNeed(i: Insn): NilNeed =
  BEGIN RETURN i.nilNeed END InsnNilNeed;

PROCEDURE BuildNilCheck(b: Block;  ref: Value;  code, line: INTEGER;
                        need := NilNeed.Always) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.NilCheck;
    i.nilNeed := need;
    i.checkCode := code;  i.srcLine := line;
    ops[0] := ref;
    i.operands := ops;
    addInsn(b, i);
  END BuildNilCheck;

PROCEDURE BuildRangeCheck(b: Block;  value, lo, hi: Value;
                          code, line: INTEGER;  unsigned := FALSE) =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 3);
  BEGIN
    i.op := Op.RangeCheck;
    i.checkCode := code;  i.srcLine := line;  i.checkUnsigned := unsigned;
    ops[0] := value;  ops[1] := lo;  ops[2] := hi;
    i.operands := ops;
    addInsn(b, i);
  END BuildRangeCheck;

(*--------------------------------------------- Conversion / set builders *)

PROCEDURE BuildConvert(b: Block;  name: TEXT;
                       value: Value;  targetType: T): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    i.op := Op.Convert;
    i.targetType := targetType;
    ops[0] := value;
    i.operands := ops;
    i.result := makeResult(b, targetType, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildConvert;

PROCEDURE buildSetBin(b: Block;  op: Op;  name: TEXT;  x, y: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT Equal(x.type, y.type),
       "set binary op: operand type mismatch" *>
    <* ASSERT IsSetRep(x.type),
       "set binary op: operands must have set type" *>
    i.op := op;
    ops[0] := x;  ops[1] := y;
    i.operands := ops;
    i.result := makeResult(b, x.type, name, i);
    addInsn(b, i);
    RETURN i.result;
  END buildSetBin;

(* A set's representation: the integer iN m3front uses. *)
PROCEDURE IsSetRep(t: T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND t.kind IN SET OF TypeKind {
             TypeKind.IWide, TypeKind.I8, TypeKind.I16,
             TypeKind.I32, TypeKind.I64 };
  END IsSetRep;

PROCEDURE BuildSetSymDifference(b: Block;  name: TEXT;  x, y: Value): Value =
  BEGIN RETURN buildSetBin(b, Op.SetSymDifference, name, x, y) END BuildSetSymDifference;

PROCEDURE BuildSetSingleton(b: Block;  name: TEXT;  t: T;  elt: Value): Value =
  VAR i := NEW(Insn);  ops := NEW(REF ARRAY OF Value, 1);
  BEGIN
    <* ASSERT IsSetRep(t), "BuildSetSingleton: not a set type" *>
    i.op := Op.SetSingleton;
    i.targetType := t;
    ops[0] := elt;
    i.operands := ops;
    i.result := makeResult(b, t, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildSetSingleton;

PROCEDURE BuildSetRange(b: Block;  name: TEXT;  t: T;  lo, hi: Value): Value =
  VAR i := NEW(Insn);  ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT IsSetRep(t), "BuildSetRange: not a set type" *>
    i.op := Op.SetRange;
    i.targetType := t;
    ops[0] := lo;  ops[1] := hi;
    i.operands := ops;
    i.result := makeResult(b, t, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildSetRange;

PROCEDURE BuildSetUnion(b: Block;  name: TEXT;  x, y: Value): Value =
  BEGIN RETURN buildSetBin(b, Op.SetUnion, name, x, y) END BuildSetUnion;
PROCEDURE BuildSetIntersect(b: Block;  name: TEXT;  x, y: Value): Value =
  BEGIN RETURN buildSetBin(b, Op.SetIntersect, name, x, y) END BuildSetIntersect;
PROCEDURE BuildSetDifference(b: Block;  name: TEXT;  x, y: Value): Value =
  BEGIN RETURN buildSetBin(b, Op.SetDifference, name, x, y) END BuildSetDifference;

PROCEDURE BuildSetMember(b: Block;  name: TEXT;
                         set: Value;  elt: Value): Value =
  VAR
    i := NEW(Insn);
    ops := NEW(REF ARRAY OF Value, 2);
  BEGIN
    <* ASSERT IsSetRep(set.type),
       "BuildSetMember: first operand must be set" *>
    i.op := Op.SetMember;
    ops[0] := set;  ops[1] := elt;
    i.operands := ops;
    i.result := makeResult(b, TI1(), name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildSetMember;

PROCEDURE BuildOpenArrayNew(b: Block;  name: TEXT;  cell: Value;
                            traced: BOOLEAN;  uid: INTEGER;
                            READONLY sizes: ARRAY OF Value;  t: T): Value =
  VAR
    i    := NEW(Insn);
    n    := NUMBER(sizes);
    ops  := NEW(REF ARRAY OF Value, n + 1);
  BEGIN
    <* ASSERT n >= 1, "BuildOpenArrayNew: at least one size required" *>
    i.op := Op.OpenArrayNew;
    IF traced
      THEN i.allocKind := AllocKind.TracedArray;
      ELSE i.allocKind := AllocKind.UntracedArray;
    END;
    i.typeUid := uid;
    ops[0] := cell;
    FOR k := 0 TO n - 1 DO ops[k + 1] := sizes[k] END;
    i.operands := ops;
    i.result := makeResult(b, t, name, i);
    addInsn(b, i);
    RETURN i.result;
  END BuildOpenArrayNew;

PROCEDURE BlockIsTerminated(b: Block): BOOLEAN =
  VAR n := BlockInsnCount(b);  ri: Insn;
  BEGIN
    IF n = 0 THEN RETURN FALSE END;
    ri := BlockInsn(b, n-1);
    CASE ri.op OF
    | Op.Ret, Op.Br, Op.CondBr, Op.Unreachable, Op.Fault, Op.Raise,
      Op.UnwindTo, Op.RetThroughEnvelope, Op.EndFinally, Op.Typecase,
      Op.Case, Op.Resume, Op.Invoke, Op.InvokeIndirect =>
        RETURN TRUE;
    ELSE
      RETURN FALSE;
    END;
  END BlockIsTerminated;

BEGIN
END MSIR.
