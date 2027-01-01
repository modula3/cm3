(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRToC; the interface has the overview.  Sections, in order: fallback
   reasons; the unit's state; MSIR types as C types; names; the Lowerable
   checks; the unit (Lower) and its preamble and prototypes; the unit's
   data (segments as C structs, runtime records from M3RT); procedures
   (values, names, uses, declarations, blocks); instructions. *)

MODULE MSIRToC;

IMPORT MSIR, MSIRPrinter, MSIRRuntime, MSIROnce, MSIRLayout, MSIREHPlan, MSIROutline,
       CTarget, M3CG, M3ID, M3RT, Target, TInt, TWord, TextRefTbl, Text, Fmt, Wr,
       TextWr, Thread, Word, Stdio, RefSeq, RTParams;
FROM MSIR IMPORT Op, TypeKind, ValueKind;
FROM MSIRLayout IMPORT Seg, Item, Loc, CharsItem, BytesItem, ProcInfoItem,
     ModuleInfoItem, GlobalsItem, SpaceItem, ImportsItem, TypecellItem,
     BrandItem, MethodsItem, TypeLinkItem, RevItem, ExcItem, TextMethodsItem,
     TextLitItem, ConstArrayItem, TypecaseItem, HandlesItem, IsPtr,
     LinkMode, MethodMode, TK_Obj, TK_Array, Backing, SetBytes,
     IsFloat, IsWideSet, IsOddInt, OddIntBytes, IntBits, B, Size;

<*FATAL Wr.Failure, Thread.Alerted*>

CONST
  KindText = ARRAY TypeKind OF TEXT {
    "void", "i1", "i8", "i16", "i32", "i64", "iwide", "w8", "w16", "w32",
    "w64", "f32", "f64", "f128", "ptr", "gcref", "gcslot", "struct", "object",
    "openarray", "fixedarray", "enum" };

(*--------------------------------------------------------------- reasons *)

TYPE Why = OBJECT
    wr   : Wr.T;
    ok   := TRUE;
    mod  : TEXT;
    seen : TextRefTbl.T := NIL;
  END;

(* m cannot be lowered, for the reason what; say so once per reason. *)
PROCEDURE Fail (w: Why;  what: TEXT) =
  VAR r: REFANY;
  BEGIN
    IF w.seen = NIL THEN w.seen := NEW (TextRefTbl.Default).init () END;
    IF NOT w.seen.get (what, r) THEN
      EVAL w.seen.put (what, NIL);
      IF w.wr # NIL THEN
        Wr.PutText (w.wr, "msir-c: " & w.mod & " fallback: " & what & "\n");
      END;
    END;
    w.ok := FALSE;
  END Fail;

(*-------------------------------------------------------------- the unit *)

VAR
  (* State of one Lowerable or Lower call. *)
  mod      : MSIR.Module;
  modName  : TEXT;
  isIface  : BOOLEAN;
  lay      : MSIRLayout.T;
  srcFile  : TEXT;         (* the unit's source file, as a C string *)
  segName  : REF ARRAY OF TEXT;           (* per Seg.index *)
  memName  : REF ARRAY OF REF ARRAY OF TEXT;  (* per Seg.index, per item *)
  protos   : TextRefTbl.T;  (* C symbol -> TEXT, its prototype *)
  protoWr  : TextWr.T;      (* the prototypes, in order *)
  bodyWr   : TextWr.T;      (* the procedures *)
  usesFault : BOOLEAN;      (* m3_fault is called *)
  truncUsed: BOOLEAN;                          (* CTarget.CvtIntHelper *)
  roundUsed: ARRAY M3CG.ConvertOp OF BOOLEAN;  (* CTarget.RoundHelper *)
  rtUsed   : ARRAY RT OF BOOLEAN;
  nAsserts : INTEGER;

(*------------------------------------------------------------ C types *)

(* The C type of a value of MSIR type t held in a C local, or NIL if C has
   none in step 2: a scalar.  Integers have their width and MSIR's
   signedness; every pointer is ADDRESS. *)
PROCEDURE CType (t: MSIR.T): TEXT =
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    CASE MSIR.Kind (t) OF
    | TypeKind.I1 => RETURN "UINT8";
    | TypeKind.I8 => RETURN "INT8";
    | TypeKind.I16 => RETURN "INT16";
    | TypeKind.I32 => RETURN "INT32";
    | TypeKind.I64 => RETURN "INT64";
    | TypeKind.W8 => RETURN "UINT8";
    | TypeKind.W16 => RETURN "UINT16";
    | TypeKind.W32 => RETURN "UINT32";
    | TypeKind.W64 => RETURN "UINT64";
    | TypeKind.Enum =>
        CASE MSIR.BitWidth (t) OF
        | 8 => RETURN "UINT8";
        | 16 => RETURN "UINT16";
        | 32 => RETURN "UINT32";
        | 64 => RETURN "UINT64";
        ELSE RETURN NIL;
        END;
    | TypeKind.F32 => RETURN "REAL";
    | TypeKind.F64 => RETURN "LONGREAL";
    | TypeKind.F128 => RETURN "EXTENDED";
    | TypeKind.IWide =>
        (* an odd width (the i24 of BITS 24 FOR ...): the next width up,
           as MSIRToM3CG's MType, sign-extended from its width (OddVal);
           in memory, its OddIntBytes bytes *)
        IF IsWideSet (t) THEN RETURN NIL END;
        IF MSIR.BitWidth (t) < 32 THEN RETURN "INT32" END;
        RETURN "INT64";
    | TypeKind.Ptr, TypeKind.GcRef, TypeKind.GcSlot,
      TypeKind.Object => RETURN "ADDRESS";
    ELSE RETURN NIL;
    END;
  END CType;

(* The signed and unsigned C integer types of a width (i1's are a byte's). *)
PROCEDURE SType (bits: INTEGER): TEXT =
  BEGIN
    IF bits <= 8 THEN RETURN "INT8" END;
    IF bits <= 16 THEN RETURN "INT16" END;
    IF bits <= 32 THEN RETURN "INT32" END;
    RETURN "INT64";
  END SType;

PROCEDURE UType (bits: INTEGER): TEXT =
  BEGIN
    IF bits <= 8 THEN RETURN "UINT8" END;
    IF bits <= 16 THEN RETURN "UINT16" END;
    IF bits <= 32 THEN RETURN "UINT32" END;
    RETURN "UINT64";
  END UType;

(* The unsigned type arithmetic of a width is done in: no narrower than
   int, so that C's promotions never make it signed. *)
PROCEDURE AType (bits: INTEGER): TEXT =
  BEGIN
    IF bits <= 32 THEN RETURN "UINT32" END;
    RETURN "UINT64";
  END AType;

(* A value held in memory only, as its bytes: a record, a fixed array, an
   open array's dope, a set wider than a word. *)
PROCEDURE IsAgg (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND (MSIR.Kind (t) IN SET OF TypeKind {
             TypeKind.Struct, TypeKind.FixedArray, TypeKind.OpenArray }
             OR IsWideSet (t));
  END IsAgg;

(* The C types of INTEGER and of a word, and a word's size in bytes and
   bits (Setup): 32 or 64 bits, by the target.  LONGINT is INT64 on
   every target. *)
VAR IntC := "INT64";  WordC := "UINT64";  WordBytes := 8;  WordBits := 64;

(*--------------------------------------------------------------- names *)

(* A C identifier for the Modula-3 name n: not one a C unit must not
   declare (CTarget.ReplaceName). *)
PROCEDURE CName (n: TEXT): TEXT =
  VAR id := M3ID.Add (n);
  BEGIN
    CTarget.ReplaceName (id);
    RETURN M3ID.ToText (id);
  END CName;

(* The C name of a variable, formal or field n: CName's, and kept clear of
   the names the unit's preamble defines, its object-like macros (NaN,
   Infinity, NAN, INFINITY) and its helpers' and types' prefixes (m3_,
   M3_, T_), which a C local or member would shadow or a macro replace,
   and of the object-like macros of the C library's headers it includes:
   errno and NULL (Microsoft's <stddef.h>, for offsetof, defines errno as a
   call of _errno, so that a formal named errno became a function pointer);
   and of restrict, C99's keyword but not C++'s (CTarget's list is C++'s),
   for ex_seh's units, which are C (Juno-2's Editor.m3 has a restrict).
   M3C, which suffixes every local, did not need this. *)
PROCEDURE VarName (n: TEXT): TEXT =
  BEGIN
    IF Text.Equal (n, "NaN") OR Text.Equal (n, "Infinity")
       OR Text.Equal (n, "NAN") OR Text.Equal (n, "INFINITY")
       OR Text.Equal (n, "errno") OR Text.Equal (n, "NULL")
       OR Text.Equal (n, "restrict")
       OR HasPrefix (n, "m3_") OR HasPrefix (n, "M3_") OR HasPrefix (n, "T_") THEN
      RETURN "m3_" & n;
    END;
    RETURN CName (n);
  END VarName;

(* n with every character that cannot be in a C identifier made '_'. *)
PROCEDURE Ident (n: TEXT): TEXT =
  VAR buf := NEW (REF ARRAY OF CHAR, Text.Length (n));  c: CHAR;
  BEGIN
    FOR i := 0 TO Text.Length (n) - 1 DO
      c := Text.GetChar (n, i);
      IF NOT (c IN SET OF CHAR {'a'..'z', 'A'..'Z', '0'..'9', '_'}) THEN
        c := '_';
      END;
      buf[i] := c;
    END;
    RETURN Text.FromChars (buf^);
  END Ident;

PROCEDURE HasPrefix (t, p: TEXT): BOOLEAN =
  BEGIN
    RETURN Text.Length (t) >= Text.Length (p)
       AND Text.Equal (Text.Sub (t, 0, Text.Length (p)), p);
  END HasPrefix;

PROCEDURE HasSuffix (t, s: TEXT): BOOLEAN =
  VAR n := Text.Length (t);  k := Text.Length (s);
  BEGIN
    RETURN n >= k AND Text.Equal (Text.Sub (t, n - k), s);
  END HasSuffix;

(* The C name of procedure p, as M3C names the procedure MSIRToM3CG
   declares, so that lowered and fallen-back units link together. *)
PROCEDURE ProcSym (p: MSIR.Proc): TEXT =
  BEGIN
    RETURN CName (MSIRLayout.ProcSymbol (mod, p));
  END ProcSym;

(* A C string literal of t. *)
PROCEDURE CString (t: TEXT): TEXT =
  VAR wr := TextWr.New ();  c: CHAR;
  BEGIN
    Wr.PutChar (wr, '"');
    FOR i := 0 TO Text.Length (t) - 1 DO
      c := Text.GetChar (t, i);
      IF c = '"' OR c = '\\' THEN
        Wr.PutChar (wr, '\\');  Wr.PutChar (wr, c);
      ELSIF c < ' ' OR c > '~' OR c = '?' THEN
        Wr.PutText (wr, "\\" & Fmt.Pad (Fmt.Int (ORD (c), 8), 3, '0'));
      ELSE
        Wr.PutChar (wr, c);
      END;
    END;
    Wr.PutChar (wr, '"');
    RETURN TextWr.ToText (wr);
  END CString;

(* The body procedure of the unit, if it has one. *)
PROCEDURE BodyProc (): MSIR.Proc =
  VAR p: MSIR.Proc;  n: TEXT;
  BEGIN
    IF isIface THEN n := modName & "_I3" ELSE n := modName & "_M3" END;
    FOR i := 0 TO MSIR.ModuleProcCount (mod) - 1 DO
      p := MSIR.ModuleProc (mod, i);
      IF Text.Equal (MSIR.ProcName (p), n) AND MSIR.ProcBlockCount (p) > 0 THEN
        RETURN p;
      END;
    END;
    RETURN NIL;
  END BodyProc;

PROCEDURE BinderName (): TEXT =
  BEGIN
    IF isIface THEN RETURN modName & "_I3" ELSE RETURN modName & "_M3" END;
  END BinderName;

(*------------------------------------------------------------- checking *)

CONST
  Supported = SET OF Op {
    Op.Alloca, Op.AllocaDyn, Op.Load, Op.Store, Op.GcStore,
    Op.GcDirty, Op.GcLoadBlock,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR,
    Op.Select,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound,
    Op.ICmp, Op.FCmp,
    Op.Br, Op.CondBr, Op.Ret, Op.Unreachable, Op.Case, Op.Typecase,
    Op.Call, Op.CallIndirect,
    Op.Convert, Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc,
    Op.ZExt, Op.SExt, Op.INarrow,
    Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.OpenArraySize, Op.OpenArrayElemAddr,
    Op.NilCheck, Op.SubscriptCheck, Op.RangeCheck,  (* kept: KeepCheck *)
    Op.UnwindTo, Op.RetThroughEnvelope, Op.EndFinally,
    Op.HandlerActivation,  (* ex_frame only (Lowerable) *)
    Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetSymDifference,
    Op.SetMember, Op.SetSingleton, Op.SetRange,
    Op.AtomicFence, Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW,
    Op.AtomicCmpXchg,
    Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows };

(* The set ops (D19) on a multi-word set, whose result is one. *)
CONST SetOps = SET OF Op {
    Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetSymDifference,
    Op.SetSingleton, Op.SetRange };

PROCEDURE TypeText (t: MSIR.T): TEXT =
  BEGIN
    IF t = NIL THEN RETURN "void" END;
    IF MSIR.Kind (t) = TypeKind.IWide THEN
      IF IsWideSet (t) THEN RETURN "multi-word set" END;
      RETURN "odd-width integer";
    END;
    RETURN KindText[MSIR.Kind (t)];
  END TypeText;

(* Can C declare a parameter or result of type t? *)
PROCEDURE CheckSigType (w: Why;  what: TEXT;  t: MSIR.T;  ext := FALSE) =
  BEGIN
    IF t = NIL OR MSIR.Kind (t) = TypeKind.Void THEN RETURN END;
    IF ext AND ExtStruct (t) # NIL THEN RETURN END;
    IF CType (t) = NIL THEN Fail (w, what & " " & TypeText (t)) END;
  END CheckSigType;

(* A record a C function takes or returns by value (an <*EXTERNAL*>
   procedure's; #1539): its C struct, if every field is of a C scalar
   type or such a record, so that the C compiler passes it as C passes
   the C function's own struct (the ABI classifies by member type).  NIL
   if not. *)
PROCEDURE ExtStruct (t: MSIR.T): CStruct =
  VAR cs: CStruct;
  BEGIN
    IF NOT MSIR.IsRecord (t) THEN RETURN NIL END;
    cs := RecordStruct (t);
    IF cs = NIL OR NOT FullyTyped (cs) THEN RETURN NIL END;
    RETURN cs;
  END ExtStruct;

(* Does C pass cs as it passes the C function's own struct?  The ABIs
   (MSIRCAbi's) tell floating-point members from the rest, so a member C
   holds as bytes (an array, a set) must hold no float.  A packed float
   that is not aligned is one C has as bytes too. *)
PROCEDURE FullyTyped (cs: CStruct): BOOLEAN =
  BEGIN
    FOR k := 0 TO LAST (cs.mem^) DO
      WITH m = cs.mem[k] DO
        IF m.name # NIL AND m.size > 0 THEN
          IF m.inner # NIL THEN
            IF NOT FullyTyped (m.inner) THEN RETURN FALSE END;
          ELSIF m.elem # NIL THEN
            IF NOT FullyTyped (m.elem) THEN RETURN FALSE END;
          ELSIF m.ct = NIL AND NOT IsFloat (FieldAt (cs.t, k).type)
            AND HasFloat (FieldAt (cs.t, k).type) THEN
            RETURN FALSE;
          END;
        END;
      END;
    END;
    RETURN TRUE;
  END FullyTyped;

PROCEDURE HasFloat (t: MSIR.T): BOOLEAN =
  VAR held := MSIR.RecordBytes (t);
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    IF held # NIL THEN
      FOR k := 0 TO LAST (held^) DO
        IF HasFloat (held[k].type) THEN RETURN TRUE END;
      END;
      RETURN FALSE;
    END;
    CASE MSIR.Kind (t) OF
    | TypeKind.F32, TypeKind.F64, TypeKind.F128 => RETURN TRUE;
    | TypeKind.FixedArray => RETURN HasFloat (MSIR.FixedArrayElt (t));
    | TypeKind.Struct =>
        FOR k := 0 TO MSIR.StructFieldCount (t) - 1 DO
          IF HasFloat (MSIR.StructField (t, k).type) THEN RETURN TRUE END;
        END;
        RETURN FALSE;
    ELSE RETURN FALSE;
    END;
  END HasFloat;

(* The C type of a parameter or result of type t of p. *)
PROCEDURE SigCType (p: MSIR.Proc;  t: MSIR.T): TEXT =
  VAR cs: CStruct;
  BEGIN
    IF p # NIL AND MSIR.ProcIsExternal (p) THEN
      cs := ExtStruct (t);
      IF cs # NIL THEN RETURN cs.name END;
    END;
    RETURN SigInt (CType (t));
  END SigCType;

(* The C type a function type states for a parameter or result of C type
   ct.  An integer narrower than INTEGER as its own C type, unsigned if it
   is (CHAR, BOOLEAN, an enumeration, Word8 .. Word32 on a 64-bit target):
   C's conventions extend a narrow argument or result by the sign of its C
   type (below 32 bits on x86-64 and Apple arm64, below 64 on s390x), and
   an optimised C function trusts the extension, so a signed declaration
   gave C 0xFFFFFFFF for an unsigned char 255 (p470).  M3C declares them
   so too (the CG walk's Word8 .. Word32), and MSIRToLLVM marks them
   zeroext (MSIRCAbi.Extension).  An integer as wide as INTEGER, or wider,
   as the signed type of its width: no convention extends it, and that is
   where a procedure value's call, which states the argument values'
   types, can differ from the callee's formals in signedness alone (an
   INTEGER passed for a CARDINAL); C's function types tell them apart, and
   -fsanitize=function checks them on every call through a pointer.  A
   narrow argument already has its formal's type, so stating it as it is
   keeps those calls and the callee's definition in agreement. *)
PROCEDURE SigInt (ct: TEXT): TEXT =
  BEGIN
    IF ct = NIL THEN RETURN NIL END;
    IF Text.Equal (ct, "UINT64") THEN RETURN "INT64" END;
    IF Text.Equal (ct, "UINT32") AND Target.Integer.size <= 32 THEN
      RETURN "INT32";
    END;
    RETURN ct;
  END SigInt;

PROCEDURE CheckProcSig (w: Why;  p: MSIR.Proc) =
  VAR what := "";  ok := w.ok;
  BEGIN
    w.ok := TRUE;
    IF MSIR.ProcIsExternal (p) THEN what := "EXTERNAL " END;
    (* a record by value only for a C function declared, not defined
       (Modula-3 cannot define one: an EXTERNAL procedure has no body) *)
    WITH ext = MSIR.ProcIsExternal (p) AND MSIR.ProcBlockCount (p) = 0 DO
      CheckSigType (w, what & "result", MSIR.ProcResultType (p), ext);
      FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
        CheckSigType (w, what & "parameter", MSIR.ValueType (MSIR.ProcParam (p, k)), ext);
      END;
    END;
    (* one C declaration per symbol, if C can declare p *)
    IF NOT w.ok THEN
      RETURN;  (* w.ok stays FALSE *)
    END;
    w.ok := ok;
    IF MemOp (p) = Mem.None THEN
      VAR sym := ProcSym (p);  r: REFANY;  pt := ProtoText (p, sym);
      BEGIN
        IF protos.get (sym, r) THEN
          IF NOT Text.Equal (r, pt) THEN
            Fail (w, "two declarations of " & sym);
          END;
        ELSE
          EVAL protos.put (sym, pt);
        END;
      END;
    END;
  END CheckProcSig;

(* Is v, an operand of i, one C can take? *)
PROCEDURE CheckValue (w: Why;  v: MSIR.Value;  aggOk: BOOLEAN) =
  VAR t: MSIR.T;
  BEGIN
    IF v = NIL THEN RETURN END;
    t := MSIR.ValueType (v);
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt =>
        IF CType (t) = NIL AND NOT (IsWideSet (t) AND aggOk) THEN
          Fail (w, "constant " & TypeText (t));
        END;
        RETURN;
    | ValueKind.ConstFloat => RETURN;
    | ValueKind.ConstNil =>
        IF IsAgg (t) AND NOT aggOk THEN Fail (w, "constant aggregate") END;
        RETURN;
    | ValueKind.ConstProc =>
        CheckProcSig (w, MSIR.GetConstProc (v));
        RETURN;
    | ValueKind.ConstTextLit => RETURN;
    | ValueKind.ConstStruct, ValueKind.ConstAggArray =>
        Fail (w, "constant aggregate");  RETURN;
    | ValueKind.StructFieldRef, ValueKind.GlobalRef =>
        IF SymLoc (MSIR.ValueName (v)) = NIL THEN
          Fail (w, "symbol " & MSIR.ValueName (v));
        END;
        RETURN;
    | ValueKind.InsnResult =>
        IF MSIR.ValueDefInsn (v) = NIL THEN
          IF SymLoc (MSIR.ValueName (v)) = NIL THEN
            Fail (w, "symbol " & MSIR.ValueName (v));
          END;
          RETURN;
        END;
    | ValueKind.Param, ValueKind.BlockParam =>
    END;
    IF CType (t) = NIL AND NOT (IsAgg (t) AND aggOk) THEN
      Fail (w, "value " & TypeText (t));
    END;
  END CheckValue;

PROCEDURE CheckInsn (w: Why;  i: MSIR.Insn;  expanded: BOOLEAN) =
  VAR op := MSIR.InsnOp (i);  res := MSIR.InsnResult (i);  t: MSIR.T;
      a: INTEGER;
  BEGIN
    IF op IN Supported AND (expanded OR NOT MSIR.InsnHasReadBarrier (i)) THEN
      (* lowered as it is *)
    ELSIF NOT expanded AND MSIRRuntime.Expands (i) THEN
      CheckExpands (w, i);
    ELSE
      Fail (w, "op " & MSIRPrinter.OpText (op));
      RETURN;
    END;
    IF res # NIL AND op # Op.Alloca THEN
      t := MSIR.ValueType (res);
      IF CType (t) = NIL
         AND NOT (IsAgg (t) AND op = Op.Load AND Size (t, a) >= 0)
         AND NOT (IsWideSet (t) AND op IN SetOps)
         AND NOT (op = Op.Call AND MSIR.ProcIsExternal (MSIR.InsnCallee (i))
                  AND ExtStruct (t) # NIL) THEN
        Fail (w, MSIRPrinter.OpText (op) & " result " & TypeText (t));
      END;
    END;
    FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
      CheckValue (w, MSIR.InsnOperand (i, k),
                  aggOk := (op = Op.Store AND k = 0)
                           OR (op IN SetOps + SET OF Op {Op.SetMember, Op.ICmp}
                               AND IsWideSet (MSIR.ValueType (MSIR.InsnOperand (i, k))))
                           OR (op = Op.Call AND MSIR.ProcIsExternal (MSIR.InsnCallee (i))
                               AND k < MSIR.ProcParamCount (MSIR.InsnCallee (i))
                               AND ExtStruct (MSIR.ValueType (MSIR.ProcParam (
                                     MSIR.InsnCallee (i), k))) # NIL)
                           OR (op IN SET OF Op {Op.OpenArraySize,
                                                Op.OpenArrayElemAddr}
                               AND k = 0));
    END;
    CASE op OF
    | Op.Br, Op.CondBr =>
        FOR k := 0 TO ORD (op = Op.CondBr) DO
          FOR j := 0 TO MSIR.InsnBrArgCount (i, k) - 1 DO
            CheckValue (w, MSIR.InsnBrArg (i, k, j), FALSE);
          END;
        END;
    | Op.Alloca =>
        IF Size (MSIR.InsnTargetType (i), a) < 0 THEN
          Fail (w, "alloca of unsized type");
        END;
    | Op.Store =>
        VAR v := MSIR.InsnOperand (i, 0);  vt := MSIR.ValueType (v);
        BEGIN
          IF IsAgg (vt) AND Size (vt, a) < 0 THEN Fail (w, "store of unsized type") END;
          IF IsAgg (vt) AND MSIR.GetValueKind (v) = ValueKind.InsnResult
             AND MSIR.ValueDefInsn (v) # NIL
             AND MSIR.InsnOp (MSIR.ValueDefInsn (v)) # Op.Load
             AND NOT MSIR.InsnOp (MSIR.ValueDefInsn (v)) IN SetOps + SET OF Op {Op.Call} THEN
            Fail (w, "aggregate from " & MSIRPrinter.OpText (
                       MSIR.InsnOp (MSIR.ValueDefInsn (v))));
          END;
        END;
    | Op.Call =>
        IF MemOp (MSIR.InsnCallee (i)) = Mem.None THEN
          CheckProcSig (w, MSIR.InsnCallee (i));
        END;
    | Op.CallIndirect =>
        CheckSigType (w, "result", MSIR.InsnTargetType (i));
    | Op.ICmp =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        IF IsWideSet (t) THEN
          IF NOT MSIR.InsnCmpPred (i) IN SET OF MSIR.CmpPred {
                   MSIR.CmpPred.Eq, MSIR.CmpPred.Ne } THEN
            Fail (w, "ordered icmp on a multi-word set");
          END;
        ELSIF CType (t) = NIL THEN
          Fail (w, "icmp on " & TypeText (t));
        END;
    | Op.IRotL, Op.IRotR =>
        IF NOT IntBits (MSIR.ValueType (res)) IN SET OF [0..64] {8, 16, 32, 64} THEN
          Fail (w, "rotate of " & TypeText (MSIR.ValueType (res)));
        END;
    | Op.ArrayElemAddr =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        IF IsPtr (t) THEN t := MSIR.EltType (t) END;
        IF t = NIL OR MSIR.Kind (t) # TypeKind.FixedArray
           OR Size (MSIR.FixedArrayElt (t), a) < 0 THEN
          Fail (w, "array.elem_addr on unsized array");
        END;
    | Op.OpenArraySize, Op.OpenArrayElemAddr =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        IF t = NIL OR MSIR.Kind (t) # TypeKind.OpenArray THEN
          Fail (w, MSIRPrinter.OpText (op) & " on " & TypeText (t));
        ELSIF op = Op.OpenArrayElemAddr
              AND Size (MSIR.OpenArrayElt (t), a) < 0 THEN
          Fail (w, "openarray.elem_addr on unsized elements");
        END;
    | Op.Convert =>
        VAR s := MSIR.ValueType (MSIR.InsnOperand (i, 0));
            d := MSIR.InsnTargetType (i);
        BEGIN
          IF d = NIL THEN d := MSIR.ValueType (res) END;
          IF NOT ConvertKnown (s, d) THEN
            Fail (w, "convert " & TypeText (s) & " to " & TypeText (d));
          END;
        END;
    ELSE
    END;
  END CheckInsn;

(* What the code MSIRRuntime.Expand writes for i, a runtime op not yet
   expanded, needs beyond i's operands and result, which CheckInsn checks
   as for any op: its runtime procedures declared, and a raise's
   exception and argument word.  The rest of that code is compares,
   branches, loads, stores and address arithmetic on INTEGER, addresses
   and i1, and conversions between addresses (MSIRRuntime). *)
PROCEDURE CheckExpands (w: Why;  i: MSIR.Insn) =
  VAR hooks := MSIRRuntime.ExpandHooks (i, KeepCheck);  a: INTEGER;
  BEGIN
    FOR h := FIRST (MSIR.RtHook) TO LAST (MSIR.RtHook) DO
      IF h IN hooks THEN CheckProcSig (w, MSIR.ModuleRtHook (mod, h)) END;
    END;
    IF MSIR.InsnOp (i) = Op.Raise THEN
      VAR exc := MSIR.InsnExcDesc (i);  t: MSIR.T;
      BEGIN
        CheckValue (w, MSIR.ExcDescValue (exc), FALSE);
        IF MSIR.InsnOperandCount (i) = 0 THEN
          (* NIL for the argument *)
        ELSIF MSIR.ExcDescArgByRef (exc) THEN
          (* the argument loaded, and stored in a new heap box *)
          t := MSIR.ExcDescArgType (exc);
          IF CType (t) = NIL AND NOT (IsAgg (t) AND Size (t, a) >= 0) THEN
            Fail (w, "raise argument " & TypeText (t));
          END;
          CheckValue (w, MSIR.ExcDescBoxCell (exc), FALSE);
        ELSE
          (* the argument converted to an address *)
          t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
          IF NOT ConvertKnown (t, MSIR.TPtr (MSIR.TVoid ())) THEN
            Fail (w, "convert " & TypeText (t) & " to ptr");
          END;
        END;
      END;
    END;
  END CheckExpands;

(* The conversions Convert lowers. *)
PROCEDURE ConvertKnown (s, d: MSIR.T): BOOLEAN =
  BEGIN
    IF CType (s) = NIL OR CType (d) = NIL THEN RETURN FALSE END;
    IF IsPtr (s) AND IsPtr (d) THEN RETURN TRUE END;
    IF IsPtr (s) OR IsPtr (d) THEN
      (* a pointer and a word, or a float *)
      IF IsPtr (s) THEN s := d END;
      (* a float's bits, zero-extended to a word or truncated from it, as
         MSIRToM3CG's FloatToAddr and AddrToFloat *)
      IF IsFloat (s) THEN RETURN MSIR.BitWidth (s) IN SET OF [0..128] {32, 64} END;
      (* an integer of any width, extended by its signedness *)
      RETURN TRUE;
    END;
    IF IsFloat (s) AND IsFloat (d) THEN RETURN TRUE END;
    IF IsFloat (s) OR IsFloat (d) THEN
      (* a bit copy between a float and an integer resized to its width
         (MSIRToM3CG's): not a 128-bit EXTENDED *)
      IF IsFloat (d) THEN s := d END;
      RETURN MSIR.BitWidth (s) IN SET OF [0..128] {32, 64};
    END;
    RETURN TRUE;
  END ConvertKnown;

(* The unit's data step 2 lays out: every item but those of step 3. *)
PROCEDURE CheckData (w: Why) =
  VAR s: Seg;  it: Item;
  BEGIN
    FOR i := 0 TO MSIR.ModuleGlobalInitCount (mod) - 1 DO
      EVAL Flatten (w, NIL, MSIR.ModuleGlobalInitOffset (mod, i),
                    MSIR.ModuleGlobalInitValue (mod, i),
                    MSIR.ValueType (MSIR.ModuleGlobalInitValue (mod, i)));
    END;
    FOR k := 0 TO lay.segs.size () - 1 DO
      s := lay.segs.get (k);
      FOR j := 0 TO s.items.size () - 1 DO
        it := s.items.get (j);
        TYPECASE it OF
        | CharsItem, BytesItem, ProcInfoItem, ModuleInfoItem, GlobalsItem,
          SpaceItem, ImportsItem, TypeLinkItem, RevItem, ExcItem,
          BrandItem, MethodsItem, TextMethodsItem, TextLitItem,
          TypecaseItem => (* ok *)
        | TypecellItem (tc) => CheckTypecell (w, tc.d);
        | ConstArrayItem (ca) =>
            VAR t := MSIR.ConstArrayEltType (ca.ca);  a: INTEGER;
                sz := Size (t, a);
            BEGIN
              IF sz < 0 THEN Fail (w, "data: constant array of unsized type") END;
              FOR j := 0 TO MSIR.ConstArrayEltCount (ca.ca) - 1 DO
                EVAL Flatten (w, NIL, ca.off + j * sz, MSIR.ConstArrayElt (ca.ca, j), t);
              END;
            END;
        | HandlesItem =>
            IF Target.Has_stack_walker THEN Fail (w, "EH on an ex_stack target") END;
        ELSE Fail (w, "data: unknown item");
        END;
      END;
    END;
  END CheckData;

(* The checks MSIRToC writes as C tests itself (GenInsn): every nil_check,
   subscript_check and range_check, of any width, signed or unsigned, with
   constant or variable bounds; MSIRRuntime.Expand expands the rest
   (shape_check, fault, narrow, the overflow checks) into a compare, a
   branch and a ReportFault call.  MSIRToM3CG keeps fewer (its KeepCheck:
   the checks M3CG has ops for), which is the only difference between the
   two expansions (O24 step 5, decision 3; step 7a). *)
PROCEDURE KeepCheck (i: MSIR.Insn): BOOLEAN =
  BEGIN
    RETURN MSIR.InsnOp (i) IN SET OF Op {Op.NilCheck, Op.SubscriptCheck,
                                         Op.RangeCheck};
  END KeepCheck;

PROCEDURE UnitName (m: MSIR.Module): TEXT =
  CONST Ext = ARRAY BOOLEAN OF TEXT {".m3", ".i3"};
  BEGIN
    RETURN MSIR.ModuleName (m) & Ext[MSIR.ModuleIsInterface (m)];
  END UnitName;

PROCEDURE NewWhy (m: MSIR.Module;  wr: Wr.T): Why =
  BEGIN
    RETURN NEW (Why, wr := wr, mod := UnitName (m));
  END NewWhy;

PROCEDURE Lowerable (m: MSIR.Module;  why: Wr.T := NIL): BOOLEAN =
  VAR w := NewWhy (m, why);
  BEGIN
    VAR u := MSIRRuntime.Unbound (m);
    BEGIN
      IF u # NIL THEN Fail (w, "runtime hook not bound: " & u);  RETURN FALSE END;
    END;
    (* m as the front end built it, its runtime ops not yet expanded, so
       that a unit declined here is untouched and falls back to MSIRToM3CG
       as if MSIRToC had not seen it; Lower expands it *)
    Check (m, w, expanded := FALSE);
    IF w.ok AND w.wr # NIL THEN
      Wr.PutText (w.wr, "msir-c: " & w.mod & " lowered\n");
    END;
    RETURN w.ok;
  END Lowerable;

(* Can Lower take every part of m?  Before m's runtime ops are expanded
   (NOT expanded), each op Expand replaces is judged by what its expansion
   needs (CheckExpands); after, the ops are those Lower lowers. *)
PROCEDURE Check (m: MSIR.Module;  w: Why;  expanded: BOOLEAN) =
  VAR p: MSIR.Proc;  b: MSIR.Block;  a: INTEGER;
  BEGIN
    Setup (m);
    IF NOT Target.Address.size IN SET OF [0..64] {32, 64}
       OR Target.Integer.size # Target.Address.size THEN
      Fail (w, "a target of " & Fmt.Int (Target.Address.size) & "-bit addresses");
    END;
    IF MSIR.ModuleIncomplete (m) # NIL THEN
      Fail (w, "incomplete: " & MSIR.ModuleIncomplete (m));
    END;
    CheckData (w);
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      IF MSIR.ProcBlockCount (p) > 0 THEN
        IF MSIR.ProcScopeCount (p) > 1 OR MSIR.ProcChecksRaises (p) THEN
          (* plain C has only ex_frame (O24 decision 1) *)
          IF Target.Has_stack_walker THEN
            Fail (w, "EH on an ex_stack target");
          ELSE
            CheckScopes (w, p);
          END;
        END;
        CheckProcSig (w, p);
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
            (* a handler's argument may be a record or array, by reference *)
            CheckValue (w, MSIR.BlockParamValue (b, k), IsHandlerEntry (p, b)
                           AND Size (MSIR.ValueType (MSIR.BlockParamValue (b, k)), a) >= 0);
          END;
          FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
            CheckInsn (w, MSIR.BlockInsn (b, ii), expanded);
          END;
        END;
      END;
    END;
    mod := NIL;
  END Check;

PROCEDURE Setup (m: MSIR.Module) =
  BEGIN
    mod := m;
    IntC := SType (Target.Integer.size);  WordC := UType (Target.Word.size);
    WordBits := Target.Word.size;  WordBytes := WordBits DIV 8;
    modName := MSIR.ModuleName (m);
    isIface := MSIR.ModuleIsInterface (m);
    lay := MSIRLayout.New (m, NOT Target.Has_stack_walker);
    seh := Target.Has_SEH;
    gmem := NIL;
    protos := NEW (TextRefTbl.Default).init ();
    structs := NEW (TextRefTbl.Default).init ();
    typeWr := TextWr.New ();
  END Setup;

(*------------------------------------------------------------- Lower *)

PROCEDURE Lower (m: MSIR.Module;  wr: Wr.T) =
  VAR p: MSIR.Proc;
  BEGIN
    (* D31-D36: the runtime ops become code, but for the checks MSIRToC
       writes itself; idempotent *)
    MSIRRuntime.Expand (m, KeepCheck);
    MSIROnce.Mark (m);
    IF Target.Has_SEH OR outlineFinally THEN OutlineSEH (m)
    ELSIF NOT Target.Has_stack_walker AND NOT RTParams.IsPresent ("nomsircleanup") THEN
      MSIROutline.ForFrames (m);
    END;
    (* Lowerable judged m before the expansion; its result must be what it
       judged.  If not, Lowerable is wrong: say why, and stop. *)
    VAR w := NewWhy (m, Stdio.stderr);
    BEGIN
      Check (m, w, expanded := TRUE);
      <* ASSERT w.ok *>
    END;
    Setup (m);
    srcFile := CString (MSIRLayout.SourceFile (m));
    protoWr := TextWr.New ();
    bodyWr := TextWr.New ();
    usesFault := FALSE;  usesSetjmp := FALSE;  atomicsUsed := FALSE;
    usesSEH := FALSE;
    nAsserts := 0;
    truncUsed := FALSE;
    FOR op := FIRST (roundUsed) TO LAST (roundUsed) DO roundUsed[op] := FALSE END;
    FOR r := FIRST (rtUsed) TO LAST (rtUsed) DO rtUsed[r] := FALSE END;
    protos := NEW (TextRefTbl.Default).init ();

    (* the unit's binder, its procedures, then everything they call *)
    DeclareBinder ();
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      IF MSIR.ProcBlockCount (p) > 0 THEN EVAL DeclareProc (p) END;
    END;
    FOR k := 0 TO MSIR.ModuleImportBinderCount (m) - 1 DO
      DeclareImportBinder (MSIR.ModuleImportBinder (m, k));
    END;

    (* the procedures, into bodyWr; they may add to the constant segment,
       whose new items NameSegments names again after them *)
    NameSegments ();
    PlanGlobals ();
    NameSegments ();  (* the globals item by its first typed global *)
    VAR done := NEW (TextRefTbl.Default).init ();  r: REFANY;
    BEGIN
      FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
        p := MSIR.ModuleProc (m, i);
        IF MSIR.ProcBlockCount (p) > 0 AND NOT done.get (ProcSym (p), r) THEN
          EVAL done.put (ProcSym (p), p);
          GenProc (p);
        END;
      END;
    END;
    NameSegments ();
    (* ProcInfo names every procedure with a body *)
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      IF MSIR.ProcBlockCount (p) > 0 THEN EVAL ProcRef (p) END;
    END;
    rtUsed[RT.ModuleInfo] := TRUE;

    (* the object typecells' link procedures, then the data, which may
       declare more procedures and runtime records *)
    VAR linkWr := TextWr.New ();  dataWr := TextWr.New ();
    BEGIN
    GenLinkProcs (linkWr);
    GenBacking (dataWr);
    GenSeg (dataWr, lay.cseg, TRUE);
    GenSeg (dataWr, lay.dseg, FALSE);
    IF usesFault THEN GenFault (dataWr) END;

    (* the unit, in order *)
    WITH prefix = CTarget.CPrefix () DO
      FOR i := FIRST (prefix^) TO LAST (prefix^) DO
        Wr.PutText (wr, prefix[i] & "\n");
      END;
    END;
    WITH extended = CTarget.ExtendedTypedef () DO
      FOR i := FIRST (extended^) TO LAST (extended^) DO
        Wr.PutText (wr, extended[i]);
      END;
    END;
    IF Target.Has_stack_walker THEN Wr.PutText (wr, CTarget.AbiGuard ()) END;
    FOR k := FIRST (CTarget.LikelyLines) TO LAST (CTarget.LikelyLines) DO
      Wr.PutText (wr, CTarget.LikelyLines[k] & "\n");
    END;
    FOR k := FIRST (CTarget.OnceLines) TO LAST (CTarget.OnceLines) DO
      Wr.PutText (wr, CTarget.OnceLines[k] & "\n");
    END;
    FOR k := FIRST (CTarget.OnceCopyLines) TO LAST (CTarget.OnceCopyLines) DO
      Wr.PutText (wr, CTarget.OnceCopyLines[k] & "\n");
    END;
    FOR k := FIRST (HelperLines) TO LAST (HelperLines) DO
      Wr.PutText (wr, HelperLines[k] & "\n");
    END;
    FOR op := FIRST (roundUsed) TO LAST (roundUsed) DO
      IF roundUsed[op] THEN Wr.PutText (wr, CTarget.RoundHelper (op) & "\n") END;
    END;
    IF truncUsed THEN
      Wr.PutText (wr, CTarget.CvtIntHelper (M3CG.ConvertOp.Trunc) & "\n");
    END;
    IF atomicsUsed THEN
      WITH lines = CTarget.AtomicsHelper () DO
        FOR k := 0 TO LAST (lines^) DO Wr.PutText (wr, lines[k] & "\n") END;
      END;
    END;
    IF usesSetjmp THEN
      (* the buffer m3_setjmp takes: sigsetjmp's where it is that *)
      Wr.PutText (wr, CTarget.SetjmpLines ()
        & "#if defined(__sun) || defined(__DJGPP__)\n"
        & "typedef sigjmp_buf m3_jmp_buf;\n"
        & "#else\n"
        & "typedef jmp_buf m3_jmp_buf;\n"
        & "#endif\n");
    END;
    IF usesSEH THEN Wr.PutText (wr, SehLines ()) END;
    Wr.PutText (wr, "\n/* runtime records (M3RT) */\n");
    FOR r := FIRST (RT) TO LAST (RT) DO
      IF rtUsed[r] THEN DeclareRT (wr, r) END;
    END;
    Wr.PutText (wr, "\n/* record and object types */\n");
    Wr.PutText (wr, TextWr.ToText (typeWr));
    Wr.PutText (wr, "\n/* procedures */\n");
    Wr.PutText (wr, TextWr.ToText (protoWr));
    IF usesFault THEN
      Wr.PutText (wr, "M3_NORETURN static void __cdecl m3_fault(" & IntC
                      & " info);\n");
    END;
    Wr.PutText (wr, "\n/* data */\n");
    Wr.PutText (wr, TextWr.ToText (dataWr));
    Wr.PutText (wr, TextWr.ToText (linkWr));
    END;
    GenBinder (wr);
    Wr.PutText (wr, TextWr.ToText (bodyWr));
    WITH suffix = CTarget.Suffix () DO
      FOR i := FIRST (suffix^) TO LAST (suffix^) DO
        Wr.PutText (wr, suffix[i] & "\n");
      END;
    END;
    mod := NIL;  lay := NIL;  protos := NIL;  structs := NIL;  typeWr := NIL;
    gmem := NIL;
    protoWr := NIL;  bodyWr := NIL;
  END Lower;

(* MSIRToC's helpers, after the preamble: plain C, also valid C++.
   - M3_STATIC_ASSERT: a check at compile time, of a layout.
   - M3_UNUSED_FN, M3_NORETURN: function attributes.
   - M3_INLINE: how every helper below is declared, static and inlined
     at every optimisation level (always_inline, __forceinline).  A
     helper is one operation of the procedure that uses it, so its
     instructions must be the procedure's: a fault in an access (a NIL
     dereference) then has its pc inside the procedure, where the
     runtime's report (RTProcedureSRC.FromPC), stack dumps and debuggers
     find it.  Unoptimised, a merely inline helper stays a function of
     its own, laid out beside some other procedure, which the report
     then named (O24 step 7f, r024).
   - m3_ld_T and m3_st_T: untyped loads and stores (O24 decision 2), which
     C allows on any memory and every compiler folds to one access.
   - m3_div_T and m3_mod_T: Modula-3's DIV and MOD, which round down, with
     FIRST DIV -1 wrapping and MOD -1 zero, as MSIR defines them. *)
CONST HelperLines = ARRAY OF TEXT {
"",
"/* MSIRToC */",
"#if defined(__cplusplus) && __cplusplus >= 201103L",
"#define M3_STATIC_ASSERT(e, n) static_assert(e, #n)",
"#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L",
"#define M3_STATIC_ASSERT(e, n) _Static_assert(e, #n)",
"#else",
"#define M3_STATIC_ASSERT(e, n) typedef char m3_static_assert_##n[(e) ? 1 : -1]",
"#endif",
"#if defined(__GNUC__) || defined(__clang__)",
"#define M3_UNUSED_FN __attribute__((unused))",
"#define M3_NORETURN __attribute__((noreturn))",
"#define M3_INLINE static inline __attribute__((always_inline))",
"#elif defined(_MSC_VER)",
"#define M3_UNUSED_FN",
"#define M3_NORETURN __declspec(noreturn)",
"#define M3_INLINE static __forceinline",
"#else",
"#define M3_UNUSED_FN",
"#define M3_NORETURN",
"#define M3_INLINE static inline",
"#endif",
(* gcc's -Wclobbered (in -Wextra) warns of every non-volatile local of a
   function that calls setjmp; MSIRToC makes volatile the ones a longjmp
   could find changed (SetupEH), so the rest are false alarms. *)
"#if defined(__GNUC__) && !defined(__clang__)",
"#pragma GCC diagnostic ignored \"-Wclobbered\"",
"#endif",
"#define M3_LDST(T) \\",
"M3_UNUSED_FN M3_INLINE T m3_ld_##T(const void* p) { T v; m3_memcpy(&v, p, sizeof v); return v; } \\",
"M3_UNUSED_FN M3_INLINE void m3_st_##T(void* p, T v) { m3_memcpy(p, &v, sizeof v); }",
"M3_LDST(INT8) M3_LDST(INT16) M3_LDST(INT32) M3_LDST(INT64)",
"M3_LDST(UINT8) M3_LDST(UINT16) M3_LDST(UINT32) M3_LDST(UINT64)",
"M3_LDST(REAL) M3_LDST(LONGREAL) M3_LDST(EXTENDED) M3_LDST(ADDRESS)",
"#define M3_DIVMOD(T, U) \\",
"M3_UNUSED_FN M3_INLINE T m3_div_##T(T a, T b) { \\",
"  T q; \\",
"  if (b == -1) return (T)(0 - (U)a); \\",
"  q = (T)(a / b); \\",
"  if ((T)(a % b) != 0 && ((a < 0) != (b < 0))) q = (T)(q - 1); \\",
"  return q; } \\",
"M3_UNUSED_FN M3_INLINE T m3_mod_##T(T a, T b) { \\",
"  T r; \\",
"  if (b == -1) return 0; \\",
"  r = (T)(a % b); \\",
"  if (r != 0 && ((r < 0) != (b < 0))) r = (T)(r + b); \\",
"  return r; }",
"M3_DIVMOD(INT8, UINT8) M3_DIVMOD(INT16, UINT16)",
"M3_DIVMOD(INT32, UINT32) M3_DIVMOD(INT64, UINT64)",
(* an odd-width integer of n bits in its container: sign-extended from n
   bits (its value), or its n bits (as unsigned) *)
"M3_UNUSED_FN M3_INLINE INT32 m3_sext32(UINT32 x, int n) { UINT32 s = (UINT32)1 << (n - 1); return (INT32)(((x & ((s << 1) - 1)) ^ s) - s); }",
"M3_UNUSED_FN M3_INLINE INT64 m3_sext64(UINT64 x, int n) { UINT64 s = (UINT64)1 << (n - 1); return (INT64)(((x & ((s << 1) - 1)) ^ s) - s); }",
"M3_UNUSED_FN M3_INLINE UINT32 m3_zext32(UINT32 x, int n) { return x & (((UINT32)1 << n) - 1); }",
"M3_UNUSED_FN M3_INLINE UINT64 m3_zext64(UINT64 x, int n) { return x & (((UINT64)1 << n) - 1); }",
""};

(*------------------------------------------------------- prototypes *)

(* The C declaration of p, named sym, without its parameters' names. *)
PROCEDURE ProtoText (p: MSIR.Proc;  sym: TEXT): TEXT =
  VAR wr := TextWr.New ();  n := MSIR.ProcParamCount (p);
  BEGIN
    IF MSIR.ProcBlockCount (p) > 0 AND IsOwn (p)
       AND MSIR.ProcGetLinkage (p) = MSIR.Linkage.Internal THEN
      Wr.PutText (wr, "M3_UNUSED_FN static ");
    END;
    IF NeverReturns (p) THEN
      Wr.PutText (wr, "M3_NORETURN ");
    END;
    Wr.PutText (wr, RetText (p) & " " & CallConv (MSIR.ProcGetCallingConvention (p))
                    & " " & sym & "(");
    IF n = 0 THEN Wr.PutText (wr, "void") END;
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN Wr.PutText (wr, ", ") END;
      Wr.PutText (wr, SigCType (p, MSIR.ValueType (MSIR.ProcParam (p, k))));
    END;
    Wr.PutText (wr, ")");
    RETURN TextWr.ToText (wr);
  END ProtoText;

PROCEDURE RetText (p: MSIR.Proc): TEXT =
  VAR t := MSIR.ProcResultType (p);
  BEGIN
    IF t = NIL OR MSIR.Kind (t) = TypeKind.Void THEN RETURN "void" END;
    RETURN SigCType (p, t);
  END RetText;

PROCEDURE CallConv (cc: MSIR.CallingConvention): TEXT =
  BEGIN
    IF cc = MSIR.CallingConvention.WinAPI THEN RETURN "__stdcall" END;
    RETURN "__cdecl";
  END CallConv;

PROCEDURE IsOwn (p: MSIR.Proc): BOOLEAN =
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (mod) - 1 DO
      IF MSIR.ModuleProc (mod, i) = p THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsOwn;

PROCEDURE IsHook (p: MSIR.Proc;  h: MSIR.RtHook): BOOLEAN =
  BEGIN
    RETURN p # NIL AND MSIR.ModuleRtHook (mod, h) = p;
  END IsHook;

(* Is p declared M3_NORETURN? *)
PROCEDURE NeverReturns (p: MSIR.Proc): BOOLEAN =
  BEGIN
    RETURN MSIR.ProcIsNoReturn (p) OR IsHook (p, MSIR.RtHook.ReportFault);
  END NeverReturns;

(* Declare p, once; return its C name. *)
PROCEDURE DeclareProc (p: MSIR.Proc): TEXT =
  VAR sym := ProcSym (p);  r: REFANY;
  BEGIN
    IF NOT protos.get (sym, r) THEN
      EVAL protos.put (sym, p);
      Wr.PutText (protoWr, ProtoText (p, sym) & ";\n");
    END;
    RETURN sym;
  END DeclareProc;

PROCEDURE DeclareBinder () =
  VAR sym := CName (BinderName ());
  BEGIN
    EVAL protos.put (sym, NIL);
    Wr.PutText (protoWr, "ADDRESS __cdecl " & sym & "(" & IntC & " mode);\n");
  END DeclareBinder;

PROCEDURE DeclareImportBinder (n: TEXT) =
  VAR sym := CName (n);  r: REFANY;
  BEGIN
    IF NOT protos.get (sym, r) THEN
      EVAL protos.put (sym, NIL);
      Wr.PutText (protoWr, "ADDRESS __cdecl " & sym & "(" & IntC & " mode);\n");
    END;
  END DeclareImportBinder;

(* The C name of p, which ProcInfo names: the binder for the unit's
   body, else p. *)
PROCEDURE ProcRef (p: MSIR.Proc): TEXT =
  BEGIN
    IF p = BodyProc () THEN RETURN CName (BinderName ()) END;
    RETURN DeclareProc (p);
  END ProcRef;

(*------------------------------------------------------- runtime records *)

(* The RT0 records the unit's data holds, declared as C structs from M3RT's
   offsets, each checked at compile time (D24). *)
TYPE RT = {ModuleInfo, ProcInfo, ImportInfo, TypeLink, Revelation,
           ExceptionDesc, Typecell, ObjectTypecell, ArrayTypecell,
           EF, EF1, EF2, EF3, EF4, Activation};

CONST RTName = ARRAY RT OF TEXT {
  "m3_ModuleInfo", "m3_ProcInfo", "m3_ImportInfo", "m3_TypeLink",
  "m3_Revelation", "m3_ExceptionDesc", "m3_Typecell", "m3_ObjectTypecell",
  "m3_ArrayTypecell", "m3_EF", "m3_EF1", "m3_EF2", "m3_EF3", "m3_EF4",
  "m3_Activation" };

(* A field's C type: ADDRESS, INTEGER, a byte, or a 64-bit fingerprint's
   eight bytes. *)
TYPE FK = {Ptr, Int, Byte, Fp};
PROCEDURE FKType (k: FK): TEXT =
  BEGIN
    IF k = FK.Ptr THEN RETURN "ADDRESS" END;
    IF k = FK.Int THEN RETURN IntC END;
    RETURN "UINT8";
  END FKType;

TYPE RTField = RECORD name: TEXT;  bits: INTEGER;  kind: FK END;

PROCEDURE FKSize (k: FK): INTEGER =
  BEGIN
    CASE k OF
    | FK.Ptr => RETURN Target.Address.bytes;
    | FK.Int => RETURN Target.Integer.bytes;
    | FK.Byte => RETURN 1;
    | FK.Fp => RETURN 8;
    END;
  END FKSize;

CONST TCFields = ARRAY OF RTField {
  RTField {"typecode", 0 (* M3RT.TC_typecode *), FK.Int},
  RTField {"selfID", 0, FK.Int}, RTField {"fp", 0, FK.Fp},
  RTField {"traced", 0, FK.Byte}, RTField {"kind", 0, FK.Byte},
  RTField {"link_state", 0, FK.Byte}, RTField {"dataAlignment", 0, FK.Byte},
  RTField {"dataSize", 0, FK.Int}, RTField {"type_map", 0, FK.Ptr},
  RTField {"gc_map", 0, FK.Ptr}, RTField {"type_desc", 0, FK.Ptr},
  RTField {"initProc", 0, FK.Ptr}, RTField {"brand_ptr", 0, FK.Ptr},
  RTField {"name", 0, FK.Ptr}, RTField {"next", 0, FK.Ptr} };

(* The typecell's fields, at M3RT's offsets (TCFields gives names and
   kinds, in M3RT's order). *)
PROCEDURE TCBase (VAR f: ARRAY OF RTField) =
  VAR off := ARRAY [0..14] OF INTEGER {
        M3RT.TC_typecode, M3RT.TC_selfID, M3RT.TC_fp, M3RT.TC_traced,
        M3RT.TC_kind, M3RT.TC_link_state, M3RT.TC_dataAlignment,
        M3RT.TC_dataSize, M3RT.TC_type_map, M3RT.TC_gc_map,
        M3RT.TC_type_desc, M3RT.TC_initProc, M3RT.TC_brand, M3RT.TC_name,
        M3RT.TC_next };
  BEGIN
    FOR k := 0 TO LAST (TCFields) DO
      f[k] := TCFields[k];  f[k].bits := off[k];
    END;
  END TCBase;

PROCEDURE RTFields (r: RT): REF ARRAY OF RTField =
  VAR f: REF ARRAY OF RTField;
  PROCEDURE Set (READONLY a: ARRAY OF RTField) =
    BEGIN f := NEW (REF ARRAY OF RTField, NUMBER (a));  f^ := a END Set;
  BEGIN
    CASE r OF
    | RT.ModuleInfo => Set (ARRAY OF RTField {
        RTField {"file", M3RT.MI_file, FK.Ptr},
        RTField {"type_cells", M3RT.MI_type_cells, FK.Ptr},
        RTField {"type_cell_ptrs", M3RT.MI_type_cell_ptrs, FK.Ptr},
        RTField {"full_rev", M3RT.MI_full_rev, FK.Ptr},
        RTField {"part_rev", M3RT.MI_part_rev, FK.Ptr},
        RTField {"proc_info", M3RT.MI_proc_info, FK.Ptr},
        RTField {"try_scopes", M3RT.MI_try_scopes, FK.Ptr},
        RTField {"var_map", M3RT.MI_var_map, FK.Ptr},
        RTField {"gc_map", M3RT.MI_gc_map, FK.Ptr},
        RTField {"imports", M3RT.MI_imports, FK.Ptr},
        RTField {"link_state", M3RT.MI_link_state, FK.Int},
        RTField {"binder", M3RT.MI_binder, FK.Ptr},
        RTField {"gc_flags", M3RT.MI_gc_flags, FK.Int} });
    | RT.ProcInfo => Set (ARRAY OF RTField {
        RTField {"proc", M3RT.PI_proc, FK.Ptr},
        RTField {"name", M3RT.PI_name, FK.Ptr} });
    | RT.ImportInfo => Set (ARRAY OF RTField {
        RTField {"import", M3RT.II_import, FK.Ptr},
        RTField {"binder", M3RT.II_binder, FK.Ptr},
        RTField {"next", M3RT.II_next, FK.Ptr} });
    | RT.TypeLink => Set (ARRAY OF RTField {
        RTField {"defn", 0, FK.Ptr},
        RTField {"typecode", Target.Address.size, FK.Int} });
    | RT.Revelation => Set (ARRAY OF RTField {
        RTField {"lhs_id", M3RT.RV_lhs_id, FK.Int},
        RTField {"rhs_id", M3RT.RV_rhs_id, FK.Int} });
    | RT.ExceptionDesc => Set (ARRAY OF RTField {
        RTField {"uid", M3RT.ED_uid, FK.Int},
        RTField {"name", M3RT.ED_name, FK.Ptr},
        RTField {"implicit", M3RT.ED_implicit, FK.Int} });
    | RT.Typecell =>
        f := NEW (REF ARRAY OF RTField, NUMBER (TCFields));  TCBase (f^);
    | RT.ObjectTypecell =>
        f := NEW (REF ARRAY OF RTField, NUMBER (TCFields) + 7);  TCBase (f^);
        SUBARRAY (f^, NUMBER (TCFields), 7) := ARRAY OF RTField {
          RTField {"parentID", M3RT.OTC_parentID, FK.Int},
          RTField {"linkProc", M3RT.OTC_linkProc, FK.Ptr},
          RTField {"dataOffset", M3RT.OTC_dataOffset, FK.Int},
          RTField {"methodOffset", M3RT.OTC_methodOffset, FK.Int},
          RTField {"methodSize", M3RT.OTC_methodSize, FK.Int},
          RTField {"defaultMethods", M3RT.OTC_defaultMethods, FK.Ptr},
          RTField {"parent", M3RT.OTC_parent, FK.Ptr} };
    | RT.EF => Set (ARRAY OF RTField {
        RTField {"next", M3RT.EF_next, FK.Ptr},
        RTField {"eclass", M3RT.EF_class, FK.Int} });
    | RT.EF2 => Set (ARRAY OF RTField {
        RTField {"next", M3RT.EF_next, FK.Ptr},
        RTField {"eclass", M3RT.EF_class, FK.Int},
        RTField {"handler", M3RT.EF2_handler, FK.Ptr},
        RTField {"env", M3RT.EF2_frame, FK.Ptr} });
    | RT.EF4 => Set (ARRAY OF RTField {
        RTField {"next", M3RT.EF_next, FK.Ptr},
        RTField {"eclass", M3RT.EF_class, FK.Int},
        RTField {"mutex", M3RT.EF4_mutex, FK.Ptr} });
    | RT.EF3 => Set (ARRAY OF RTField {
        RTField {"next", M3RT.EF_next, FK.Ptr},
        RTField {"eclass", M3RT.EF_class, FK.Int},
        RTField {"raises", M3RT.EF3_raises, FK.Ptr} });
    | RT.EF1 =>
        (* the activation inline, as info_<field> *)
        Set (ARRAY OF RTField {
        RTField {"next", M3RT.EF_next, FK.Ptr},
        RTField {"eclass", M3RT.EF_class, FK.Int},
        RTField {"handles", M3RT.EF1_handles, FK.Ptr},
        RTField {"info_exception", M3RT.EF1_info + M3RT.EA_exception, FK.Ptr},
        RTField {"info_arg", M3RT.EF1_info + M3RT.EA_arg, FK.Ptr},
        RTField {"info_module", M3RT.EF1_info + M3RT.EA_module, FK.Ptr},
        RTField {"info_line", M3RT.EF1_info + M3RT.EA_line, FK.Int},
        RTField {"info_pc", M3RT.EF1_info + M3RT.EA_pc, FK.Ptr},
        RTField {"info_info0", M3RT.EF1_info + M3RT.EA_info0, FK.Ptr},
        RTField {"info_info1", M3RT.EF1_info + M3RT.EA_info1, FK.Ptr},
        RTField {"info_un_except", M3RT.EF1_info + M3RT.EA_un_except, FK.Ptr},
        RTField {"info_un_arg", M3RT.EF1_info + M3RT.EA_un_arg, FK.Ptr},
        RTField {"jmpbuf", M3RT.EF1_jmpbuf, FK.Ptr} });
    | RT.Activation =>
        (* RT0.RaiseActivation, an ex_seh handler's copy (RTExSeh) *)
        Set (ARRAY OF RTField {
        RTField {"exception", M3RT.EA_exception, FK.Ptr},
        RTField {"arg", M3RT.EA_arg, FK.Ptr},
        RTField {"module", M3RT.EA_module, FK.Ptr},
        RTField {"line", M3RT.EA_line, FK.Int},
        RTField {"pc", M3RT.EA_pc, FK.Ptr},
        RTField {"info0", M3RT.EA_info0, FK.Ptr},
        RTField {"info1", M3RT.EA_info1, FK.Ptr},
        RTField {"un_except", M3RT.EA_un_except, FK.Ptr},
        RTField {"un_arg", M3RT.EA_un_arg, FK.Ptr} });
    | RT.ArrayTypecell =>
        f := NEW (REF ARRAY OF RTField, NUMBER (TCFields) + 2);  TCBase (f^);
        SUBARRAY (f^, NUMBER (TCFields), 2) := ARRAY OF RTField {
          RTField {"nDimensions", M3RT.ATC_nDimensions, FK.Int},
          RTField {"elementSize", M3RT.ATC_elementSize, FK.Int} };
    END;
    RETURN f;
  END RTFields;

PROCEDURE RTSize (r: RT): INTEGER =
  BEGIN
    CASE r OF
    | RT.ModuleInfo => RETURN B (M3RT.MI_SIZE);
    | RT.ProcInfo => RETURN B (M3RT.PI_SIZE);
    | RT.ImportInfo => RETURN B (M3RT.II_SIZE);
    | RT.TypeLink => RETURN 2 * Target.Address.bytes;
    | RT.Revelation => RETURN B (M3RT.RV_SIZE);
    | RT.ExceptionDesc => RETURN B (M3RT.ED_SIZE);
    | RT.Typecell => RETURN B (M3RT.TC_SIZE);
    | RT.ObjectTypecell => RETURN B (M3RT.OTC_SIZE);
    | RT.ArrayTypecell => RETURN B (M3RT.ATC_SIZE);
    | RT.EF => RETURN B (M3RT.EF_SIZE);
    | RT.EF1 => RETURN B (M3RT.EF1_SIZE);
    | RT.EF2 => RETURN B (M3RT.EF2_SIZE);
    | RT.EF3 => RETURN B (M3RT.EF3_SIZE);
    | RT.EF4 => RETURN B (M3RT.EF4_SIZE);
    | RT.Activation => RETURN B (M3RT.EA_SIZE);
    END;
  END RTSize;

PROCEDURE DeclareRT (wr: Wr.T;  r: RT) =
  VAR f := RTFields (r);  off := 0;  name := RTName[r];  sz: INTEGER;
  BEGIN
    Wr.PutText (wr, "typedef struct " & name & " {");
    FOR k := 0 TO LAST (f^) DO
      IF B (f[k].bits) > off THEN
        Wr.PutText (wr, " UINT8 _pad" & Fmt.Int (k) & "["
                        & Fmt.Int (B (f[k].bits) - off) & "];");
        off := B (f[k].bits);
      END;
      sz := FKSize (f[k].kind);
      IF f[k].kind = FK.Fp THEN
        Wr.PutText (wr, " UINT8 " & f[k].name & "[8];");
      ELSE
        Wr.PutText (wr, " " & FKType (f[k].kind) & " " & f[k].name & ";");
      END;
      INC (off, sz);
    END;
    IF RTSize (r) > off THEN
      Wr.PutText (wr, " UINT8 _end[" & Fmt.Int (RTSize (r) - off) & "];");
    END;
    Wr.PutText (wr, " } " & name & ";\n");
    FOR k := 0 TO LAST (f^) DO
      Assert (wr, "M3_OFFSETOF(" & name & ", " & f[k].name & ") == "
                  & Fmt.Int (B (f[k].bits)));
    END;
    Assert (wr, "sizeof(" & name & ") == " & Fmt.Int (RTSize (r)));
  END DeclareRT;

PROCEDURE Assert (wr: Wr.T;  cond: TEXT) =
  BEGIN
    INC (nAsserts);
    Wr.PutText (wr, "M3_STATIC_ASSERT(" & cond & ", m3_layout_"
                    & Fmt.Int (nAsserts) & ");\n");
  END Assert;

(*------------------------------------------------------------------ data *)

(* Each segment is one static C struct, <Mod>_C for the constants and
   M_<Mod> or I_<Mod> for the data, whose members are its items in
   offset order, with explicit padding. *)

PROCEDURE NameSegments () =
  VAR s: Seg;  it: Item;  n: INTEGER;  tag: TEXT;
  BEGIN
    segName := NEW (REF ARRAY OF TEXT, lay.segs.size ());
    memName := NEW (REF ARRAY OF REF ARRAY OF TEXT, lay.segs.size ());
    FOR k := 0 TO lay.segs.size () - 1 DO
      s := lay.segs.get (k);
      IF s = lay.cseg THEN
        segName[k] := CName (modName & "_C");
      ELSIF s # lay.dseg THEN
        segName[k] := NIL;  (* a large or <*EXTERNAL*> global's, below *)
        FOR b := 0 TO lay.backing.size () - 1 DO
          WITH bs = NARROW (lay.backing.get (b), Backing) DO
            IF bs.seg = s THEN segName[k] := CName (bs.name) END;
          END;
        END;
      ELSIF isIface THEN
        segName[k] := CName ("I_" & modName);
      ELSE
        segName[k] := CName ("M_" & modName);
      END;
      n := s.items.size ();
      memName[k] := NEW (REF ARRAY OF TEXT, n);
      FOR j := 0 TO n - 1 DO
        it := s.items.get (j);
        TYPECASE it OF
        | ModuleInfoItem => tag := "info";  rtUsed[RT.ModuleInfo] := TRUE;
        | ProcInfoItem => tag := "proc_info";  rtUsed[RT.ProcInfo] := TRUE;
        | ImportsItem => tag := "imports";  rtUsed[RT.ImportInfo] := TRUE;
        | GlobalsItem => tag := "globals";
            IF gmem # NIL AND NUMBER (gmem^) > 0 AND gmem[0].off = it.off THEN
              tag := NIL;  memName[k][j] := gmem[0].member;  (* the first global *)
            END;
        | CharsItem => tag := "s";
        | BytesItem => tag := "map";
        | SpaceItem => tag := "space";
        | TypeLinkItem => tag := "type_link";  rtUsed[RT.TypeLink] := TRUE;
        | RevItem (r) =>
            IF r.partial THEN tag := "part_rev" ELSE tag := "full_rev" END;
            rtUsed[RT.Revelation] := TRUE;
        | ExcItem => tag := "exc";  rtUsed[RT.ExceptionDesc] := TRUE;
        | TypecellItem => tag := "typecell";
        | BrandItem => tag := "brand";
        | MethodsItem => tag := "methods";
        | TextMethodsItem => tag := "text_methods";
        | TextLitItem => tag := "text";
        | ConstArrayItem => tag := "array";
        | TypecaseItem => tag := "typecase";
        | HandlesItem => tag := "handles";
        ELSE tag := "item";
        END;
        IF tag # NIL THEN memName[k][j] := tag & "_" & Fmt.Int (j) END;
      END;
    END;
  END NameSegments;

(* An address in segment s at byte off, as a constant expression. *)
PROCEDURE SegAddr (s: Seg;  off: INTEGER): TEXT =
  VAR it: Item;  sn := segName[s.index];
  BEGIN
    FOR j := 0 TO MIN (s.items.size (), NUMBER (memName[s.index]^)) - 1 DO
      it := s.items.get (j);
      IF it.size > 0 AND it.off <= off AND off < it.off + it.size THEN
        IF off = it.off THEN
          RETURN "(ADDRESS)&" & sn & "." & memName[s.index][j];
        END;
        RETURN "((ADDRESS)&" & sn & "." & memName[s.index][j] & " + "
               & Fmt.Int (off - it.off) & ")";
      END;
    END;
    RETURN "((ADDRESS)&" & sn & " + " & Fmt.Int (off) & ")";
  END SegAddr;

(* A pointer to s at target, or NIL (0) if target < 0. *)
PROCEDURE PtrInit (s: Seg;  target: INTEGER): TEXT =
  BEGIN
    IF target < 0 THEN RETURN "0" END;
    RETURN SegAddr (s, target);
  END PtrInit;

TYPE
  Emitter = MSIRLayout.Visitor OBJECT
    fields, inits: TextWr.T;
    mem: TEXT;            (* the member's name *)
  OVERRIDES
    chars := EmitChars;  bytes := EmitBytes;  procInfo := EmitProcInfo;
    moduleInfo := EmitModuleInfo;  globals := EmitGlobals;
    space := EmitSpace;  imports := EmitImports;  typeLink := EmitTypeLink;
    revs := EmitRevs;  exc := EmitExc;  typecell := EmitTypecell;
    brand := EmitBrand;  methods := EmitMethods;
    textMethods := EmitTextMethods;  textLit := EmitTextLit;
    constArray := EmitConstArray;  typecase := EmitTypecase;
    handles := EmitHandles;
  END;

PROCEDURE GenSeg (wr: Wr.T;  s: Seg;  isConst: BOOLEAN) =
  VAR e := NEW (Emitter, fields := TextWr.New (), inits := TextWr.New ());
      sn := segName[s.index];  cur := 0;  it: Item;  first := TRUE;
      asserts := TextWr.New ();  qual := "";
  BEGIN
    FOR j := 0 TO s.items.size () - 1 DO
      it := s.items.get (j);
      IF it.size > 0 THEN
        IF it.off > cur THEN
          Wr.PutText (e.fields, "  UINT8 _pad_" & Fmt.Int (j) & "["
                                & Fmt.Int (it.off - cur) & "];\n");
          IF NOT first THEN Wr.PutText (e.inits, ",") END;
          Wr.PutText (e.inits, "\n  {0}");
          first := FALSE;
        END;
        IF NOT first THEN Wr.PutText (e.inits, ",") END;
        Wr.PutText (e.inits, "\n  ");
        first := FALSE;
        e.mem := memName[s.index][j];
        MSIRLayout.Visit (it, e);
        Assert (asserts, "M3_OFFSETOF(struct " & sn & "_t, " & e.mem & ") == "
                         & Fmt.Int (it.off));
        cur := it.off + it.size;
      END;
    END;
    IF first THEN
      Wr.PutText (e.fields, "  UINT8 _empty[1];\n");
      Wr.PutText (e.inits, "{0}");
    END;
    IF isConst THEN qual := "const " END;
    Wr.PutText (wr, "struct " & sn & "_t {\n" & TextWr.ToText (e.fields) & "};\n");
    Wr.PutText (wr, TextWr.ToText (asserts));
    Wr.PutText (wr, "static M3_ALIGNED(16) " & qual & "struct " & sn & "_t " & sn
                    & " = {" & TextWr.ToText (e.inits) & "\n};\n\n");
  END GenSeg;

PROCEDURE EmitChars (e: Emitter;  it: CharsItem) =
  VAR printable := TRUE;  c: CHAR;  n := Text.Length (it.chars);
  BEGIN
    Wr.PutText (e.fields, "  char " & e.mem & "[" & Fmt.Int (it.size) & "];\n");
    FOR i := 0 TO n - 1 DO
      c := Text.GetChar (it.chars, i);
      IF c < ' ' OR c > '~' THEN printable := FALSE END;
    END;
    IF printable AND n + 1 = it.size THEN
      Wr.PutText (e.inits, CString (it.chars));
    ELSE
      Wr.PutText (e.inits, "{");
      FOR i := 0 TO n - 1 DO
        IF i > 0 THEN Wr.PutText (e.inits, ",") END;
        Wr.PutText (e.inits, Fmt.Int (ORD (Text.GetChar (it.chars, i))));
      END;
      IF n = 0 THEN Wr.PutText (e.inits, "0") END;
      Wr.PutText (e.inits, "}");
    END;
  END EmitChars;

PROCEDURE EmitBytes (e: Emitter;  it: BytesItem) =
  BEGIN
    Wr.PutText (e.fields, "  UINT8 " & e.mem & "[" & Fmt.Int (it.size) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR k := 0 TO LAST (it.b^) DO
      IF k > 0 THEN Wr.PutText (e.inits, ",") END;
      Wr.PutText (e.inits, Fmt.Int (it.b[k]));
    END;
    Wr.PutText (e.inits, "}");
  END EmitBytes;

PROCEDURE EmitZero (e: Emitter;  it: Item) =
  BEGIN
    Wr.PutText (e.fields, "  UINT8 " & e.mem & "[" & Fmt.Int (it.size) & "];\n");
    Wr.PutText (e.inits, "{0}");
  END EmitZero;

(* The user globals, with no initial values (CheckData), and zero-filled
   space. *)
(* The user globals: each a member of its own C type where C can declare
   it so (a scalar, or a record's struct) and no initializer writes part
   of it; the rest as their initializers' leaves and zero bytes. *)
PROCEDURE EmitGlobals (e: Emitter;  it: GlobalsItem) =
  VAR ls := NEW (Leaves);  cur := it.off;  end := it.off + it.size;
      li := 0;  first := TRUE;  k := 0;  g: GMember;  gi := 0;
  PROCEDURE Name (): TEXT =
    BEGIN
      IF first THEN first := FALSE;  RETURN e.mem END;
      INC (k);  RETURN e.mem & "_" & Fmt.Int (k);
    END Name;
  PROCEDURE Sep () =
    BEGIN IF NOT first THEN Wr.PutText (e.inits, ", ") END END Sep;
  PROCEDURE Pad (to: INTEGER) =
    BEGIN
      IF to > cur THEN
        Sep ();
        Wr.PutText (e.fields, "  UINT8 " & Name () & "[" & Fmt.Int (to - cur) & "];\n");
        Wr.PutText (e.inits, "{0}");
        cur := to;
      END;
    END Pad;
  PROCEDURE LeafOut (READONLY l: Leaf) =
    BEGIN
      Pad (l.off);
      Sep ();
      Wr.PutText (e.fields, "  " & l.ct & " " & Name () & ";\n");
      Wr.PutText (e.inits, l.e);
      cur := l.off + LeafSize (l.ct);
    END LeafOut;
  BEGIN
    GlobalLeaves (ls);
    WHILE gi < NUMBER (gmem^) OR li < ls.n DO
      IF gi < NUMBER (gmem^)
         AND (li >= ls.n OR gmem[gi].off <= ls.l[li].off) THEN
        g := gmem[gi];  INC (gi);
        IF g.typed THEN
          Pad (g.off);
          Sep ();
          first := FALSE;  (* if it is first, NameSegments named the item by it *)
          Wr.PutText (e.fields, "  " & g.decl & " " & g.member & ";\n");
          IF g.init # NIL THEN
            Wr.PutText (e.inits, g.init);  INC (li);  (* its one leaf *)
          ELSIF g.struct # NIL THEN
            Wr.PutText (e.inits, g.struct.zero);
          ELSE
            Wr.PutText (e.inits, "0");
          END;
          cur := g.off + g.size;
        END;
      ELSE
        LeafOut (ls.l[li]);  INC (li);
      END;
    END;
    Pad (end);
    IF first THEN Pad (cur + 1) END;
  END EmitGlobals;

(*-------------------------------------------------------- typed globals *)

(* The unit's user globals, in the global struct at the front end's
   offsets.  A global C can declare as its own type (a scalar, a traced
   reference, a record's struct) that no initializer writes only a part of
   is a member of that type, so that the code's typed accesses to it are
   accesses to an object of that type, as C's rules want; loads and stores
   of it by name are the member itself. *)
TYPE
  GMember = REF RECORD
    off, size : INTEGER;
    member    : TEXT;            (* its member's name *)
    path      : TEXT;            (* the member, from the segment *)
    decl      : TEXT;            (* its declared C type *)
    ct        : TEXT := NIL;     (* a scalar's C type *)
    struct    : CStruct := NIL;  (* a record's struct *)
    init      : TEXT := NIL;     (* its one leaf's value, if initialized *)
    typed     := FALSE;
  END;

VAR gmem: REF ARRAY OF GMember;  (* the typed globals, by offset *)

PROCEDURE GlobalLeaves (ls: Leaves) =
  BEGIN
    FOR i := 0 TO MSIR.ModuleGlobalInitCount (mod) - 1 DO
      EVAL Flatten (NIL, ls, MSIR.ModuleGlobalInitOffset (mod, i),
                    MSIR.ModuleGlobalInitValue (mod, i),
                    MSIR.ValueType (MSIR.ModuleGlobalInitValue (mod, i)));
    END;
  END GlobalLeaves;

(* Choose which globals are typed members, before the code names them. *)
PROCEDURE PlanGlobals () =
  VAR n := 0;  g: MSIR.Global;  t: MSIR.T;  a, sz, prevEnd: INTEGER;
      list := NEW (REF ARRAY OF GMember, MSIR.ModuleGlobalCount (mod));
      ls := NEW (Leaves);  m: GMember;  names := NEW (TextRefTbl.Default).init ();
      r: REFANY;  nm: TEXT;
  BEGIN
    GlobalLeaves (ls);
    FOR i := 0 TO MSIR.ModuleGlobalCount (mod) - 1 DO
      g := MSIR.ModuleGlobal (mod, i);
      IF NOT MSIR.GlobalIsExternal (g) AND MSIR.GlobalByteOffset (g) >= 0 THEN
        t := MSIR.GlobalType (g);
        m := NEW (GMember, off := MSIR.GlobalByteOffset (g));
        IF MSIR.GlobalIsTraced (g) THEN
          m.ct := "ADDRESS";  m.size := Target.Address.bytes;
        ELSE
          sz := Size (t, a);  m.size := sz;
          IF CType (t) # NIL AND sz = LeafSize (CType (t)) THEN
            m.ct := CType (t);
          ELSIF sz > 0 AND RecordStruct (t) # NIL THEN
            m.struct := RecordStruct (t);
          END;
        END;
        IF m.ct # NIL THEN
          m.decl := m.ct;
          m.typed := m.off MOD CAlign (m.size) = 0;
        ELSIF m.struct # NIL THEN
          m.decl := m.struct.name;
          m.typed := m.off MOD m.struct.align = 0;
        END;
        (* an initializer: one leaf of the whole scalar, or none *)
        FOR j := 0 TO ls.n - 1 DO
          WITH l = ls.l[j] DO
            IF l.off < m.off + m.size AND m.off < l.off + LeafSize (l.ct) THEN
              IF m.ct # NIL AND l.off = m.off AND LeafSize (l.ct) = m.size
                 AND m.init = NIL THEN
                m.init := l.e;  m.decl := l.ct;  m.ct := l.ct;
              ELSE
                m.typed := FALSE;
              END;
            END;
          END;
        END;
        IF m.typed THEN
          nm := CName (Ident (MSIR.GlobalName (g)));
          WHILE names.get (nm, r) DO nm := nm & "_" END;
          EVAL names.put (nm, NIL);
          m.member := nm;
          list[n] := m;  INC (n);
        END;
      END;
    END;
    (* by offset, and no two overlapping *)
    FOR i := 1 TO n - 1 DO
      m := list[i];
      VAR j := i;
      BEGIN
        WHILE j > 0 AND list[j - 1].off > m.off DO list[j] := list[j - 1];  DEC (j) END;
        list[j] := m;
      END;
    END;
    gmem := NEW (REF ARRAY OF GMember, n);
    prevEnd := -1;  sz := 0;
    FOR i := 0 TO n - 1 DO
      IF list[i].off >= prevEnd THEN
        gmem[sz] := list[i];  INC (sz);  prevEnd := list[i].off + list[i].size;
      END;
    END;
    gmem := SubCopy (gmem, sz);
    FOR i := 0 TO sz - 1 DO
      gmem[i].path := segName[lay.dseg.index] & "." & gmem[i].member;
    END;
  END PlanGlobals;

PROCEDURE SubCopy (a: REF ARRAY OF GMember;  n: INTEGER): REF ARRAY OF GMember =
  VAR r := NEW (REF ARRAY OF GMember, n);
  BEGIN
    r^ := SUBARRAY (a^, 0, n);
    RETURN r;
  END SubCopy;

(* The typed global the symbol value v addresses at its start, or NIL. *)
PROCEDURE GlobalAt (v: MSIR.Value): GMember =
  VAR loc := SymLoc (MSIR.ValueName (v));  off: INTEGER;
  BEGIN
    IF loc = NIL OR loc.s # lay.dseg OR gmem = NIL THEN RETURN NIL END;
    off := loc.off;
    IF MSIR.GetValueKind (v) = ValueKind.StructFieldRef THEN
      INC (off, MSIR.GetStructFieldOffset (v));
    END;
    FOR i := 0 TO LAST (gmem^) DO
      IF gmem[i].off = off THEN RETURN gmem[i] END;
    END;
    RETURN NIL;
  END GlobalAt;

PROCEDURE EmitConstArray (e: Emitter;  it: ConstArrayItem) =
  VAR ls := NEW (Leaves);  t := MSIR.ConstArrayEltType (it.ca);  a: INTEGER;
      sz := Size (t, a);
  BEGIN
    FOR j := 0 TO MSIR.ConstArrayEltCount (it.ca) - 1 DO
      EVAL Flatten (NIL, ls, it.off + j * sz, MSIR.ConstArrayElt (it.ca, j), t);
    END;
    EmitLeaves (e, it, ls);
  END EmitConstArray;

(*------------------------------------------------------- constant images *)

(* Initialized data: a constant's image is its scalar leaves, each a
   member of its C type at its offset, as MSIRToM3CG.InitConst lays them
   out; the bytes between them are zero. *)
TYPE
  Leaf = RECORD off: INTEGER;  ct, e: TEXT END;
  Leaves = REF RECORD n := 0;  l: REF ARRAY OF Leaf := NIL END;

PROCEDURE AddLeaf (ls: Leaves;  off: INTEGER;  ct, e: TEXT) =
  VAR j: INTEGER;  nl: REF ARRAY OF Leaf;
  BEGIN
    IF ls.l = NIL THEN ls.l := NEW (REF ARRAY OF Leaf, 16) END;
    IF ls.n = NUMBER (ls.l^) THEN
      nl := NEW (REF ARRAY OF Leaf, 2 * ls.n);
      SUBARRAY (nl^, 0, ls.n) := ls.l^;  ls.l := nl;
    END;
    j := ls.n;  (* in offset order *)
    WHILE j > 0 AND ls.l[j - 1].off > off DO ls.l[j] := ls.l[j - 1];  DEC (j) END;
    ls.l[j] := Leaf {off, ct, e};
    INC (ls.n);
  END AddLeaf;

(* The alignment C gives a struct member, or a global, of a scalar type
   of this size: CTarget.ScalarAlign's, but for an 8-byte scalar on a
   32-bit target its C ABI's (Target.Align64On32: 4 under the i386
   System V ABI, 8 under Visual C++'s and ARM's EABI), since the members
   between which MSIRToC leaves no padding must be where C puts them, not
   only no less aligned. *)
PROCEDURE CAlign (bytes: INTEGER): INTEGER =
  BEGIN
    IF bytes = 8 AND Target.Word.size = 32 THEN
      RETURN MAX (Target.Longint.align DIV 8, 4);
    END;
    RETURN CTarget.ScalarAlign (bytes);
  END CAlign;

(* The scalar size of a leaf of C type ct. *)
PROCEDURE LeafSize (ct: TEXT): INTEGER =
  BEGIN
    IF Text.Equal (ct, "ADDRESS") THEN RETURN Target.Address.bytes END;
    IF Text.Equal (ct, "INT8") OR Text.Equal (ct, "UINT8") THEN RETURN 1 END;
    IF Text.Equal (ct, "INT16") OR Text.Equal (ct, "UINT16") THEN RETURN 2 END;
    IF Text.Equal (ct, "INT32") OR Text.Equal (ct, "UINT32")
       OR Text.Equal (ct, "REAL") THEN RETURN 4 END;
    IF Text.Equal (ct, "EXTENDED") THEN
      IF CTarget.ExtendedIsFloat128 () THEN RETURN 16 END;
      RETURN 8;
    END;
    RETURN 8;
  END LeafSize;

(* Add v, of type t, at off to ls (emitting), or check that it can be
   (w # NIL: say why not).  As MSIRToM3CG.InitConst. *)
PROCEDURE Flatten (w: Why;  ls: Leaves;  off: INTEGER;  v: MSIR.Value;
                   t: MSIR.T): BOOLEAN =
  VAR name := MSIR.ValueName (v);
  PROCEDURE One (ct, e: TEXT): BOOLEAN =
    BEGIN
      IF off MOD CAlign (LeafSize (ct)) # 0 THEN
        IF w # NIL THEN Fail (w, "data: misaligned constant") END;
        RETURN FALSE;
      END;
      IF ls # NIL THEN AddLeaf (ls, off, ct, e) END;
      RETURN TRUE;
    END One;
  PROCEDURE Ptr (loc: Loc;  extra: INTEGER): BOOLEAN =
    BEGIN
      IF loc = NIL THEN
        IF w # NIL THEN Fail (w, "data: constant of an unknown symbol") END;
        RETURN FALSE;
      END;
      IF ls = NIL THEN RETURN One ("ADDRESS", NIL) END;
      RETURN One ("ADDRESS", SegAddr (loc.s, loc.off + extra));
    END Ptr;
  VAR ok := TRUE;
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt =>
        VAR x := MSIR.GetTIntVal (v);
        BEGIN
          IF IsWideSet (t) THEN
            FOR k := 0 TO SetBytes (t) DIV Target.Integer.bytes - 1 DO
              x := MSIRLayout.WideWord (MSIR.GetTIntVal (v), k);
              IF NOT TInt.EQ (x, TInt.Zero) THEN
                ok := ok AND Flatten1 (w, ls, off + k * Target.Integer.bytes, IntC,
                                       IntLit (x, MSIR.TI (Target.Integer.size)));
              END;
            END;
            RETURN ok;
          ELSIF TInt.EQ (x, TInt.Zero) THEN
            RETURN TRUE;
          ELSIF IsPtr (t) THEN
            (* an address constant other than NIL: its bits *)
            RETURN One (IntC, IntLit (x, MSIR.TI (Target.Integer.size)));
          ELSIF MSIRLayout.IsOddInt (t) THEN
            VAR n := MSIRLayout.OddIntBytes (t);  b: Target.Int;
            BEGIN
              FOR k := 0 TO n - 1 DO
                EVAL TWord.Extract (x, MSIRLayout.OddIntShift (k, n), 8, b);
                ok := ok AND Flatten1 (w, ls, off + k, "UINT8", IntLit (b, MSIR.TW (8)));
              END;
              RETURN ok;
            END;
          ELSIF CType (t) = NIL THEN
            IF w # NIL THEN Fail (w, "data: constant " & TypeText (t)) END;
            RETURN FALSE;
          ELSE
            RETURN One (CType (t), IntLit (MSIRLayout.Canon (x, IntBits (t)), t));
          END;
        END;
    | ValueKind.ConstFloat =>
        IF CType (MSIR.ValueType (v)) = NIL THEN
          IF w # NIL THEN Fail (w, "data: constant " & TypeText (t)) END;
          RETURN FALSE;
        END;
        IF ls = NIL THEN RETURN One (CType (MSIR.ValueType (v)), NIL) END;
        RETURN One (CType (MSIR.ValueType (v)), Val (v));
    | ValueKind.ConstNil => RETURN TRUE;
    | ValueKind.ConstProc =>
        IF ls = NIL THEN RETURN One ("ADDRESS", NIL) END;
        RETURN One ("ADDRESS", "(ADDRESS)&" & DeclareProc (MSIR.GetConstProc (v)));
    | ValueKind.ConstTextLit =>
        RETURN Ptr (SymLoc ("@textlit_" & Fmt.Int (MSIR.GetTextLitUID (v))),
                    Target.Address.bytes);
    | ValueKind.ConstStruct =>
        (* a record laid out as bits is declared as bytes: take the layout
           from the value *)
        IF MSIR.Kind (t) # TypeKind.Struct THEN t := MSIR.ValueType (v) END;
        FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
          ok := ok AND Flatten (w, ls, off + MSIRLayout.FieldOffset (t, i),
                                MSIR.GetConstStructField (v, i),
                                MSIR.StructField (t, i).type);
        END;
        RETURN ok;
    | ValueKind.ConstAggArray =>
        IF MSIR.Kind (t) # TypeKind.FixedArray
           OR (MSIR.Kind (MSIR.ValueType (v)) = TypeKind.FixedArray
               AND MSIR.Kind (MSIR.FixedArrayElt (MSIR.ValueType (v)))
                     = TypeKind.Struct) THEN
          t := MSIR.ValueType (v);
        END;
        VAR elt := MSIR.FixedArrayElt (t);  a: INTEGER;  sz := Size (elt, a);
        BEGIN
          FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
            ok := ok AND Flatten (w, ls, off + i * sz,
                                  MSIR.GetConstStructField (v, i), elt);
          END;
        END;
        RETURN ok;
    | ValueKind.StructFieldRef =>
        RETURN Ptr (SymLoc (name), MSIR.GetStructFieldOffset (v));
    ELSE
      IF name # NIL AND HasPrefix (name, "@") THEN RETURN Ptr (SymLoc (name), 0) END;
      IF w # NIL THEN Fail (w, "data: constant of an unknown kind") END;
      RETURN FALSE;
    END;
  END Flatten;

(* A leaf of C type ct with value e at off. *)
PROCEDURE Flatten1 (w: Why;  ls: Leaves;  off: INTEGER;  ct, e: TEXT): BOOLEAN =
  BEGIN
    IF off MOD CAlign (LeafSize (ct)) # 0 THEN
      IF w # NIL THEN Fail (w, "data: misaligned constant") END;
      RETURN FALSE;
    END;
    IF ls # NIL THEN AddLeaf (ls, off, ct, e) END;
    RETURN TRUE;
  END Flatten1;

(* Item it as its leaves, at their offsets, with zero bytes between. *)
PROCEDURE EmitLeaves (e: Emitter;  it: Item;  ls: Leaves) =
  VAR cur := it.off;  end := it.off + it.size;  k := 0;  first := TRUE;
  PROCEDURE Name (): TEXT =
    BEGIN
      IF first THEN first := FALSE;  RETURN e.mem END;
      INC (k);
      RETURN e.mem & "_" & Fmt.Int (k);
    END Name;
  PROCEDURE Sep () =
    BEGIN
      IF NOT first THEN Wr.PutText (e.inits, ", ") END;
    END Sep;
  BEGIN
    FOR i := 0 TO ls.n - 1 DO
      WITH l = ls.l[i] DO
        <* ASSERT l.off >= cur AND l.off + LeafSize (l.ct) <= end *>
        IF l.off > cur THEN
          Sep ();
          Wr.PutText (e.fields, "  UINT8 " & Name () & "[" & Fmt.Int (l.off - cur) & "];\n");
          Wr.PutText (e.inits, "{0}");
        END;
        Sep ();
        Wr.PutText (e.fields, "  " & l.ct & " " & Name () & ";\n");
        Wr.PutText (e.inits, l.e);
        cur := l.off + LeafSize (l.ct);
      END;
    END;
    IF end > cur OR first THEN
      Sep ();
      Wr.PutText (e.fields, "  UINT8 " & Name () & "[" & Fmt.Int (MAX (end - cur, 1)) & "];\n");
      Wr.PutText (e.inits, "{0}");
    END;
  END EmitLeaves;

PROCEDURE EmitSpace (e: Emitter;  it: SpaceItem) =
  BEGIN
    EmitZero (e, it);
  END EmitSpace;

(* An RT0 record's initializer: its fields' values in order. *)
PROCEDURE RecInit (r: RT;  READONLY vals: ARRAY OF TEXT): TEXT =
  VAR f := RTFields (r);  wr := TextWr.New ();  k := 0;
  BEGIN
    rtUsed[r] := TRUE;
    Wr.PutText (wr, "{");
    FOR i := 0 TO LAST (f^) DO
      IF i > 0 THEN Wr.PutText (wr, ", ") END;
      IF B (f[i].bits) > k THEN Wr.PutText (wr, "{0}, ") END;
      Wr.PutText (wr, vals[i]);
      k := B (f[i].bits) + FKSize (f[i].kind);
    END;
    IF RTSize (r) > k THEN Wr.PutText (wr, ", {0}") END;
    Wr.PutText (wr, "}");
    RETURN TextWr.ToText (wr);
  END RecInit;

PROCEDURE EmitProcInfo (e: Emitter;  it: ProcInfoItem) =
  VAR n := it.size DIV B (M3RT.PI_SIZE);  k := 0;  p: MSIR.Proc;
  BEGIN
    rtUsed[RT.ProcInfo] := TRUE;
    Wr.PutText (e.fields, "  " & RTName[RT.ProcInfo] & " " & e.mem & "["
                          & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR i := 0 TO MSIR.ModuleProcCount (mod) - 1 DO
      p := MSIR.ModuleProc (mod, i);
      IF MSIR.ProcBlockCount (p) > 0 THEN
        IF k > 0 THEN Wr.PutText (e.inits, ",") END;
        Wr.PutText (e.inits, "\n    " & RecInit (RT.ProcInfo, ARRAY OF TEXT {
          "(ADDRESS)&" & ProcRef (p), PtrInit (lay.cseg, it.names[i]) }));
        INC (k);
      END;
    END;
    WHILE k < n DO
      IF k > 0 THEN Wr.PutText (e.inits, ",") END;
      Wr.PutText (e.inits, "\n    " & RecInit (RT.ProcInfo, ARRAY OF TEXT {"0", "0"}));
      INC (k);
    END;
    Wr.PutText (e.inits, "}");
  END EmitProcInfo;

PROCEDURE EmitModuleInfo (e: Emitter;  <*UNUSED*> it: ModuleInfoItem) =
  VAR imports := "0";
  BEGIN
    Wr.PutText (e.fields, "  " & RTName[RT.ModuleInfo] & " " & e.mem & ";\n");
    IF MSIR.ModuleImportBinderCount (mod) > 0 THEN
      VAR r: REFANY;
      BEGIN
        EVAL lay.syms.get (modName & "_M3_imp.0", r);
        imports := PtrInit (lay.dseg, NARROW (r, Loc).off);
      END;
    END;
    Wr.PutText (e.inits, RecInit (RT.ModuleInfo, ARRAY OF TEXT {
      PtrInit (lay.cseg, lay.fileOff),
      PtrInit (lay.dseg, lay.firstTC),
      PtrInit (lay.dseg, lay.lastTL),
      PtrInit (lay.dseg, lay.fullRevOff),
      PtrInit (lay.dseg, lay.partRevOff),
      PtrInit (lay.cseg, lay.procInfoOff),
      "0",
      PtrInit (lay.cseg, lay.gcMapOff),
      PtrInit (lay.cseg, lay.gcMapOff),
      imports,
      "0",
      "(ADDRESS)&" & CName (BinderName ()),
      Fmt.Int (MSIR.ModuleGcFlags (mod)) }));
  END EmitModuleInfo;

PROCEDURE EmitImports (e: Emitter;  it: ImportsItem) =
  VAR n := MSIR.ModuleImportBinderCount (mod);  next: TEXT;
  BEGIN
    rtUsed[RT.ImportInfo] := TRUE;
    Wr.PutText (e.fields, "  " & RTName[RT.ImportInfo] & " " & e.mem & "["
                          & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN Wr.PutText (e.inits, ",") END;
      next := "0";
      IF k < n - 1 THEN
        next := "(ADDRESS)&" & segName[lay.dseg.index] & "." & e.mem
                  & "[" & Fmt.Int (k + 1) & "]";
      END;
      Wr.PutText (e.inits, "\n    " & RecInit (RT.ImportInfo, ARRAY OF TEXT {
        "0", "(ADDRESS)&" & CName (MSIR.ModuleImportBinder (mod, k)), next }));
    END;
    Wr.PutText (e.inits, "}");
    <* ASSERT it.size = n * B (M3RT.II_SIZE) *>
  END EmitImports;

PROCEDURE EmitTypeLink (e: Emitter;  it: TypeLinkItem) =
  BEGIN
    Wr.PutText (e.fields, "  " & RTName[RT.TypeLink] & " " & e.mem & ";\n");
    Wr.PutText (e.inits, RecInit (RT.TypeLink, ARRAY OF TEXT {
      PtrInit (lay.dseg, it.prev), Fmt.Int (MSIR.TypeLinkUID (it.tl)) }));
  END EmitTypeLink;

PROCEDURE EmitRevs (e: Emitter;  it: RevItem) =
  VAR n := it.size DIV B (M3RT.RV_SIZE);  k := 0;  r: MSIR.Revelation;
  BEGIN
    Wr.PutText (e.fields, "  " & RTName[RT.Revelation] & " " & e.mem & "["
                          & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR i := 0 TO MSIR.ModuleRevelationCount (mod) - 1 DO
      r := MSIR.ModuleRevelation (mod, i);
      IF MSIR.RevelationIsPartial (r) = it.partial THEN
        IF k > 0 THEN Wr.PutText (e.inits, ",") END;
        Wr.PutText (e.inits, RecInit (RT.Revelation, ARRAY OF TEXT {
          Fmt.Int (MSIR.RevelationLhsUID (r)), Fmt.Int (MSIR.RevelationRhsUID (r)) }));
        INC (k);
      END;
    END;
    WHILE k < n DO
      IF k > 0 THEN Wr.PutText (e.inits, ",") END;
      Wr.PutText (e.inits, RecInit (RT.Revelation, ARRAY OF TEXT {"0", "0"}));
      INC (k);
    END;
    Wr.PutText (e.inits, "}");
  END EmitRevs;

PROCEDURE EmitExc (e: Emitter;  it: ExcItem) =
  BEGIN
    Wr.PutText (e.fields, "  " & RTName[RT.ExceptionDesc] & " " & e.mem & ";\n");
    Wr.PutText (e.inits, RecInit (RT.ExceptionDesc, ARRAY OF TEXT {
      Fmt.Int (MSIR.ExcDescUID (it.d)), PtrInit (lay.cseg, it.name),
      Fmt.Int (ORD (MSIR.ExcDescImplicit (it.d))) }));
  END EmitExc;

(*------------------------------------------------------------ typecells *)

(* The runtime record of typecell d. *)
PROCEDURE TypecellRT (d: MSIR.TypeDesc): RT =
  BEGIN
    CASE MSIR.TypeDescKind (d) OF
    | TK_Obj => RETURN RT.ObjectTypecell;
    | TK_Array => RETURN RT.ArrayTypecell;
    ELSE RETURN RT.Typecell;
    END;
  END TypecellRT;

(* An object typecell whose methods are set by a link procedure with a
   method declared under an opaque supertype names that type's typecell
   through a type link, as MSIRToM3CG requires. *)
PROCEDURE CheckTypecell (w: Why;  d: MSIR.TypeDesc) =
  BEGIN
    IF MSIR.TypeDescKind (d) = TK_Obj AND MethodMode (d) = LinkMode.Inits THEN
      FOR j := 0 TO MSIR.TypeDescMethodInitCount (d) - 1 DO
        IF NOT MSIR.TypeDescMethodInitBaseKnown (d, j)
           AND SymLoc ("@tl_obj_" & Fmt.Int (MSIR.TypeDescMethodInitDeclUID (d, j))) = NIL THEN
          Fail (w, "method of unlinked type");
        END;
      END;
    END;
  END CheckTypecell;

(* The C name of the procedure whose linker name is sym (a typecell's init
   procedure or a method): the unit's own, or one it already declares, or
   declared as void (void), as M3C imports it. *)
PROCEDURE ProcByName (sym: TEXT): TEXT =
  VAR c := CName (sym);  r: REFANY;  p: MSIR.Proc;
  BEGIN
    IF protos.get (c, r) THEN RETURN c END;
    FOR i := 0 TO MSIR.ModuleProcCount (mod) - 1 DO
      p := MSIR.ModuleProc (mod, i);
      IF MSIR.ProcBlockCount (p) > 0 AND Text.Equal (ProcSym (p), c) THEN
        RETURN DeclareProc (p);
      END;
    END;
    EVAL protos.put (c, NIL);
    Wr.PutText (protoWr, "void __cdecl " & c & "(void);\n");
    RETURN c;
  END ProcByName;

VAR linkName: REF ARRAY OF TEXT;  (* per TypecellItem.index: its link procedure *)

(* The link procedures of the unit's object typecells, which store their
   methods in the method suite RTLinker allocates (OTC_defaultMethods):
   static void <Mod>_<typecell>_linkproc (ADDRESS tp), as MSIRToM3CG's. *)
PROCEDURE GenLinkProcs (wr: Wr.T) =
  VAR mode: LinkMode;  d: MSIR.TypeDesc;  n, ms: TEXT;
  BEGIN
    linkName := NEW (REF ARRAY OF TEXT, lay.typecells);
    FOR i := 0 TO lay.dseg.items.size () - 1 DO
      TYPECASE lay.dseg.items.get (i) OF
      | TypecellItem (it) =>
          d := it.d;  mode := LinkMode.None;
          IF MSIR.TypeDescKind (d) = TK_Obj THEN mode := MethodMode (d) END;
          IF mode IN SET OF LinkMode {LinkMode.Inits, LinkMode.Slots} THEN
            n := CName (Ident (modName & "_" & MSIR.TypeDescName (d) & "_linkproc"));
            linkName[it.index] := n;
            EVAL protos.put (n, NIL);
            Wr.PutText (protoWr, "static void __cdecl " & n & "(ADDRESS tp);\n");
            Wr.PutText (wr, "\nstatic void __cdecl " & n & "(ADDRESS tp)\n{\n"
              & "  ADDRESS m = m3_ld_ADDRESS(" & Offset ("tp", B (M3RT.OTC_defaultMethods))
              & ");\n");
            ms := "m";
            IF mode = LinkMode.Inits THEN
              FOR j := 0 TO MSIR.TypeDescMethodInitCount (d) - 1 DO
                IF MSIR.TypeDescMethodInitProc (d, j) # NIL THEN
                  VAR off := MSIR.TypeDescMethodInitOff (d, j);  at: TEXT;
                  BEGIN
                    IF MSIR.TypeDescMethodInitBaseKnown (d, j) THEN
                      at := Offset (ms, MSIR.TypeDescMethodInitBase (d, j) + off);
                    ELSE
                      (* + the declaring type's OTC_methodOffset, through
                         the type link to its typecell *)
                      at := Offset ("((ADDRESS)((size_t)m + (size_t)m3_ld_" & IntC & "("
                              & Offset ("m3_ld_ADDRESS(" & SymAddr ("@tl_obj_" & Fmt.Int (
                                  MSIR.TypeDescMethodInitDeclUID (d, j)), 0) & ")",
                                        B (M3RT.OTC_methodOffset)) & ")))", off);
                    END;
                    Wr.PutText (wr, "  m3_st_ADDRESS(" & at & ", (ADDRESS)&"
                      & ProcByName (MSIR.TypeDescMethodInitProc (d, j)) & ");\n");
                  END;
                END;
              END;
            ELSE
              FOR j := 0 TO MSIR.TypeDescMethodCount (d) - 1 DO
                IF MSIR.TypeDescMethod (d, j) # NIL THEN
                  Wr.PutText (wr, "  m3_st_ADDRESS(" & Offset (ms, j * Target.Address.bytes)
                    & ", (ADDRESS)&" & ProcByName (MSIR.TypeDescMethod (d, j)) & ");\n");
                END;
              END;
            END;
            Wr.PutText (wr, "}\n");
          END;
      ELSE
      END;
    END;
  END GenLinkProcs;

PROCEDURE EmitTypecell (e: Emitter;  it: TypecellItem) =
  VAR d := it.d;  r := TypecellRT (d);  fp := "{";  ip := "0";
      vals: REF ARRAY OF TEXT;  ipName := MSIR.TypeDescInitProcName (d);
  BEGIN
    rtUsed[r] := TRUE;
    Wr.PutText (e.fields, "  " & RTName[r] & " " & e.mem & ";\n");
    FOR i := 0 TO 7 DO
      IF i > 0 THEN fp := fp & "," END;
      fp := fp & Fmt.Int (MSIR.TypeDescFPByte (d, i));
    END;
    fp := fp & "}";
    IF ipName # NIL THEN ip := "(ADDRESS)&" & ProcByName (ipName) END;
    vals := NEW (REF ARRAY OF TEXT, NUMBER (RTFields (r)^));
    SUBARRAY (vals^, 0, 15) := ARRAY OF TEXT {
      "0", Lit64 (MSIR.TypeDescUID (d)), fp,
      Fmt.Int (ORD (MSIR.TypeDescTraced (d))), Fmt.Int (MSIR.TypeDescKind (d)),
      "0", Fmt.Int (MSIR.TypeDescAlign (d)), Lit64 (MSIR.TypeDescSize (d)),
      PtrInit (lay.cseg, it.typeMap), PtrInit (lay.cseg, it.gcMap),
      PtrInit (lay.cseg, it.desc), ip, PtrInit (lay.cseg, it.brand),
      PtrInit (lay.cseg, it.name), PtrInit (lay.dseg, it.next) };
    CASE r OF
    | RT.ObjectTypecell =>
        VAR lp := "0";
        BEGIN
          IF linkName[it.index] # NIL THEN lp := "(ADDRESS)&" & linkName[it.index] END;
          SUBARRAY (vals^, 15, 7) := ARRAY OF TEXT {
            Lit64 (MSIR.TypeDescParentUID (d)), lp, "0", "0",
            Lit64 (MSIR.TypeDescMethodBytes (d)), PtrInit (lay.cseg, it.methods), "0" };
        END;
    | RT.ArrayTypecell =>
        SUBARRAY (vals^, 15, 2) := ARRAY OF TEXT {
          Lit64 (MSIR.TypeDescNDimensions (d)), Lit64 (MSIR.TypeDescElementSize (d)) };
    ELSE
    END;
    Wr.PutText (e.inits, RecInit (r, vals^));
  END EmitTypecell;

(* The RT0 brand record (Brand.Compile): an INTEGER count of the
   characters' bytes, then the characters and a NUL character. *)
PROCEDURE EmitBrand (e: Emitter;  it: BrandItem) =
  VAR cb: INTEGER;  chars := MSIR.TypeDescBrand (it.d, cb);
      n := it.size - Target.Integer.bytes;
  BEGIN
    Wr.PutText (e.fields, "  " & IntC & " " & e.mem & ";\n  UINT8 " & e.mem
                          & "_chars[" & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, Fmt.Int (NUMBER (chars^)) & ", {");
    FOR i := 0 TO n - 1 DO
      IF i > 0 THEN Wr.PutText (e.inits, ",") END;
      IF i < NUMBER (chars^) THEN Wr.PutText (e.inits, Fmt.Int (chars[i]))
      ELSE Wr.PutText (e.inits, "0") END;
    END;
    Wr.PutText (e.inits, "}");
  END EmitBrand;

(* An object typecell's method list (LinkMode.Table): its procedures. *)
PROCEDURE EmitMethods (e: Emitter;  it: MethodsItem) =
  VAR n := MSIR.TypeDescMethodCount (it.d);
  BEGIN
    Wr.PutText (e.fields, "  ADDRESS " & e.mem & "[" & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR j := 0 TO n - 1 DO
      IF j > 0 THEN Wr.PutText (e.inits, ", ") END;
      Wr.PutText (e.inits, "(ADDRESS)&" & ProcByName (MSIR.TypeDescMethod (it.d, j)));
    END;
    Wr.PutText (e.inits, "}");
  END EmitMethods;

(* The unit's large globals, each zero-filled storage of its own, which
   the module's global struct points to (a global initializer), and its
   <*EXTERNAL*> variables (D28), C symbols named as declared. *)
PROCEDURE GenBacking (wr: Wr.T) =
  BEGIN
    FOR b := 0 TO lay.backing.size () - 1 DO
      WITH bs = NARROW (lay.backing.get (b), Backing) DO
        IF bs.external THEN
          Wr.PutText (wr, "extern UINT8 " & segName[bs.seg.index] & "[];\n");
        ELSE
          Wr.PutText (wr, "static M3_ALIGNED(" & Fmt.Int (MAX (bs.align, 1))
            & ") UINT8 " & segName[bs.seg.index] & "["
            & Fmt.Int (MAX (bs.seg.size, 1)) & "];\n");
        END;
      END;
    END;
  END GenBacking;

(* A TYPECASE's table (RTHooks.TypecaseCell): per clause, defn (resolved
   by ScanTypecase) and the type's uid; the ELSE clause's 0 ends it. *)
PROCEDURE EmitTypecase (e: Emitter;  it: TypecaseItem) =
  VAR n := MSIR.InsnTypecaseClauseCount (it.insn);
  BEGIN
    Wr.PutText (e.fields, "  struct { ADDRESS defn; " & IntC & " uid; } "
                          & e.mem & "[" & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN Wr.PutText (e.inits, ", ") END;
      Wr.PutText (e.inits, "{0, " & Lit64 (MSIR.InsnTypecaseClause (it.insn, k).uid) & "}");
    END;
    Wr.PutText (e.inits, "}");
  END EmitTypecase;

(*---------------------------------------------------------- TEXT literals *)

(* A TEXT literal is a TextLiteral.T in the constant segment (MSIRLayout):
   its RefHeader, then the object: its method suite (the unit's five
   TextLit hooks, shared), its length, and its characters with a NUL.  The
   TEXT is the address of the object, past the header. *)
PROCEDURE TextLitAddr (v: MSIR.Value): TEXT =
  VAR loc := SymLoc ("@textlit_" & Fmt.Int (MSIR.GetTextLitUID (v)));
  BEGIN
    RETURN SegAddr (loc.s, loc.off + Target.Address.bytes);
  END TextLitAddr;

PROCEDURE EmitTextMethods (e: Emitter;  <*UNUSED*> it: TextMethodsItem) =
  BEGIN
    Wr.PutText (e.fields, "  ADDRESS " & e.mem & "[5];\n");
    Wr.PutText (e.inits, "{");
    FOR i := 0 TO 4 DO
      IF i > 0 THEN Wr.PutText (e.inits, ", ") END;
      Wr.PutText (e.inits, "(ADDRESS)&" & DeclareProc (MSIR.ModuleRtHook (mod,
        VAL (ORD (MSIR.RtHook.TextLitInfo) + i, MSIR.RtHook))));
    END;
    Wr.PutText (e.inits, "}");
  END EmitTextMethods;

PROCEDURE EmitTextLit (e: Emitter;  it: TextLitItem) =
  VAR chars := MSIR.ModuleTextLitChars (mod, it.uid);
      cnt := MSIR.ModuleTextLitCnt (mod, it.uid);
      ptr := Target.Address.bytes;  n := it.size - 3 * ptr;
  BEGIN
    Wr.PutText (e.fields, "  " & IntC & " " & e.mem & ";  /* header */\n"
      & "  ADDRESS " & e.mem & "_methods;\n  " & IntC & " " & e.mem & "_cnt;\n"
      & "  UINT8 " & e.mem & "_chars[" & Fmt.Int (n) & "];\n");
    Wr.PutText (e.inits, Lit64 (Word.Shift (M3RT.TEXT_typecode,
                                                M3RT.RH_shift (M3RT.RH_typecode_offset,
                                                               M3RT.RH_typecode_size)))
      & ", " & PtrInit (lay.cseg, it.methods) & ", " & Lit64 (cnt) & ", ");
    IF cnt >= 0 AND Printable (chars) AND Text.Length (chars) + 1 = n THEN
      Wr.PutText (e.inits, CString (chars));
    ELSE
      Wr.PutText (e.inits, "{");
      FOR i := 0 TO n - 1 DO
        IF i > 0 THEN Wr.PutText (e.inits, ",") END;
        IF i < Text.Length (chars) THEN
          Wr.PutText (e.inits, Fmt.Int (ORD (Text.GetChar (chars, i))));
        ELSE
          Wr.PutText (e.inits, "0");
        END;
      END;
      Wr.PutText (e.inits, "}");
    END;
  END EmitTextLit;

PROCEDURE Printable (t: TEXT): BOOLEAN =
  VAR c: CHAR;
  BEGIN
    FOR i := 0 TO Text.Length (t) - 1 DO
      c := Text.GetChar (t, i);
      IF c < ' ' OR c > '~' THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END Printable;

(* Where the symbol named n (MSIR's "@" name) is, or NIL. *)
PROCEDURE SymLoc (n: TEXT): Loc =
  VAR r: REFANY;
  BEGIN
    IF n = NIL THEN RETURN NIL END;
    IF HasPrefix (n, "@") THEN n := Text.Sub (n, 1) END;  (* a GlobalRef's may lack it *)
    IF lay.syms.get (n, r) THEN RETURN r END;
    RETURN NIL;
  END SymLoc;

(* The address of symbol n, plus off, as code computes it. *)
PROCEDURE SymAddr (n: TEXT;  off: INTEGER): TEXT =
  VAR loc := SymLoc (n);
  BEGIN
    <* ASSERT loc # NIL *>
    RETURN SegAddr (loc.s, loc.off + off);
  END SymAddr;

(* m3_fault (info): RTHooks.ReportFault (the module, info), for the checks
   and for unreachable code, as M3C's <Mod>_CRASH. *)
PROCEDURE GenFault (wr: Wr.T) =
  VAR h := MSIR.ModuleRtHook (mod, MSIR.RtHook.ReportFault);
      sym := DeclareProc (h);  pt0, pt1: TEXT;
  BEGIN
    pt0 := CType (MSIR.ValueType (MSIR.ProcParam (h, 0)));
    pt1 := CType (MSIR.ValueType (MSIR.ProcParam (h, 1)));
    Wr.PutText (wr, "static void __cdecl m3_fault(" & IntC & " info) { " & sym
      & "((" & pt0 & ")" & SymAddr ("@" & MSIR.ModuleInfoName (mod), 0)
      & ", (" & pt1 & ")info); }\n\n");
  END GenFault;

(* The binder: the unit's body if mode is not 0, then the address of the
   unit's data, whose ModuleInfo is first; at the body's END, as
   MSIRToM3CG.GenBinder. *)
PROCEDURE GenBinder (wr: Wr.T) =
  VAR body := BodyProc ();
  BEGIN
    Wr.PutText (wr, "ADDRESS __cdecl " & CName (BinderName ()) & "(" & IntC
                    & " mode)\n{\n");
    IF body # NIL THEN
      Wr.PutText (wr, "  if (mode != 0) " & DeclareProc (body) & "();\n");
    ELSE
      Wr.PutText (wr, "  (void)mode;\n");
    END;
    Wr.PutText (wr, "  return (ADDRESS)&" & segName[lay.dseg.index] & ";\n}\n");
  END GenBinder;

(*----------------------------------------- record and object types *)

(* The C struct of each record and object type a typed access names, from
   the module's type table (O24 decision 3), named T_<GlobalUID>: a member
   for each field, by its Modula-3 name, at the front end's offset, with
   explicit padding and a static assertion of each member's offset.  A
   field C cannot declare as a scalar member of its own size and offset,
   nor as an inline record's struct, is bytes; a field packed under a byte
   is padding.  An object type's struct holds the fields it declares, from
   the start of the object, or from its data where only the typecell knows
   where they start (MSIR.ObjectDataOffset). *)

TYPE
  Member = RECORD
    name  : TEXT := NIL;   (* its C name; NIL: none (padding) *)
    ct    : TEXT := NIL;   (* a scalar's C type or an inline struct's name;
                              NIL: bytes *)
    scalar:= FALSE;
    inner : CStruct := NIL;
    off, size := 0;        (* bytes *)
    bits  := FALSE;        (* a field of bits, with no name: its bytes are
                              not C's padding *)
    count := 0;            (* an array of count ct's (elem: of a struct);
                              declared typed so that C classes the struct
                              as C's own (ExtStruct), never accessed typed *)
    elem  : CStruct := NIL;
    align := 1;
  END;
  CStruct = REF RECORD
    uid   : INTEGER;
    t     : MSIR.T;
    name  : TEXT;
    mem   : REF ARRAY OF Member;  (* per field position in t *)
    size  := 0;  align := 1;      (* bytes, as C lays it out *)
    ok    := TRUE;                (* C lays it out at the front end's offsets *)
    done  := FALSE;               (* declared *)
    zero  : TEXT := NIL;          (* its zero initializer, braced to its first
                                     member (gcc's -Wmissing-braces) *)
  END;

VAR
  structs : TextRefTbl.T;  (* Fmt.Int (uid) -> CStruct, per unit *)
  typeWr  : TextWr.T;      (* the structs, each after those it holds *)

PROCEDURE Hex (uid: INTEGER): TEXT =
  BEGIN
    RETURN Fmt.Pad (Fmt.Unsigned (Word.And (uid, 16_FFFFFFFF), 16), 8, '0');
  END Hex;

PROCEDURE FieldCount (t: MSIR.T): INTEGER =
  BEGIN
    IF MSIR.Kind (t) = TypeKind.Object THEN RETURN MSIR.ObjectFieldCount (t) END;
    RETURN MSIR.StructFieldCount (t);
  END FieldCount;

PROCEDURE FieldAt (t: MSIR.T;  i: INTEGER): MSIR.Field =
  BEGIN
    IF MSIR.Kind (t) = TypeKind.Object THEN RETURN MSIR.ObjectField (t, i) END;
    RETURN MSIR.StructField (t, i);
  END FieldAt;

(* The position in t of the field of Modula-3 index index: an object
   type's own field of that index, or a record's of that index among its
   named fields; -1 if none (as MSIRVerifier.FieldPos). *)
PROCEDURE FieldPos (t: MSIR.T;  index: INTEGER): INTEGER =
  VAR k := 0;  nm: TEXT;
  BEGIN
    IF index < 0 THEN RETURN -1 END;
    IF MSIR.Kind (t) = TypeKind.Object THEN
      IF index < MSIR.ObjectFieldCount (t) THEN RETURN index END;
      RETURN -1;
    END;
    FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
      nm := MSIR.StructField (t, i).name;
      IF nm # NIL AND Text.Length (nm) > 0 THEN
        IF k = index THEN RETURN i END;
        INC (k);
      END;
    END;
    RETURN -1;
  END FieldPos;

(* The C struct of the record or object type uid, laid out, or NIL if the
   module's type table has no such type. *)
PROCEDURE StructOf (uid: INTEGER): CStruct =
  VAR r: REFANY;  t: MSIR.T;  cs: CStruct;  n, cur, a, mSize: INTEGER;
      f: MSIR.Field;  m: Member;  a0: INTEGER;
  BEGIN
    IF uid = 0 THEN RETURN NIL END;
    IF structs.get (Fmt.Int (uid), r) THEN RETURN r END;
    t := MSIR.ModuleType (mod, uid);
    IF t = NIL OR NOT MSIR.Kind (t) IN SET OF TypeKind {TypeKind.Struct,
                                                       TypeKind.Object} THEN
      RETURN NIL;
    END;
    n := FieldCount (t);
    cs := NEW (CStruct, uid := uid, t := t, name := "T_" & Hex (uid),
               mem := NEW (REF ARRAY OF Member, n));
    EVAL structs.put (Fmt.Int (uid), cs);
    cur := 0;  mSize := 0;
    FOR i := 0 TO n - 1 DO
      f := FieldAt (t, i);
      IF f.bitSize > 0 THEN mSize := MAX (mSize, f.offset + f.bitSize) END;
      m := Member {};
      IF f.name # NIL AND Text.Length (f.name) > 0 AND f.bitSize > 0
         AND f.offset MOD 8 = 0 AND f.bitSize MOD 8 = 0
         AND f.offset DIV 8 >= cur THEN
        m.name := VarName (f.name);
        m.off := f.offset DIV 8;
        m.size := f.bitSize DIV 8;
        a := 1;
        IF CType (f.type) # NIL AND NOT IsOddInt (f.type) AND Size (f.type, a0) = m.size
           AND m.off MOD CAlign (m.size) = 0 THEN
          m.ct := CType (f.type);  m.scalar := TRUE;
          a := CAlign (m.size);
        ELSIF MSIR.IsRecord (f.type) THEN
          m.inner := StructOf (MSIR.TypeUID (f.type));
          IF m.inner # NIL AND m.inner.ok AND m.inner.size = m.size
             AND m.off MOD m.inner.align = 0 THEN
            m.ct := m.inner.name;  a := m.inner.align;
          ELSE
            m.inner := NIL;
          END;
        ELSIF MSIR.Kind (f.type) = TypeKind.FixedArray THEN
          ArrayMember (m, f.type, a);
        END;
        m.align := a;
        cs.align := MAX (cs.align, a);
        cur := m.off + m.size;
      ELSIF f.name # NIL AND Text.Length (f.name) > 0 AND f.bitSize > 0 THEN
        m.bits := TRUE;
        m.off := f.offset DIV 8;
        m.size := (f.offset + f.bitSize + 7) DIV 8 - m.off;
      END;
      cs.mem[i] := m;
    END;
    (* a record is its size in Modula-3, rounded as C rounds it; an
       object type's struct ends after its last field *)
    cs.size := RoundUp (MAX ((mSize + 7) DIV 8, cur), cs.align);
    IF MSIR.Kind (t) = TypeKind.Struct
       AND cs.size # (mSize + 7) DIV 8 THEN
      cs.ok := FALSE;
    END;
    RETURN cs;
  END StructOf;

(* A fixed array member of type t: of a C scalar type, or of records C
   declares, declared as a C array of them. *)
PROCEDURE ArrayMember (VAR m: Member;  t: MSIR.T;  VAR a: INTEGER) =
  VAR e := MSIR.FixedArrayElt (t);  n := MSIR.FixedArrayLen (t);
      ea, es: INTEGER;  ecs: CStruct;
  BEGIN
    IF e = NIL OR n <= 0 THEN RETURN END;
    es := Size (e, ea);
    IF es <= 0 OR es * n # m.size
       OR (MSIR.ArrayStride (t) # 0 AND MSIR.ArrayStride (t) # es * 8) THEN
      RETURN;
    END;
    IF CType (e) # NIL AND NOT IsOddInt (e) AND es = LeafSize (CType (e))
       AND m.off MOD CAlign (es) = 0 THEN
      m.ct := CType (e);  m.count := n;  a := CAlign (es);
    ELSIF MSIR.IsRecord (e) THEN
      ecs := StructOf (MSIR.TypeUID (e));
      IF ecs # NIL AND ecs.ok AND ecs.size = es AND m.off MOD ecs.align = 0 THEN
        m.ct := ecs.name;  m.elem := ecs;  m.count := n;  a := ecs.align;
      END;
    END;
  END ArrayMember;

PROCEDURE RoundUp (n, a: INTEGER): INTEGER =
  BEGIN
    IF a <= 1 THEN RETURN n END;
    RETURN (n + a - 1) DIV a * a;
  END RoundUp;

(* Declare cs's struct, after the structs it holds. *)
(* The alignment C gives member m. *)
PROCEDURE MemAlign (READONLY m: Member): INTEGER =
  BEGIN
    RETURN m.align;
  END MemAlign;

PROCEDURE DeclareStruct (cs: CStruct) =
  VAR cur, bits := 0;  m: Member;  nm := MSIR.StructName (cs.t);
  BEGIN
    IF cs.done THEN RETURN END;
    cs.done := TRUE;
    FOR i := 0 TO LAST (cs.mem^) DO
      IF cs.mem[i].inner # NIL THEN DeclareStruct (cs.mem[i].inner) END;
      IF cs.mem[i].elem # NIL THEN DeclareStruct (cs.mem[i].elem) END;
    END;
    IF MSIR.Kind (cs.t) = TypeKind.Object THEN nm := MSIR.ObjectName (cs.t) END;
    IF nm = NIL OR Text.Length (nm) = 0 THEN nm := "anonymous" END;
    Wr.PutText (typeWr, "typedef struct " & cs.name & " {  /* "
                        & Ident (nm) & " */\n");
    cs.zero := "{{0}}";  (* a first member of bytes *)
    FOR i := 0 TO LAST (cs.mem^) DO
      IF cs.mem[i].name # NIL THEN
        IF cs.mem[i].off = 0 THEN
          IF cs.mem[i].inner # NIL THEN cs.zero := "{" & cs.mem[i].inner.zero & "}"
          ELSIF cs.mem[i].elem # NIL THEN cs.zero := "{{" & cs.mem[i].elem.zero & "}}"
          ELSIF cs.mem[i].count > 0 THEN cs.zero := "{{0}}"
          ELSIF cs.mem[i].ct # NIL THEN cs.zero := "{0}"
          END;
        END;
        EXIT;
      END;
    END;
    (* padding only where C's own alignment would not put it: a padding
       member is bytes, and the C ABIs class an eightbyte holding bytes
       and a float as integer, so a record passed by value to C (ExtStruct)
       must have none where C has none (p428).  Bytes that hold a field of
       bits (up to `bits') are not padding (p514) *)
    FOR i := 0 TO LAST (cs.mem^) DO
      m := cs.mem[i];
      IF m.bits THEN bits := MAX (bits, m.off + m.size) END;
      IF m.name # NIL THEN
        IF m.off > cur
           AND (bits > cur OR RoundUp (cur, MemAlign (m)) # m.off) THEN
          Wr.PutText (typeWr, "  UINT8 _pad" & Fmt.Int (i) & "["
                              & Fmt.Int (m.off - cur) & "];\n");
        END;
        IF m.ct # NIL AND m.count > 0 THEN
          Wr.PutText (typeWr, "  " & m.ct & " " & m.name & "[" & Fmt.Int (m.count) & "];\n");
        ELSIF m.ct # NIL THEN
          Wr.PutText (typeWr, "  " & m.ct & " " & m.name & ";\n");
        ELSE
          Wr.PutText (typeWr, "  UINT8 " & m.name & "[" & Fmt.Int (m.size) & "];\n");
        END;
        cur := m.off + m.size;
      END;
    END;
    IF cs.size > cur
       AND (bits > cur OR RoundUp (cur, cs.align) # cs.size) THEN
      Wr.PutText (typeWr, "  UINT8 _end[" & Fmt.Int (cs.size - cur) & "];\n");
    ELSIF cur = 0 THEN
      Wr.PutText (typeWr, "  UINT8 _empty[1];\n");
    END;
    Wr.PutText (typeWr, "} " & cs.name & ";\n");
    FOR i := 0 TO LAST (cs.mem^) DO
      m := cs.mem[i];
      IF m.name # NIL THEN
        Assert (typeWr, "M3_OFFSETOF(" & cs.name & ", " & m.name & ") == "
                        & Fmt.Int (m.off));
      END;
    END;
    Assert (typeWr, "sizeof(" & cs.name & ") == " & Fmt.Int (MAX (cs.size, 1)));
  END DeclareStruct;

(* The struct and member a field.addr names, if an access of type t
   through it is typed: the field is a scalar member of t's C type, in a
   record or object type the module does not pun (O25), at the offset the
   field.addr adds from its base. *)
PROCEDURE TypedField (i: MSIR.Insn;  t: MSIR.T;  VAR cs: CStruct;
                      VAR k: INTEGER): BOOLEAN =
  VAR uid := MSIR.InsnTypeUid (i);  ct := CType (t);
  BEGIN
    IF ct = NIL OR NOT MSIR.ModuleTypedMemory (mod) OR uid = 0
       OR MSIR.ModuleIsPunned (mod, uid) THEN
      RETURN FALSE;
    END;
    cs := StructOf (uid);
    IF cs = NIL OR NOT cs.ok THEN RETURN FALSE END;
    CASE MSIR.InsnFieldIn (i) OF
    | MSIR.FieldIn.Record =>
        IF MSIR.Kind (cs.t) # TypeKind.Struct THEN RETURN FALSE END;
    | MSIR.FieldIn.Object =>
        IF MSIR.Kind (cs.t) # TypeKind.Object
           OR MSIR.ObjectDataOffset (cs.t) < 0 THEN RETURN FALSE END;
    | MSIR.FieldIn.ObjectData =>
        IF MSIR.Kind (cs.t) # TypeKind.Object
           OR MSIR.ObjectDataOffset (cs.t) >= 0 THEN RETURN FALSE END;
    END;
    k := FieldPos (cs.t, MSIR.InsnFieldIndex (i));
    RETURN k >= 0 AND cs.mem[k].scalar AND Text.Equal (cs.mem[k].ct, ct)
           AND cs.mem[k].off = MSIR.InsnExtractIdx (i);
  END TypedField;

(* The place of type cs at addr, as a C lvalue, or NIL if addr names none:
   a local of cs's struct, or an inline member of cs's struct in a place.
   root is the value the place's text reads: the local, or the base of the
   outermost member access; addr itself if there is no place. *)
PROCEDURE Place (addr: MSIR.Value;  cs: CStruct;  VAR root: MSIR.Value): TEXT =
  VAR vi := InfoOf (addr);  d: MSIR.Insn;  outer: CStruct;  k: INTEGER;
      p: TEXT;
  BEGIN
    root := addr;
    IF vi = NIL AND IsSymbol (addr) THEN
      VAR g := GlobalAt (addr);
      BEGIN
        IF g # NIL AND g.struct = cs THEN RETURN g.path END;
      END;
      RETURN NIL;
    END;
    IF vi = NIL OR vi.def = NIL THEN RETURN NIL END;
    IF vi.kind = VKind.Alloca THEN
      IF vi.struct = cs THEN RETURN vi.c END;
      RETURN NIL;
    END;
    d := vi.def;
    IF MSIR.InsnOp (d) # Op.FieldAddr OR NOT MSIR.ModuleTypedMemory (mod)
       OR MSIR.ModuleIsPunned (mod, MSIR.InsnTypeUid (d)) THEN
      RETURN NIL;
    END;
    outer := StructOf (MSIR.InsnTypeUid (d));
    IF outer = NIL OR NOT outer.ok OR MSIR.InsnFieldIn (d) # MSIR.FieldIn.Record THEN
      RETURN NIL;
    END;
    k := FieldPos (outer.t, MSIR.InsnFieldIndex (d));
    IF k < 0 OR outer.mem[k].inner # cs
       OR outer.mem[k].off # MSIR.InsnExtractIdx (d) THEN
      RETURN NIL;
    END;
    p := Place (MSIR.InsnOperand (d, 0), outer, root);
    IF p = NIL THEN
      IF IsSymbol (root) OR IsSlot (root) THEN root := addr;  RETURN NIL END;
      p := "((" & outer.name & "*)" & Val (root) & ")->";
    ELSE
      p := p & ".";
    END;
    DeclareStruct (outer);
    RETURN p & outer.mem[k].name;
  END Place;

(* Is v an alloca? *)
PROCEDURE IsSlot (v: MSIR.Value): BOOLEAN =
  VAR vi := InfoOf (v);
  BEGIN
    RETURN vi # NIL AND vi.kind = VKind.Alloca;
  END IsSlot;

(* Is v the address of a symbol: the unit's data?  Its user globals are
   bytes until step 3 lays them out by type, so no typed access is made
   through them. *)
PROCEDURE IsSymbol (v: MSIR.Value): BOOLEAN =
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.StructFieldRef, ValueKind.GlobalRef => RETURN TRUE;
    | ValueKind.InsnResult => RETURN MSIR.ValueDefInsn (v) = NIL;
    ELSE RETURN FALSE;
    END;
  END IsSymbol;

(*----------------------------------------------------------- ex_frame EH *)

(* D26 scopes on the C path, ex_frame only (O24 decision 1), as
   MSIRToM3CG lowers them to ex_frame, so that its units and MSIRToC's
   interoperate: entering a protected scope (TRY EXCEPT, TRY FINALLY, LOCK)
   links an EF1 frame (RTHooks.PushEFrame) and calls setjmp on a jmp_buf
   of its own; a raise longjmps back, the runtime having unlinked the
   frame, to the scope's pad, where the activation is the frame's info.
   An Except scope's pad dispatches on the exception's uid to its handler
   or re-raises; a Finally scope's records Sel_Exc and runs its FINALLY
   code, whose end_finally continues the outcome its selector holds
   (MSIREHPlan).  Most FINALLY code, and every LOCK, needs no pad: the
   runtime calls the code, a procedure, or releases the mutex itself
   (MSIROutline.ForFrames); such a scope links an EF2 or EF4 frame and calls
   no setjmp (MSIREHPlan.HasPad).  Leaving scopes normally unlinks their
   frames at once (RTHooks.PopEFrame of the outermost one's next).  A procedure with a
   RAISES check links an EF3 (or, for RAISES {}, an EF) frame at its entry
   and unlinks it at each return.

   C's rule (C11 7.13.2.1): after a longjmp, an automatic object changed
   since the setjmp is indeterminate unless it is volatile (#1638).  In a
   procedure that calls setjmp, the frames, selectors and saved result are
   volatile, and so is every slot (variable) that code in a protected
   scope changes or lets out, every slot whose address the procedure lets
   out anywhere, and every SSA value made in a protected scope and read
   outside it.  An SSA value made before a setjmp is not changed after it.
   M3C, which has no scopes to go by, makes every automatic of such a
   function volatile. *)

TYPE
  EHS = REF RECORD
    s      : MSIR.Scope;
    x      : MSIREHPlan.Exits;
    frame  : TEXT := NIL;   (* protected: its frame, *)
    rt     := RT.EF1;       (* of this type *)
    jb     : TEXT := NIL;   (* protected, with a pad: its jmp_buf *)
    pad    : TEXT := NIL;   (* and the pad's label *)
    sel    : TEXT := NIL;   (* Finally: its selector, if read *)
    ends   := FALSE;        (* Finally: its code ends with end_finally *)
    (* ex_seh only (SEH section below) *)
    act    : TEXT := NIL;   (* Except, Finally as a handler: its activation *)
    corner := FALSE;        (* Finally: lowered as a handler *)
    tryL   : TEXT := NIL;   (* protected: the label before its __try *)
    endL   : TEXT := NIL;   (* Finally: the label ending its __try body *)
    fendL  : TEXT := NIL;   (* Finally: the label ending its __finally *)
    code   : MSIR.Scope := NIL;  (* Finally: its FinallyCode scope *)
  END;

VAR
  ehOn     := FALSE;          (* the procedure has scopes or a RAISES frame *)
  ehs      : REF ARRAY OF EHS := NIL;
  rframe   : TEXT := NIL;     (* its RAISES frame *)
  rclass   : M3RT.HandlerClass;
  retSlot  : TEXT := NIL;     (* a RETURN's value while FINALLY code runs *)
  curScope : MSIR.Scope := NIL;
  usesSetjmp := FALSE;        (* the unit *)
  atomicsUsed := FALSE;       (* the unit *)
  seh      := FALSE;          (* ex_seh: Target.Has_SEH (SEH section) *)
  usesSEH  := FALSE;          (* the unit calls RTExSeh's filters *)

(* The ex_frame checks MSIRToM3CG makes (its CheckScopes). *)
PROCEDURE CheckScopes (w: Why;  p: MSIR.Proc) =
  VAR s: MSIR.Scope;  h: MSIR.Handler;  b: MSIR.Block;  i: MSIR.Insn;
      t: MSIR.T;
  BEGIN
    FOR k := 0 TO MSIR.ProcScopeCount (p) - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Except THEN
        FOR j := 0 TO MSIR.ScopeHandlerCount (s) - 1 DO
          h := MSIR.ScopeHandler (s, j);
          IF MSIR.BlockParamCount (h.entry) = 1 AND NOT MSIR.ExcDescArgByRef (h.exc) THEN
            t := MSIR.ValueType (MSIR.BlockParamValue (h.entry, 0));
            IF IsFloat (t) AND NOT MSIR.BitWidth (t) IN SET OF [0..128] {32, 64} THEN
              Fail (w, "exception argument: float of "
                         & Fmt.Int (MSIR.BitWidth (t)) & " bits by value");
            ELSIF CType (t) # NIL AND NOT IsPtr (t)
                  AND MSIR.BitWidth (t) > Target.Address.size THEN
              (* the activation's argument is a word: the front end passes
                 a wider argument by reference *)
              Fail (w, "exception argument wider than a word by value");
            END;
          END;
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.UnwindTo AND MSIR.InsnBrArgCount (i, 0) > 0
           AND MSIREHPlan.FirstFinally (MSIR.BlockScope (b), MSIR.InsnBrTarget (i, 0),
                                        FALSE) # NIL THEN
          Fail (w, "unwind_to with arguments through FINALLY");
        END;
      END;
    END;
  END CheckScopes;

PROCEDURE IsHandlerEntry (p: MSIR.Proc;  b: MSIR.Block): BOOLEAN =
  VAR s: MSIR.Scope;
  BEGIN
    FOR k := 0 TO MSIR.ProcScopeCount (p) - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Except THEN
        FOR j := 0 TO MSIR.ScopeHandlerCount (s) - 1 DO
          IF MSIR.ScopeHandler (s, j).entry = b THEN RETURN TRUE END;
        END;
      END;
    END;
    RETURN FALSE;
  END IsHandlerEntry;

PROCEDURE Vol (vi: VInfo): TEXT =
  BEGIN
    IF vi.volatile THEN RETURN "volatile " END;
    RETURN "";
  END Vol;

PROCEDURE EHOf (s: MSIR.Scope): EHS =
  BEGIN
    RETURN ehs[MSIR.ScopeIndex (s)];
  END EHOf;

(* The address of protected scope e's activation: its frame's info. *)
PROCEDURE ActOf (e: EHS): TEXT =
  BEGIN
    IF seh THEN RETURN "((ADDRESS)&" & e.act & ")" END;
    RETURN "((ADDRESS)&" & e.frame & ".info_exception)";
  END ActOf;

(* Does block b run where a longjmp may come back to a setjmp of its
   procedure: in a protected scope with a pad? *)
PROCEDURE InProtected (b: MSIR.Block): BOOLEAN =
  VAR s := MSIR.BlockScope (b);
  BEGIN
    WHILE s # NIL DO
      IF MSIREHPlan.HasPad (s) THEN RETURN TRUE END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN FALSE;
  END InProtected;

(* p's scopes and RAISES frame, named; its slots that must be volatile. *)
PROCEDURE SetupEH (p: MSIR.Proc) =
  VAR n := MSIR.ProcScopeCount (p);  plan: MSIREHPlan.T;  s: MSIR.Scope;
      e: EHS;  returns, pads := FALSE;  rt := MSIR.ProcResultType (p);
      b: MSIR.Block;  i: MSIR.Insn;  vi: VInfo;  prot: BOOLEAN;  op: Op;
  BEGIN
    ehs := NIL;  rframe := NIL;  retSlot := NIL;
    IF NOT ehOn THEN RETURN END;
    IF seh THEN SetupSEH (p);  RETURN END;
    IF n > 1 THEN
      plan := MSIREHPlan.Plan (p);
      ehs := NEW (REF ARRAY OF EHS, n);
      FOR k := 0 TO n - 1 DO
        s := MSIR.ProcScopeAt (p, k);
        e := NEW (EHS, s := s, x := plan[k]);
        ehs[k] := e;
        IF MSIREHPlan.IsProtected (s) AND NOT MSIREHPlan.HasPad (s) THEN
          IF MSIR.ScopeCleanup (s) # NIL THEN e.rt := RT.EF2 ELSE e.rt := RT.EF4 END;
          rtUsed[e.rt] := TRUE;
          e.frame := Unique ("_frame");
        ELSIF MSIREHPlan.IsProtected (s) THEN
          pads := TRUE;  usesSetjmp := TRUE;
          rtUsed[RT.EF1] := TRUE;
          e.frame := Unique ("_frame");  e.jb := Unique ("_jmpbuf");
          e.pad := Unique ("L__pad");
        END;
      END;
      (* a selector is read by its FINALLY code's end_finally, or by a
         handler.activation in it; a saved result by the return a chain
         of end_finallys reaches *)
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          IF MSIR.InsnOp (i) = Op.EndFinally THEN
            e := EHOf (MSIR.ScopeOwner (MSIR.BlockScope (b)));
            e.ends := TRUE;
            (* no exception enters FINALLY code without a pad, and then one
               outcome needs no selector *)
            IF e.sel = NIL
               AND (e.pad # NIL OR e.x.targets.size () + ORD (e.x.returns) > 1) THEN
              e.sel := Unique ("_sel");
            END;
          ELSIF MSIR.InsnOp (i) = Op.HandlerActivation THEN
            e := EHOf (MSIREHPlan.HandlerOwner (MSIR.BlockScope (b)));
            IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Finally AND e.sel = NIL THEN
              e.sel := Unique ("_sel");
            END;
          END;
        END;
      END;
      FOR k := 0 TO n - 1 DO
        e := ehs[k];
        IF e.ends AND e.x.returns AND NOT returns THEN
          s := MSIREHPlan.FirstFinally (MSIR.ScopeParent (e.s), NIL, TRUE);
          WHILE s # NIL AND EHOf (s).ends DO
            s := MSIREHPlan.FirstFinally (MSIR.ScopeParent (s), NIL, TRUE);
          END;
          returns := s = NIL;
        END;
      END;
      IF returns AND rt # NIL AND MSIR.Kind (rt) # TypeKind.Void THEN
        retSlot := Unique ("_result");
      END;
    END;
    IF MSIR.ProcChecksRaises (p) THEN
      rframe := Unique ("_raises");
      IF MSIR.ProcRaisesCount (p) = 0 THEN
        rclass := M3RT.HandlerClass.RaisesNone;  rtUsed[RT.EF] := TRUE;
      ELSE
        rclass := M3RT.HandlerClass.Raises;  rtUsed[RT.EF3] := TRUE;
      END;
    END;
    IF NOT pads THEN RETURN END;  (* no setjmp *)
    (* the slots code in a protected scope changes or lets out, and the
       slots whose address the procedure lets out anywhere (a callee may
       change them while a setjmp waits) *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      prot := InProtected (b);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        op := MSIR.InsnOp (i);
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          IF NOT (op = Op.Load AND k = 0)
             AND (prot OR NOT (op IN SET OF Op {Op.Store, Op.GcStore} AND k = 1)) THEN
            vi := InfoOf (MSIR.InsnOperand (i, k));
            IF vi # NIL AND vi.kind = VKind.Alloca THEN vi.volatile := TRUE END;
          END;
        END;
        IF prot AND op IN SET OF Op {Op.Store, Op.GcStore} THEN
          vi := InfoOf (AccessRoot (i));
          IF vi # NIL AND vi.kind = VKind.Alloca THEN vi.volatile := TRUE END;
        END;
      END;
    END;
    IF allVolatile THEN
      (* @M3msircallvolatile: every local, as M3C does, to bisect a miss *)
      VAR it := vals.iterate ();  k: TEXT;  r: REFANY;
      BEGIN
        WHILE it.next (k, r) DO
          IF NARROW (r, VInfo).kind # VKind.Param THEN NARROW (r, VInfo).volatile := TRUE END;
        END;
      END;
      RETURN;
    END;
    (* the SSA values made in a protected scope and read outside it *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
        InfoOf (MSIR.BlockParamValue (b, k)).scope := MSIR.BlockScope (b);
      END;
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnResult (i) # NIL AND MSIR.InsnOp (i) # Op.Alloca THEN
          InfoOf (MSIR.InsnResult (i)).scope := MSIR.BlockScope (b);
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          VolIfOut (MSIR.InsnOperand (i, k), MSIR.BlockScope (b));
        END;
        IF MSIR.InsnOp (i) IN SET OF Op {Op.Br, Op.CondBr, Op.UnwindTo} THEN
          FOR t := 0 TO ORD (MSIR.InsnOp (i) = Op.CondBr) DO
            FOR j := 0 TO MSIR.InsnBrArgCount (i, t) - 1 DO
              VolIfOut (MSIR.InsnBrArg (i, t, j), MSIR.BlockScope (b));
            END;
          END;
        END;
      END;
    END;
  END SetupEH;

(* Mark v volatile if it is made in a protected scope that a block of
   scope 'use' is not in: there, a longjmp may have passed its setjmp. *)
PROCEDURE VolIfOut (v: MSIR.Value;  use: MSIR.Scope) =
  VAR vi := InfoOf (v);  x: MSIR.Scope;
  BEGIN
    IF vi = NIL OR vi.scope = NIL OR vi.kind = VKind.Alloca THEN RETURN END;
    x := vi.scope;
    WHILE x # NIL DO
      IF MSIREHPlan.HasPad (x) AND NOT Within (use, x) THEN
        vi.volatile := TRUE;  RETURN;
      END;
      x := MSIR.ScopeParent (x);
    END;
  END VolIfOut;

PROCEDURE Within (s, outer: MSIR.Scope): BOOLEAN =
  BEGIN
    WHILE s # NIL DO
      IF s = outer THEN RETURN TRUE END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN FALSE;
  END Within;

PROCEDURE DeclareEH () =
  BEGIN
    IF seh THEN DeclareSEH ();  RETURN END;
    IF ehs # NIL THEN
      FOR k := 0 TO LAST (ehs^) DO
        WITH e = ehs[k] DO
          IF e.frame # NIL THEN
            Wr.PutText (decls, "  volatile " & RTName[e.rt] & " " & e.frame & ";\n");
            IF e.jb # NIL THEN Wr.PutText (decls, "  m3_jmp_buf " & e.jb & ";\n") END;
          END;
          IF e.sel # NIL THEN
            Wr.PutText (decls, "  volatile " & IntC & " " & e.sel & " = 0;\n");
          END;
        END;
      END;
    END;
    IF retSlot # NIL THEN
      Wr.PutText (decls, "  volatile " & RetText (curProc) & " " & retSlot & " = 0;\n");
    END;
    IF rframe # NIL THEN
      IF rclass = M3RT.HandlerClass.RaisesNone THEN
        Wr.PutText (decls, "  volatile " & RTName[RT.EF] & " " & rframe & ";\n");
      ELSE
        Wr.PutText (decls, "  volatile " & RTName[RT.EF3] & " " & rframe & ";\n");
      END;
    END;
  END DeclareEH;

(* At p's entry: link the frame that enforces its RAISES clause. *)
PROCEDURE PushRaisesFrame (p: MSIR.Proc) =
  BEGIN
    IF rframe = NIL OR seh THEN RETURN END;
    IF rclass = M3RT.HandlerClass.Raises THEN
      Put (rframe & ".raises = " & SegAddr (lay.cseg, MSIRLayout.RaisesOff (lay, p)) & ";");
    END;
    Put (rframe & ".eclass = " & Fmt.Int (ORD (rclass)) & ";");
    Put (HookSym (MSIR.RtHook.PushEFrame) & "((ADDRESS)&" & rframe & ");");
  END PushRaisesFrame;

(* Before a return: unlink the RAISES frame, and every frame above it. *)
PROCEDURE PopRaisesFrame () =
  BEGIN
    IF rframe # NIL AND NOT seh THEN
      Put (HookSym (MSIR.RtHook.PopEFrame) & "(" & rframe & ".next);");
    END;
  END PopRaisesFrame;

(* Entering protected scope e: link its frame, and set the place a raise
   comes back to, if it has a pad; setjmp's second return goes to it. *)
PROCEDURE LinkFrame (e: EHS) =
  VAR class := MSIREHPlan.FrameClass (e.s);
  BEGIN
    CASE class OF
    | M3RT.HandlerClass.Finally => Put (e.frame & ".info_exception = 0;");
    | M3RT.HandlerClass.Except =>
        Put (e.frame & ".handles = " & SegAddr (lay.cseg, MSIRLayout.HandlesOff (lay, e.s)) & ";");
    | M3RT.HandlerClass.Cleanup =>
        Put (e.frame & ".handler = (ADDRESS)" & Val (MSIR.ConstProcRef (MSIR.ScopeCleanup (e.s))) & ";");
        Put (e.frame & ".env = (ADDRESS)" & Val (MSIR.ScopeCleanupEnv (e.s)) & ";");
    | M3RT.HandlerClass.Lock =>
        Put (e.frame & ".mutex = (ADDRESS)" & Val (MSIR.ScopeMutex (e.s)) & ";");
    ELSE
    END;
    Put (e.frame & ".eclass = " & Fmt.Int (ORD (class)) & ";");
    Put (HookSym (MSIR.RtHook.PushEFrame) & "((ADDRESS)&" & e.frame & ");");
    IF e.jb = NIL THEN RETURN END;
    Put (e.frame & ".jmpbuf = (ADDRESS)" & e.jb & ";");
    Put ("if (m3_setjmp(" & e.jb & ") != 0) goto " & e.pad & ";");
  END LinkFrame;

(* Leaving scope 'from' for scope 'stop' (NIL: the procedure): unlink the
   frames of the protected scopes left, at once. *)
PROCEDURE PopFrames (from, stop: MSIR.Scope) =
  VAR x := from;  outer: EHS := NIL;
  BEGIN
    WHILE x # NIL AND x # stop DO
      IF MSIREHPlan.IsProtected (x) THEN outer := EHOf (x) END;
      x := MSIR.ScopeParent (x);
    END;
    IF outer # NIL THEN
      Put (HookSym (MSIR.RtHook.PopEFrame) & "(" & outer.frame & ".next);");
    END;
  END PopFrames;

(* Leave scopes from 'from': for a branch to target (with unwind_to i's
   arguments), or a return of v (NIL: the result is in retSlot, or there
   is none).  The first Finally scope left takes the outcome. *)
PROCEDURE Leave (from: MSIR.Scope;  target: MSIR.Block;  i: MSIR.Insn;
                 isReturn: BOOLEAN;  v: MSIR.Value) =
  VAR s := MSIREHPlan.FirstFinally (from, target, isReturn);  f: EHS;
  BEGIN
    IF seh THEN LeaveSEH (from, target, i, isReturn, v);  RETURN END;
    IF s # NIL THEN PopFrames (from, MSIR.ScopeParent (s))
    ELSIF isReturn THEN
      IF rframe = NIL THEN PopFrames (from, NIL) END;
    ELSE PopFrames (from, MSIR.BlockScope (target))
    END;
    IF s = NIL THEN
      IF isReturn THEN
        PopRaisesFrame ();
        IF v # NIL THEN
          Put ("return " & Cast (RetText (curProc), Val (v)) & ";");
        ELSIF retSlot # NIL THEN
          Put ("return " & retSlot & ";");
        ELSE
          Put ("return;");
        END;
      ELSE
        IF i # NIL THEN PassArgs (i, 0, target) END;
        Put ("goto " & LabelOf (target) & ";");
      END;
      RETURN;
    END;
    f := EHOf (s);
    IF isReturn THEN
      IF v # NIL AND retSlot # NIL THEN Put (retSlot & " = " & Val (v) & ";") END;
      SetSel (f, MSIREHPlan.Sel_Return);
    ELSE
      SetSel (f, MSIREHPlan.TargetCode (f.x, target));
    END;
    Put ("goto " & LabelOf (MSIR.ScopeFinally (s)) & ";");
  END Leave;

(* Record outcome code for Finally scope e's code, if anything reads it. *)
PROCEDURE SetSel (e: EHS;  code: INTEGER) =
  BEGIN
    IF e.sel # NIL THEN Put (e.sel & " = " & Fmt.Int (code) & ";") END;
  END SetSel;

(* After FINALLY code: continue the outcome its scope's selector holds. *)
PROCEDURE EndFinally (code: MSIR.Scope) =
  VAR f := EHOf (MSIR.ScopeOwner (code));  out := MSIR.ScopeParent (f.s);
  BEGIN
    IF seh AND NOT f.corner THEN
      (* the end of its __finally: the unwind, or the exit that left the
         __try, goes on *)
      Put ("goto " & RefLabel (f.fendL) & ";");
      RETURN;
    END;
    IF seh OR f.pad # NIL THEN
      Put ("if (" & f.sel & " == " & Fmt.Int (MSIREHPlan.Sel_Exc) & ") {");
      Reraise (f);
      Put ("}");
    ELSIF f.x.targets.size () = 1 AND NOT f.x.returns THEN
      Leave (out, f.x.targets.get (0), NIL, FALSE, NIL);
      RETURN;
    END;
    FOR k := 0 TO f.x.targets.size () - 1 DO
      Put ("if (" & f.sel & " == " & Fmt.Int (MSIREHPlan.FirstTarget + k) & ") {");
      Leave (out, f.x.targets.get (k), NIL, FALSE, NIL);
      Put ("}");
    END;
    IF f.x.returns THEN
      Leave (out, NIL, NIL, TRUE, NIL);
    ELSE
      Fault (M3CG.RuntimeError.UnhandledException, curLine);
    END;
  END EndFinally;

(* Re-raise the activation of e through the runtime's hook. *)
PROCEDURE Reraise (e: EHS) =
  BEGIN
    Put (HookSym (MSIR.RtHook.ResumeRaiseEx) & "(" & ActOf (e) & ");");
    Fault (M3CG.RuntimeError.UnhandledException, curLine);
  END Reraise;

(* The pads of p's protected scopes, reached by longjmp. *)
PROCEDURE GenPads () =
  VAR e: EHS;  h: MSIR.Handler;
  BEGIN
    IF ehs = NIL THEN RETURN END;
    FOR k := 0 TO LAST (ehs^) DO
      e := ehs[k];
      IF e.pad # NIL THEN
        Wr.PutText (body, e.pad & ":;\n");
        IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Except THEN
          (* find the handler by the exception's uid, or re-raise *)
          FOR j := 0 TO MSIR.ScopeHandlerCount (e.s) - 1 DO
            h := MSIR.ScopeHandler (e.s, j);
            IF h.exc = NIL THEN
              ToHandler (e, h);
              EXIT;
            END;
            Put ("if (m3_ld_" & IntC & "(" & e.frame & ".info_exception) == "
                 & Lit64 (MSIR.ExcDescUID (h.exc)) & ") {");
            ToHandler (e, h);
            Put ("}");
            IF j = MSIR.ScopeHandlerCount (e.s) - 1 THEN Reraise (e) END;
          END;
          IF MSIR.ScopeHandlerCount (e.s) = 0 THEN Reraise (e) END;
        ELSE
          SetSel (e, MSIREHPlan.Sel_Exc);
          Put ("goto " & LabelOf (MSIR.ScopeFinally (e.s)) & ";");
        END;
      END;
    END;
  END GenPads;

(* Go to handler h, passing the exception's argument from the activation's
   argument word, by value or by reference. *)
PROCEDURE ToHandler (e: EHS;  READONLY h: MSIR.Handler) =
  VAR v: MSIR.Value;  t: MSIR.T;  vi: VInfo;  arg: TEXT;
  BEGIN
    IF seh THEN arg := e.act & ".arg" ELSE arg := e.frame & ".info_arg" END;
    IF MSIR.BlockParamCount (h.entry) = 1 THEN
      v := MSIR.BlockParamValue (h.entry, 0);
      t := MSIR.ValueType (v);  vi := InfoOf (v);
      IF vi.uses > 0 THEN
        IF vi.arr THEN
          (* at once: the activation's copy is in the raiser's frame *)
          Put ("m3_memcpy((ADDRESS)" & vi.c & ", " & arg & ", " & Fmt.Int (vi.bytes) & ");");
        ELSIF MSIR.ExcDescArgByRef (h.exc) THEN
          Put (vi.c & " = m3_ld_" & vi.ct & "(" & arg & ");");
        ELSIF IsFloat (t) THEN
          (* the argument word's low bits, as the float's *)
          Put ("{ " & UType (MSIR.BitWidth (t)) & " _b = (" & UType (MSIR.BitWidth (t))
               & ")(size_t)" & arg & "; m3_memcpy((ADDRESS)&" & vi.c & ", &_b, sizeof _b); }");
        ELSIF IsPtr (t) THEN
          Put (vi.c & " = " & arg & ";");
        ELSE
          Put (vi.c & " = (" & vi.ct & ")(size_t)" & arg & ";");
        END;
      END;
    END;
    Put ("goto " & LabelOf (h.entry) & ";");
  END ToHandler;

(* The ex_frame exception list of an Except scope or a RAISES clause: the
   uids, then 0. *)
PROCEDURE EmitHandles (e: Emitter;  it: HandlesItem) =
  BEGIN
    Wr.PutText (e.fields, "  " & IntC & " " & e.mem & "[" & Fmt.Int (NUMBER (it.uids^) + 1) & "];\n");
    Wr.PutText (e.inits, "{");
    FOR k := 0 TO LAST (it.uids^) DO
      Wr.PutText (e.inits, Lit64 (it.uids[k]) & ", ");
    END;
    Wr.PutText (e.inits, "0}");
  END EmitHandles;

(*------------------------------------------------------------- ex_seh EH *)

(* D26 scopes under ex_seh (Target.Has_SEH: AMD64_NT, ARM64_NT; O24
   decision 1 as amended 2026-12-24): Windows structured exception handling
   in C, with Microsoft's __try, __except and __finally, against m3core's
   ex_seh runtime (RTExSeh).  A raise is RaiseException with Modula-3's
   code and the activation (RTHooks.Raise, as on the other models); the
   table-based unwinder of AMD64 and ARM64 Windows finds the handlers, so
   entering a TRY costs nothing.

   C's __try is lexical, where D26's scopes are a flat CFG, so the blocks
   are emitted by scope: each protected scope's blocks, and its child
   scopes', inside its __try, a Handler scope's (and a FINALLY lowered as a
   handler's) in its parent's region, and a TRY FINALLY's FINALLY code
   inside its __finally.  A branch into a protected scope goes to the label
   before its __try (C may not jump into a __try), a branch out of one is
   an ordinary goto, or return.

   - TRY EXCEPT: __try { body } __except (RTExSeh__Except (info, handles,
     &act)) { dispatch }.  The filter runs in the search phase, before
     anything unwinds: it claims a Modula-3 exception its handles list
     names (any, for ELSE: the list is NIL), and a hardware fault if the
     list names RuntimeError.E or is NIL (the fault becomes that exception
     only then, O22's lazy rule), copying the activation into the scope's
     act, from which the dispatch and handler.activation read it.
   - TRY FINALLY and LOCK: __try { body } __finally { FINALLY code }.  An
     exit (unwind_to, ret_through_envelope) leaving the body records its
     outcome in the scope's selector, as for ex_frame, and goes to the end
     of the __try body, so that the FINALLY code runs on the normal path,
     not by a local unwind; after the __finally the selector's outcome is
     continued.  For an exception the unwinder runs the __finally in its
     unwind phase; end_finally is the end of the __finally.  A __finally
     is never a handler, so an unhandled exception reaches RTExSeh's
     backstop with nothing run (#1637 does not arise).  FINALLY code that
     leaves it (RETURN, EXIT) is a return or goto out of the __finally:
     during an unwind Microsoft documents that as undefined (C4532), but
     MSVC ends the unwind there and continues at the target, the
     language's result (O22's measurements: x64 and x86, every
     configuration, 10^6 unwinds; MSIR-design O24 step 7o's choices).
   - A FINALLY whose code reads handler.activation, which a __finally
     cannot see, is lowered as a handler instead: __try { body } __except
     (RTExSeh__Except (info, NIL, &act)) { selector := Sel_Exc; FINALLY
     code }, the FINALLY code in the parent's region, as for ex_frame, its
     end_finally re-raising the activation (ResumeRaiseEx) for Sel_Exc.
     That is #1637's deviation (the FINALLY runs for an exception nothing
     handles) confined to such FINALLYs.
   - A RAISES check: the procedure's body in __try { } __except
     (RTExSeh__Raises (info, raises, &act)) { RTExSeh__Blocked (&act) }:
     the filter claims a Modula-3 exception the clause does not let out
     (not <*IMPLICIT*>, not listed), so that it unwinds to the procedure's
     boundary, its FINALLYs running, and is reported there, as RTExFrame
     reports it; a FINALLY that returns, exits or raises in the meantime
     replaces it.
   No local needs volatile: unlike setjmp's (C11 7.13.2.1), SEH's handlers
   see the locals as the __try left them (O22's measurements; checked by
   msir/test/ex_frame). *)

VAR
  sehOrder : RefSeq.T := NIL;           (* the procedure's emission order *)
  sehNext  : REF ARRAY OF MSIR.Block := NIL;  (* per block: the next one *)
  ract     : TEXT := NIL;               (* the RAISES check's activation *)

TYPE
  SehMark = {Block, Open, Close, Fin, ROpen, RClose};
  SehItem = REF RECORD
    mark : SehMark;
    bi   := -1;              (* Block *)
    e    : EHS := NIL;       (* Open, Close, Fin *)
    first: MSIR.Block := NIL;  (* Open, Close: the first block emitted after *)
    text : TEXT := NIL;      (* the marker's code (SehTexts) *)
  END;

(* A label that is emitted only if something names it (SehAssemble). *)
PROCEDURE RefLabel (l: TEXT): TEXT =
  BEGIN
    EVAL refd.put ("#" & l, NIL);
    RETURN l;
  END RefLabel;

PROCEDURE LabelRefd (l: TEXT): BOOLEAN =
  VAR r: REFANY;
  BEGIN
    RETURN l # NIL AND refd.get ("#" & l, r);
  END LabelRefd;

(* The protected scope whose entry b is, if a branch from curScope enters
   it: C may not jump into a __try, so such a branch goes to the label
   before it. *)
PROCEDURE EnteredScope (b: MSIR.Block): EHS =
  VAR s: MSIR.Scope;  e, r: EHS := NIL;
  BEGIN
    IF NOT seh OR ehs = NIL THEN RETURN NIL END;
    s := MSIR.BlockScope (b);
    (* the outermost of the scopes b is the entry of that the branch
       enters *)
    WHILE s # NIL AND MSIR.ScopeEntry (s) = b DO
      e := EHOf (s);
      IF e.tryL # NIL AND (curScope = NIL OR NOT Within (curScope, s)) THEN
        r := e;
      END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN r;
  END EnteredScope;

(* Is Finally scope f lowered as a handler: does its FINALLY code read
   handler.activation?  (FINALLY code that leaves it stays a __finally.) *)
PROCEDURE IsCorner (p: MSIR.Proc;  f: MSIR.Scope;  code: MSIR.Scope): BOOLEAN =
  VAR b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      IF Within (MSIR.BlockScope (b), code) THEN
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          CASE MSIR.InsnOp (i) OF
          | Op.HandlerActivation =>
              IF MSIREHPlan.HandlerOwner (MSIR.BlockScope (b)) = f THEN
                RETURN TRUE;
              END;
          ELSE
          END;
        END;
      END;
    END;
    RETURN FALSE;
  END IsCorner;

(* Move each FINALLY code that would put an __except inside its __finally
   into a procedure of its own (MSIROutline), called from the __finally,
   so that no __except is lexically inside a termination block: ARM64's
   MSVC refuses one (C2702), and the lowering is the same on every SEH
   target (Tony, 2026-12-29).  Such FINALLY code holds a TRY EXCEPT, or a
   FINALLY lowered as a handler (IsCorner).  The outermost first; the code
   moved is outlined again in its new procedure if it holds more. *)
PROCEDURE OutlineSEH (m: MSIR.Module) =
  VAR p: MSIR.Proc;  fc: MSIR.Scope;  k := 0;
  BEGIN
    WHILE k < MSIR.ModuleProcCount (m) DO
      p := MSIR.ModuleProc (m, k);
      IF MSIR.ProcBlockCount (p) > 0 THEN
        LOOP
          fc := HoldingExcept (p);
          IF fc = NIL THEN EXIT END;
          EVAL MSIROutline.Finally (m, p, fc);
        END;
      END;
      INC (k);
    END;
  END OutlineSEH;

(* p's first FinallyCode scope that is a __finally (its owner is not
   lowered as a handler) and holds an __except, or NIL.  A scope's parent
   comes before it, so the first is outermost. *)
PROCEDURE HoldingExcept (p: MSIR.Proc): MSIR.Scope =
  VAR fc, s: MSIR.Scope;
  BEGIN
    FOR k := 1 TO MSIR.ProcScopeCount (p) - 1 DO
      fc := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (fc) = MSIR.ScopeKind.FinallyCode
         AND NOT IsCorner (p, MSIR.ScopeOwner (fc), fc) THEN
        FOR j := k + 1 TO MSIR.ProcScopeCount (p) - 1 DO
          s := MSIR.ProcScopeAt (p, j);
          IF MSIR.ScopeIsAncestor (fc, s) THEN
            CASE MSIR.ScopeKindOf (s) OF
            | MSIR.ScopeKind.Except => RETURN fc;
            | MSIR.ScopeKind.Finally =>
                IF IsCorner (p, s, CodeOf (p, s)) THEN RETURN fc END;
            ELSE
            END;
          END;
        END;
      END;
    END;
    RETURN NIL;
  END HoldingExcept;

(* The FinallyCode scope of Finally scope f. *)
PROCEDURE CodeOf (p: MSIR.Proc;  f: MSIR.Scope): MSIR.Scope =
  VAR s: MSIR.Scope;
  BEGIN
    FOR k := 1 TO MSIR.ProcScopeCount (p) - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.FinallyCode
         AND MSIR.ScopeOwner (s) = f THEN
        RETURN s;
      END;
    END;
    <* ASSERT FALSE *>
  END CodeOf;

PROCEDURE SetupSEH (p: MSIR.Proc) =
  VAR n := MSIR.ProcScopeCount (p);  plan: MSIREHPlan.T;  s: MSIR.Scope;
      e: EHS;  rt := MSIR.ProcResultType (p);  returns := FALSE;
  BEGIN
    ract := NIL;
    plan := MSIREHPlan.Plan (p);
    ehs := NEW (REF ARRAY OF EHS, n);
    FOR k := 0 TO n - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      ehs[k] := NEW (EHS, s := s, x := plan[k]);
    END;
    FOR k := 0 TO n - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.FinallyCode THEN
        EHOf (MSIR.ScopeOwner (s)).code := s;
      END;
    END;
    FOR k := 0 TO n - 1 DO
      e := ehs[k];
      IF MSIREHPlan.IsProtected (e.s) THEN
        usesSEH := TRUE;
        e.tryL := Unique ("L_try");
        IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Except THEN
          e.act := Unique ("_act");
          rtUsed[RT.Activation] := TRUE;
        ELSE
          e.sel := Unique ("_sel");
          e.corner := IsCorner (p, e.s, e.code);
          IF e.corner THEN
            e.act := Unique ("_act");
            rtUsed[RT.Activation] := TRUE;
          ELSE
            e.endL := Unique ("L_tryend");
            e.fendL := Unique ("L_finend");
          END;
          returns := returns OR e.x.returns;
        END;
      END;
    END;
    IF returns AND rt # NIL AND MSIR.Kind (rt) # TypeKind.Void THEN
      retSlot := Unique ("_result");
    END;
    IF MSIR.ProcChecksRaises (p) THEN
      usesSEH := TRUE;
      rframe := Unique ("_raises");  (* only says there is a check *)
      ract := Unique ("_ract");
      rtUsed[RT.Activation] := TRUE;
    END;
  END SetupSEH;

PROCEDURE DeclareSEH () =
  BEGIN
    IF ehs # NIL THEN
      FOR k := 0 TO LAST (ehs^) DO
        WITH e = ehs[k] DO
          IF e.act # NIL THEN
            Wr.PutText (decls, "  " & RTName[RT.Activation] & " " & e.act & ";\n");
          END;
          IF e.sel # NIL THEN
            Wr.PutText (decls, "  " & IntC & " " & e.sel & " = 0;\n");
          END;
        END;
      END;
    END;
    IF retSlot # NIL THEN
      Wr.PutText (decls, "  " & RetText (curProc) & " " & retSlot & " = 0;\n");
    END;
    IF ract # NIL THEN
      Wr.PutText (decls, "  " & RTName[RT.Activation] & " " & ract & ";\n");
    END;
  END DeclareSEH;

(* Leave scopes from 'from' under ex_seh: for a branch to target (with
   unwind_to i's arguments), or a return of v (NIL: the result is in
   retSlot, or there is none).  The first Finally scope left takes the
   outcome: in its selector, then to the end of its __try body (or, for
   one lowered as a handler, to its FINALLY code); leaving only Except
   scopes is a goto or return. *)
PROCEDURE LeaveSEH (from: MSIR.Scope;  target: MSIR.Block;  i: MSIR.Insn;
                    isReturn: BOOLEAN;  v: MSIR.Value) =
  VAR s := MSIREHPlan.FirstFinally (from, target, isReturn);  f: EHS;
      save := curScope;
  BEGIN
    IF s = NIL THEN
      IF isReturn THEN
        IF v # NIL THEN
          Put ("return " & Cast (RetText (curProc), Val (v)) & ";");
        ELSIF retSlot # NIL THEN
          Put ("return " & retSlot & ";");
        ELSE
          Put ("return;");
        END;
      ELSE
        IF i # NIL THEN PassArgs (i, 0, target) END;
        curScope := from;
        Put ("goto " & LabelOf (target) & ";");
        curScope := save;
      END;
      RETURN;
    END;
    f := EHOf (s);
    IF isReturn THEN
      IF v # NIL AND retSlot # NIL THEN Put (retSlot & " = " & Val (v) & ";") END;
      SetSel (f, MSIREHPlan.Sel_Return);
    ELSE
      SetSel (f, MSIREHPlan.TargetCode (f.x, target));
    END;
    IF f.corner THEN
      Put ("goto " & LabelOf (MSIR.ScopeFinally (s)) & ";");
    ELSE
      Put ("goto " & RefLabel (f.endL) & ";");
    END;
  END LeaveSEH;

(* The child of scope x that s is in (s itself, or an ancestor of s whose
   parent is x), or NIL if s is not in x. *)
PROCEDURE ChildOf (x, s: MSIR.Scope): MSIR.Scope =
  BEGIN
    WHILE s # NIL DO
      IF MSIR.ScopeParent (s) = x THEN RETURN s END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN NIL;
  END ChildOf;

(* The order in which p's blocks are emitted under ex_seh, with the
   markers of the constructs around them (sehOrder), and each block's
   successor in it, if no marker comes between (sehNext). *)
PROCEDURE SehPlanOrder (p: MSIR.Proc) =
  VAR n := MSIR.ProcBlockCount (p);  done := NEW (REF ARRAY OF BOOLEAN, LAST (ehs^) + 1);
      root := MSIR.BlockScope (MSIR.ProcBlock (p, 0));
      it, prev: SehItem;

  PROCEDURE Add (m: SehMark;  e: EHS;  bi := -1) =
    BEGIN
      sehOrder.addhi (NEW (SehItem, mark := m, e := e, bi := bi));
    END Add;

  PROCEDURE Region (x: MSIR.Scope) =
    VAR s, c: MSIR.Scope;
    BEGIN
      FOR bi := 0 TO n - 1 DO
        s := MSIR.BlockScope (MSIR.ProcBlock (p, bi));
        IF s = x THEN
          Add (SehMark.Block, NIL, bi);
        ELSE
          c := ChildOf (x, s);
          IF c # NIL AND NOT done[MSIR.ScopeIndex (c)] THEN
            done[MSIR.ScopeIndex (c)] := TRUE;
            Child (c);
          END;
        END;
      END;
    END Region;

  PROCEDURE Child (c: MSIR.Scope) =
    VAR e := EHOf (c);
    BEGIN
      IF MSIREHPlan.IsProtected (c) THEN
        Add (SehMark.Open, e);
        Region (c);
        Add (SehMark.Close, e);
        IF MSIR.ScopeKindOf (c) = MSIR.ScopeKind.Finally AND NOT e.corner THEN
          done[MSIR.ScopeIndex (e.code)] := TRUE;
          Region (e.code);
          Add (SehMark.Fin, e);
        END;
      ELSIF MSIR.ScopeKindOf (c) = MSIR.ScopeKind.FinallyCode
            AND NOT EHOf (MSIR.ScopeOwner (c)).corner THEN
        (* inside its owner's __finally *)
      ELSE
        Region (c);  (* handler code, a FINALLY lowered as a handler's *)
      END;
    END Child;

  BEGIN
    sehOrder := NEW (RefSeq.T).init ();
    sehNext := NEW (REF ARRAY OF MSIR.Block, n);
    FOR k := 0 TO LAST (done^) DO done[k] := FALSE END;
    IF ract # NIL THEN Add (SehMark.ROpen, NIL) END;
    Region (root);
    IF ract # NIL THEN Add (SehMark.RClose, NIL) END;
    prev := NIL;
    FOR k := 0 TO sehOrder.size () - 1 DO
      it := sehOrder.get (k);
      IF prev # NIL AND prev.mark = SehMark.Block AND it.mark = SehMark.Block THEN
        sehNext[prev.bi] := MSIR.ProcBlock (p, it.bi);
      END;
      prev := it;
    END;
    (* the block an Open or Close marker falls into *)
    FOR k := 0 TO sehOrder.size () - 1 DO
      it := sehOrder.get (k);
      IF k + 1 < sehOrder.size () THEN
        prev := sehOrder.get (k + 1);
        IF prev.mark = SehMark.Block THEN it.first := MSIR.ProcBlock (p, prev.bi) END;
      END;
    END;
    <* ASSERT CountBlocks () = n *>
  END SehPlanOrder;

PROCEDURE CountBlocks (): INTEGER =
  VAR c := 0;
  BEGIN
    FOR k := 0 TO sehOrder.size () - 1 DO
      IF NARROW (sehOrder.get (k), SehItem).mark = SehMark.Block THEN INC (c) END;
    END;
    RETURN c;
  END CountBlocks;

(* Into the code the markers stand for, in each scope's region: "__try {",
   "} __except (...) { dispatch }", "} __finally {", the end of a
   __finally and the continuation of its selector's outcome, and the
   RAISES check's.  Before any label is emitted, since they name labels. *)
PROCEDURE SehTexts (p: MSIR.Proc) =
  VAR it: SehItem;  e: EHS;  head := body;  save := curScope;  out: MSIR.Scope;
      h: MSIR.Handler;  filter: TEXT;
  BEGIN
    FOR k := 0 TO sehOrder.size () - 1 DO
      it := sehOrder.get (k);
      e := it.e;
      body := TextWr.New ();
      CASE it.mark OF
      | SehMark.Block =>
      | SehMark.Open =>
          curScope := e.s;
          Wr.PutText (body, "  __try {\n");
          IF it.first # MSIR.ScopeEntry (e.s) THEN
            Put ("goto " & LabelOf (MSIR.ScopeEntry (e.s)) & ";");
          END;
      | SehMark.Close =>
          out := MSIR.ScopeParent (e.s);
          curScope := out;
          IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Except THEN
            filter := "0";
            FOR j := 0 TO MSIR.ScopeHandlerCount (e.s) - 1 DO
              IF MSIR.ScopeHandler (e.s, j).exc = NIL THEN filter := NIL END;
            END;
            IF filter # NIL THEN
              filter := SegAddr (lay.cseg, MSIRLayout.HandlesOff (lay, e.s));
            END;
            Wr.PutText (body, "  } __except ((int)RTExSeh__Except((ADDRESS)_exception_info(), "
                              & Cast ("ADDRESS", Nz (filter)) & ", (ADDRESS)&" & e.act & ")) {\n");
            (* the handler the filter found, by the exception's uid *)
            FOR j := 0 TO MSIR.ScopeHandlerCount (e.s) - 1 DO
              h := MSIR.ScopeHandler (e.s, j);
              IF h.exc = NIL THEN
                ToHandler (e, h);
                EXIT;
              END;
              Put ("if (m3_ld_" & IntC & "(" & e.act & ".exception) == "
                   & Lit64 (MSIR.ExcDescUID (h.exc)) & ") {");
              ToHandler (e, h);
              Put ("}");
            END;
            Fault (M3CG.RuntimeError.UnhandledException, curLine);
            Wr.PutText (body, "  }\n");
          ELSIF e.corner THEN
            Wr.PutText (body, "  } __except ((int)RTExSeh__Except((ADDRESS)_exception_info(), "
                              & "(ADDRESS)0, (ADDRESS)&" & e.act & ")) {\n");
            SetSel (e, MSIREHPlan.Sel_Exc);
            Put ("goto " & LabelOf (MSIR.ScopeFinally (e.s)) & ";");
            Wr.PutText (body, "  }\n");
          ELSE
            curScope := e.code;
            Wr.PutText (body, "  } __finally {\n");
            IF it.first # MSIR.ScopeFinally (e.s) THEN
              Put ("goto " & LabelOf (MSIR.ScopeFinally (e.s)) & ";");
            END;
          END;
      | SehMark.Fin =>
          (* after the __finally: continue the outcome the exit recorded *)
          out := MSIR.ScopeParent (e.s);
          curScope := out;
          FOR j := 0 TO e.x.targets.size () - 1 DO
            Put ("if (" & e.sel & " == " & Fmt.Int (MSIREHPlan.FirstTarget + j) & ") {");
            LeaveSEH (out, e.x.targets.get (j), NIL, FALSE, NIL);
            Put ("}");
          END;
          IF e.x.returns THEN
            LeaveSEH (out, NIL, NIL, TRUE, NIL);
          ELSE
            Fault (M3CG.RuntimeError.UnhandledException, curLine);
          END;
      | SehMark.ROpen =>
          Wr.PutText (body, "  __try {\n");
      | SehMark.RClose =>
          VAR raises := "0";
          BEGIN
            IF MSIR.ProcRaisesCount (p) > 0 THEN
              raises := SegAddr (lay.cseg, MSIRLayout.RaisesOff (lay, p));
            END;
            Wr.PutText (body, "  } __except ((int)RTExSeh__Raises((ADDRESS)_exception_info(), "
                              & Cast ("ADDRESS", raises) & ", (ADDRESS)&" & ract & ")) {\n");
            Put ("RTExSeh__Blocked((ADDRESS)&" & ract & ");");
            Wr.PutText (body, "  }\n");
            Fault (M3CG.RuntimeError.UnhandledException, curLine);
          END;
      END;
      it.text := TextWr.ToText (body);
    END;
    body := head;  curScope := save;
  END SehTexts;

PROCEDURE Nz (t: TEXT): TEXT =
  BEGIN
    IF t = NIL THEN RETURN "0" END;
    RETURN t;
  END Nz;

(* p's code in the order SehPlanOrder planned, each block's code from
   code[bi], each label where something names it. *)
PROCEDURE SehAssemble (p: MSIR.Proc;  READONLY code: ARRAY OF TEXT) =
  VAR it: SehItem;  b: MSIR.Block;  r: REFANY;
  BEGIN
    FOR k := 0 TO sehOrder.size () - 1 DO
      it := sehOrder.get (k);
      CASE it.mark OF
      | SehMark.Block =>
          b := MSIR.ProcBlock (p, it.bi);
          IF it.bi > 0 AND refd.get (MSIR.BlockLabel (b), r) THEN
            Wr.PutText (body, LabelOf (b) & ":;\n");
          END;
          Wr.PutText (body, code[it.bi]);
      | SehMark.Open =>
          IF LabelRefd (it.e.tryL) THEN Wr.PutText (body, it.e.tryL & ":;\n") END;
          Wr.PutText (body, it.text);
      | SehMark.Close =>
          IF LabelRefd (it.e.endL) THEN Wr.PutText (body, it.e.endL & ":;\n") END;
          Wr.PutText (body, it.text);
      | SehMark.Fin =>
          IF LabelRefd (it.e.fendL) THEN Wr.PutText (body, it.e.fendL & ":;\n") END;
          Wr.PutText (body, "  }\n");
          Wr.PutText (body, it.text);
      | SehMark.ROpen, SehMark.RClose =>
          Wr.PutText (body, it.text);
      END;
    END;
  END SehAssemble;

(* The prototypes of RTExSeh's filters (m3core's ex_seh runtime), as
   MSIRToC declares Modula-3 procedures, and of the intrinsic behind
   GetExceptionInformation, which a filter expression may call.  Not
   <excpt.h>, which in C defines try, except, finally and leave as macros,
   names a Modula-3 variable may have. *)
PROCEDURE SehLines (): TEXT =
  BEGIN
    RETURN "/* ex_seh: m3core's RTExSeh (O24 decision 1 as amended) */\n"
      & "void* __cdecl _exception_info(void);\n"
      & IntC & " __cdecl RTExSeh__Except(ADDRESS, ADDRESS, ADDRESS);\n"
      & IntC & " __cdecl RTExSeh__Raises(ADDRESS, ADDRESS, ADDRESS);\n"
      & "void __cdecl RTExSeh__Blocked(ADDRESS);\n";
  END SehLines;

(*------------------------------------------------------------ procedures *)

(* What each SSA value of the procedure being generated is in C. *)
TYPE
  VKind = {Local, Param, Alloca, Agg};
  VInfo = REF RECORD
    c     : TEXT := NIL;       (* its C name *)
    ct    : TEXT := NIL;       (* its C type (Local, Param, Alloca of a scalar) *)
    kind  := VKind.Local;
    uses  := 0;                (* reads, branch arguments included *)
    def   : MSIR.Insn := NIL;
    bytes := 0;  align := 1;   (* Alloca, Agg: its storage *)
    arr   := FALSE;            (* Alloca, Agg: a byte array *)
    spill : VInfo := NIL;      (* a Param and the Alloca that is it *)
    live  := FALSE;            (* some effect depends on it *)
    struct: CStruct := NIL;    (* an Alloca of a record type's C struct *)
    volatile := FALSE;         (* a longjmp may find it changed *)
    scope: MSIR.Scope := NIL;  (* a value made in a block: its scope *)
    from  : MSIR.Value := NIL; (* an aggregate its one store copies straight
                                  from this address (MergeCopies) *)
  END;

VAR
  vals   : TextRefTbl.T;   (* SSA name -> VInfo, per procedure *)
  cnames : TextRefTbl.T;   (* C names in use, per procedure *)
  labels : TextRefTbl.T;   (* block label -> its C label *)
  refd   : TextRefTbl.T;   (* block labels some emitted jump names *)
  curProc: MSIR.Proc;
  curLine: INTEGER;
  body   : TextWr.T;       (* the procedure's statements *)
  decls  : TextWr.T;       (* its locals *)

(* A C name not yet used in the procedure, from n. *)
PROCEDURE Unique (n: TEXT): TEXT =
  VAR r: REFANY;  c := n;  k := 1;
  BEGIN
    WHILE cnames.get (c, r) DO c := n & "_" & Fmt.Int (k);  INC (k) END;
    EVAL cnames.put (c, NIL);
    RETURN c;
  END Unique;

PROCEDURE InfoOf (v: MSIR.Value): VInfo =
  VAR r: REFANY;
  BEGIN
    IF v = NIL OR MSIR.ValueName (v) = NIL THEN RETURN NIL END;
    IF vals.get (MSIR.ValueName (v), r) THEN RETURN r END;
    RETURN NIL;
  END InfoOf;

(* "a.x" -> "x", a capture's "c.x" -> "x". *)
PROCEDURE ParamName (p: MSIR.Proc;  k: INTEGER): TEXT =
  VAR n := MSIR.ProcParamName (p, k);
  BEGIN
    IF n = NIL OR Text.Equal (n, "") THEN RETURN "p" & Fmt.Int (k) END;
    IF HasPrefix (n, "a.") OR HasPrefix (n, "c.") THEN n := Text.Sub (n, 2) END;
    IF Text.FindChar (n, '.') >= 0 THEN n := "_" & Ident (n) END;
    RETURN VarName (n);
  END ParamName;

(* "%x.slot" -> "x"; a temporary "%t5" -> "_t5". *)
PROCEDURE LocalName (v: MSIR.Value;  isAlloca: BOOLEAN): TEXT =
  VAR n := MSIR.ValueName (v);
  BEGIN
    IF n = NIL THEN RETURN "_v" END;
    IF HasPrefix (n, "%") THEN n := Text.Sub (n, 1) END;
    IF isAlloca AND (HasSuffix (n, ".slot") OR HasSuffix (n, ".alias")) THEN
      (* a variable's *)
      IF HasSuffix (n, ".slot") THEN
        n := Text.Sub (n, 0, Text.Length (n) - 5);
      ELSE
        n := Text.Sub (n, 0, Text.Length (n) - 6);
      END;
      IF Text.Length (n) > 0 AND Text.FindChar (n, '.') < 0 THEN
        RETURN VarName (n);
      END;
    END;
    RETURN "_" & Ident (n);
  END LocalName;

(* Note a read of v by code that is made. *)
PROCEDURE Use (v: MSIR.Value) =
  VAR vi := InfoOf (v);
  BEGIN
    IF vi # NIL THEN INC (vi.uses) END;
  END Use;

(* An alloca that nothing reads: neither it nor its stores are made. *)
PROCEDURE DeadSlot (vi: VInfo): BOOLEAN =
  BEGIN
    RETURN vi # NIL AND vi.kind = VKind.Alloca AND NOT vi.live;
  END DeadSlot;

(* Is slot "%x.slot" formal "a.x"'s own? *)
PROCEDURE IsOwnSlot (formal, slot: MSIR.Value): BOOLEAN =
  VAR f := MSIR.ValueName (formal);  sl := MSIR.ValueName (slot);
  BEGIN
    IF f = NIL OR sl = NIL OR NOT HasPrefix (f, "a.") THEN RETURN FALSE END;
    RETURN Text.Equal (sl, "%" & Text.Sub (f, 2) & ".slot");
  END IsOwnSlot;

(* Is i made: not a pure value no effect depends on, nor a store to a
   slot nothing reads? *)
PROCEDURE Made (i: MSIR.Insn): BOOLEAN =
  VAR res := MSIR.InsnResult (i);
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.Store, Op.GcStore => RETURN NOT SlotWrite (i) OR InfoOf (MSIR.InsnOperand (i, 1)).live;
    ELSE
      RETURN NOT MSIR.InsnOp (i) IN Pure OR (res # NIL AND InfoOf (res).live);
    END;
  END Made;

(* The operand of a load or store that is its address; -1 for any other
   instruction. *)
PROCEDURE AddrOperand (i: MSIR.Insn): INTEGER =
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.Load => RETURN 0;
    | Op.Store, Op.GcStore => RETURN 1;
    ELSE RETURN -1;
    END;
  END AddrOperand;

(* The type a load or store accesses. *)
PROCEDURE AccessType (i: MSIR.Insn): MSIR.T =
  BEGIN
    IF MSIR.InsnOp (i) = Op.Load THEN
      RETURN MSIR.ValueType (MSIR.InsnResult (i));
    END;
    RETURN MSIR.ValueType (MSIR.InsnOperand (i, 0));
  END AccessType;

(* The value a load's or store's code reads for its address: the root of
   its lvalue if it is typed, else the address. *)
PROCEDURE AccessRoot (i: MSIR.Insn): MSIR.Value =
  VAR root: MSIR.Value;
  BEGIN
    EVAL LvRoot (MSIR.InsnOperand (i, AddrOperand (i)), AccessType (i), root);
    RETURN root;
  END AccessRoot;

(* Is store i a write to a slot (an alloca) as its own lvalue? *)
PROCEDURE SlotWrite (i: MSIR.Insn): BOOLEAN =
  VAR addr: MSIR.Value;  vi: VInfo;
  BEGIN
    IF NOT MSIR.InsnOp (i) IN SET OF Op {Op.Store, Op.GcStore} THEN
      RETURN FALSE;
    END;
    addr := MSIR.InsnOperand (i, 1);  vi := InfoOf (addr);
    RETURN vi # NIL AND vi.kind = VKind.Alloca
       AND Lv (addr, MSIR.ValueType (MSIR.InsnOperand (i, 0))) # NIL;
  END SlotWrite;

(* Mark the values some effect depends on: the operands of the
   instructions that are made, and the arguments passed to live block
   parameters, to a fixed point. *)
PROCEDURE MarkLive (p: MSIR.Proc) =
  VAR changed := TRUE;  b: MSIR.Block;  i: MSIR.Insn;
  PROCEDURE Mark (v: MSIR.Value) =
    VAR vi := InfoOf (v);
    BEGIN
      IF vi # NIL AND NOT vi.live THEN vi.live := TRUE;  changed := TRUE END;
    END Mark;
  BEGIN
    WHILE changed DO
      changed := FALSE;
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          IF Made (i) THEN
            FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
              IF k = AddrOperand (i) THEN
                (* the value the access's lvalue reads, if typed; a slot is
                   live if it is read, not if it is written *)
                IF NOT SlotWrite (i) THEN Mark (AccessRoot (i)) END;
              ELSE
                Mark (MSIR.InsnOperand (i, k));
              END;
            END;
          END;
          IF MSIR.InsnOp (i) IN SET OF Op {Op.Br, Op.CondBr, Op.UnwindTo} THEN
            FOR k := 0 TO ORD (MSIR.InsnOp (i) = Op.CondBr) DO
              WITH target = MSIR.InsnBrTarget (i, k) DO
                FOR j := 0 TO MSIR.InsnBrArgCount (i, k) - 1 DO
                  IF InfoOf (MSIR.BlockParamValue (target, j)).live THEN
                    Mark (MSIR.InsnBrArg (i, k, j));
                  END;
                END;
              END;
            END;
          END;
        END;
      END;
    END;
  END MarkLive;

(* An aggregate that is loaded only to be stored, with nothing between that
   could write its source, is copied once, by its store, not to a local and
   from there: a record variable assigned to another may be larger than the
   stack (p453's, of 1 Mb, on Windows).  The copy is a memmove, as the
   source and the destination may overlap. *)
PROCEDURE MergeCopies (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i, u: MSIR.Insn;  vi: VInfo;  k: INTEGER;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.Load THEN
          vi := InfoOf (MSIR.InsnResult (i));
          IF vi.kind = VKind.Agg AND vi.uses = 1 AND vi.bytes > 0 THEN
            k := ii + 1;
            WHILE k < MSIR.BlockInsnCount (b)
              AND (MSIR.InsnOp (MSIR.BlockInsn (b, k)) IN Pure
                   OR MSIR.InsnOp (MSIR.BlockInsn (b, k)) = Op.GcDirty) DO
              INC (k);
            END;
            IF k < MSIR.BlockInsnCount (b) THEN
              u := MSIR.BlockInsn (b, k);
              IF MSIR.InsnOp (u) IN SET OF Op {Op.Store, Op.GcStore}
                AND InfoOf (MSIR.InsnOperand (u, 0)) = vi THEN
                vi.from := MSIR.InsnOperand (i, 0);  vi.uses := 0;
              END;
            END;
          END;
        END;
      END;
    END;
  END MergeCopies;

(* Name every value of p and count its uses. *)
PROCEDURE Survey (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  res: MSIR.Value;  vi: VInfo;
      a: INTEGER;
  BEGIN
    (* allocas first, so that the variables keep their names *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.Alloca THEN
          res := MSIR.InsnResult (i);
          WITH t = MSIR.InsnTargetType (i) DO
            vi := NEW (VInfo, kind := VKind.Alloca, def := i,
                       c := Unique (LocalName (res, TRUE)));
            vi.bytes := Size (t, a) * MAX (1, MSIR.InsnExtractIdx (i));
            vi.align := MAX (a, 1);
            IF MSIR.InsnExtractIdx (i) <= 1 AND CType (t) # NIL AND NOT IsOddInt (t) THEN
              vi.ct := CType (t);
            ELSIF MSIR.InsnExtractIdx (i) <= 1 AND RecordStruct (t) # NIL THEN
              vi.struct := RecordStruct (t);
              vi.ct := vi.struct.name;
            ELSE
              vi.arr := TRUE;
            END;
          END;
          EVAL vals.put (MSIR.ValueName (res), vi);
        END;
      END;
    END;
    FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
      WITH v = MSIR.ProcParam (p, k) DO
        EVAL vals.put (MSIR.ValueName (v), NEW (VInfo, kind := VKind.Param,
                       c := Unique (ParamName (p, k)),
                       ct := SigInt (CType (MSIR.ValueType (v)))));
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
        WITH v = MSIR.BlockParamValue (b, k) DO
          vi := NEW (VInfo, c := Unique (LocalName (v, FALSE)),
                     ct := CType (MSIR.ValueType (v)));
          IF vi.ct = NIL THEN
            (* a handler's aggregate argument, copied in by its pad *)
            vi.kind := VKind.Agg;  vi.arr := TRUE;
            vi.bytes := Size (MSIR.ValueType (v), a);  vi.align := MAX (a, 1);
          END;
          EVAL vals.put (MSIR.ValueName (v), vi);
        END;
      END;
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        res := MSIR.InsnResult (i);
        IF res # NIL AND MSIR.InsnOp (i) # Op.Alloca THEN
          WITH t = MSIR.ValueType (res) DO
            vi := NEW (VInfo, def := i, c := Unique (LocalName (res, FALSE)),
                       ct := CType (t));
            IF vi.ct = NIL THEN
              vi.kind := VKind.Agg;  vi.arr := TRUE;
              vi.bytes := Size (t, a);  vi.align := MAX (a, 1);
            END;
          END;
          EVAL vals.put (MSIR.ValueName (res), vi);
        END;
      END;
    END;
    MarkLive (p);
    (* uses, by the instructions that are made *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF NOT Made (i) THEN
          (* a pure value no effect depends on *)
        ELSE
          FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
            IF k = AddrOperand (i) THEN
              Use (AccessRoot (i));
            ELSE
              Use (MSIR.InsnOperand (i, k));
            END;
          END;
        END;
        IF MSIR.InsnOp (i) IN SET OF Op {Op.Br, Op.CondBr, Op.UnwindTo} THEN
          FOR k := 0 TO ORD (MSIR.InsnOp (i) = Op.CondBr) DO
            WITH target = MSIR.InsnBrTarget (i, k) DO
              FOR j := 0 TO MSIR.InsnBrArgCount (i, k) - 1 DO
                IF InfoOf (MSIR.BlockParamValue (target, j)).live THEN
                  Use (MSIR.InsnBrArg (i, k, j));
                END;
              END;
            END;
          END;
        END;
      END;
    END;
    (* A VALUE formal stored at entry into its variable's slot, and read
       nowhere else, is that variable: the C parameter takes the variable's
       name, and the store is not made. *)
    b := MSIR.ProcBlock (p, 0);
    VAR touched := NEW (TextRefTbl.Default).init ();  r: REFANY;
    BEGIN
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.Store
           AND MSIR.GetValueKind (MSIR.InsnOperand (i, 0)) = ValueKind.Param THEN
          VAR pv := InfoOf (MSIR.InsnOperand (i, 0));
              av := InfoOf (MSIR.InsnOperand (i, 1));
          BEGIN
            (* the formal's own slot, and this its first access: no other
               value may reach it before the formal's does *)
            IF pv # NIL AND pv.kind = VKind.Param AND pv.uses = 1
               AND NOT ehOn
               AND pv.spill = NIL AND av # NIL AND av.kind = VKind.Alloca
               AND NOT av.arr AND av.spill = NIL AND Text.Equal (av.ct, pv.ct)
               AND NOT touched.get (MSIR.ValueName (MSIR.InsnOperand (i, 1)), r)
               AND IsOwnSlot (MSIR.InsnOperand (i, 0), MSIR.InsnOperand (i, 1)) THEN
              av.spill := pv;  pv.spill := av;  pv.c := av.c;
            END;
          END;
        END;
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          WITH v = MSIR.InsnOperand (i, k) DO
            IF v # NIL AND MSIR.ValueName (v) # NIL THEN
              EVAL touched.put (MSIR.ValueName (v), NIL);
            END;
          END;
        END;
      END;
    END;
END Survey;

(* The lvalue of an access of type t through addr, if the access is typed:
   a local of t's C type, or a member of t's C type (TypedField); NIL if
   it is untyped.  root is the value the lvalue's text reads (addr if
   NIL). *)
PROCEDURE Lv (addr: MSIR.Value;  t: MSIR.T): TEXT =
  VAR root: MSIR.Value;
  BEGIN
    RETURN LvRoot (addr, t, root);
  END Lv;

PROCEDURE LvRoot (addr: MSIR.Value;  t: MSIR.T;  VAR root: MSIR.Value): TEXT =
  VAR vi: VInfo;  ct := CType (t);
  BEGIN
    root := addr;
    IF ct = NIL OR addr = NIL OR IsOddInt (t) THEN RETURN NIL END;
    vi := InfoOf (addr);
    IF vi = NIL AND IsSymbol (addr) THEN
      (* a user global C declares of the access's type *)
      VAR g := GlobalAt (addr);
      BEGIN
        IF g # NIL AND g.ct # NIL AND Text.Equal (g.ct, ct) THEN RETURN g.path END;
      END;
      RETURN NIL;
    END;
    IF vi = NIL OR vi.def = NIL THEN RETURN NIL END;
    IF vi.kind = VKind.Alloca AND NOT vi.arr AND Text.Equal (vi.ct, ct) THEN
      RETURN vi.c;
    END;
    IF MSIR.InsnOp (vi.def) = Op.FieldAddr THEN
      VAR cs: CStruct;  k: INTEGER;  p: TEXT;
      BEGIN
        IF TypedField (vi.def, t, cs, k) THEN
          p := Place (MSIR.InsnOperand (vi.def, 0), cs, root);
          IF p # NIL THEN
            DeclareStruct (cs);
            RETURN p & "." & cs.mem[k].name;
          END;
          IF NOT IsSymbol (root) AND NOT IsSlot (root) THEN
            (* not into a local or global C declares as another type *)
            DeclareStruct (cs);
            RETURN "((" & cs.name & "*)" & Val (root) & ")->" & cs.mem[k].name;
          END;
          root := addr;
        END;
      END;
    END;
    RETURN NIL;
  END LvRoot;

(* The C struct of the record type whose GlobalUID t carries (a record,
   or one packed, which MSIR types as bytes), if C lays it out as the
   front end does. *)
PROCEDURE RecordStruct (t: MSIR.T): CStruct =
  VAR cs := StructOf (MSIR.TypeUID (t));  a: INTEGER;
  BEGIN
    IF cs = NIL OR NOT cs.ok OR MSIR.Kind (cs.t) # TypeKind.Struct
       OR cs.size # Size (t, a) THEN
      RETURN NIL;
    END;
    DeclareStruct (cs);
    RETURN cs;
  END RecordStruct;

(* v as a C expression of its type. *)
PROCEDURE Val (v: MSIR.Value): TEXT =
  VAR t := MSIR.ValueType (v);  vi: VInfo;
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt =>
        IF IsWideSet (t) THEN RETURN WideConst (MSIR.GetTIntVal (v), t) END;
        RETURN IntLit (MSIR.GetTIntVal (v), t);
    | ValueKind.ConstFloat =>
        VAR f: Target.Float;
        BEGIN
          MSIR.GetFloatVal (v, f);
          RETURN "((" & CType (t) & ")" & CTarget.FloatLiteral (f) & ")";
        END;
    | ValueKind.ConstNil => RETURN "((ADDRESS)0)";
    | ValueKind.ConstProc =>
        RETURN "((ADDRESS)&" & DeclareProc (MSIR.GetConstProc (v)) & ")";
    | ValueKind.ConstTextLit => RETURN TextLitAddr (v);
    | ValueKind.StructFieldRef =>
        RETURN SymAddr (MSIR.ValueName (v), MSIR.GetStructFieldOffset (v));
    | ValueKind.GlobalRef =>
        RETURN SymAddr (MSIR.ValueName (v), 0);
    ELSE
      vi := InfoOf (v);
      IF vi = NIL THEN
        RETURN SymAddr (MSIR.ValueName (v), 0);
      END;
      CASE vi.kind OF
      | VKind.Alloca =>
          IF vi.arr THEN RETURN "((ADDRESS)" & vi.c & ")" END;
          RETURN "((ADDRESS)&" & vi.c & ")";
      | VKind.Agg => RETURN "((ADDRESS)" & vi.c & ")";
      ELSE RETURN vi.c;
      END;
    END;
  END Val;

(* An integer constant of type t.  One of 2^63 or more (a Word.T or
   LONGINT with its top bit set) is written unsigned, UINT64_, as M3C
   writes it: in C a decimal constant too large for long long is
   unsigned anyway, and gcc warns that it is. *)
PROCEDURE IntLit (READONLY v: Target.Int;  t: MSIR.T): TEXT =
  VAR txt := TInt.ToText (v);  lit: TEXT;  x: INTEGER;
  BEGIN
    IF Text.Equal (txt, "-9223372036854775808") THEN
      lit := "(-INT64_(9223372036854775807) - 1)";
    ELSIF TInt.ToInt (v, x) AND -16_7FFFFFFF < x AND x < 16_7FFFFFFF THEN
      lit := txt;
    ELSIF TInt.LT (TInt.Max64, v) THEN
      lit := "UINT64_(" & txt & ")";
    ELSE
      lit := "INT64_(" & txt & ")";
    END;
    IF IsPtr (t) THEN RETURN "((ADDRESS)(size_t)" & lit & ")" END;
    RETURN "((" & CType (t) & ")" & lit & ")";
  END IntLit;

(* The address i computes (PtrAdd, FieldAddr), as an expression. *)
PROCEDURE AddrExpr (i: MSIR.Insn): TEXT =
  BEGIN
    RETURN Offset (Val (MSIR.InsnOperand (i, 0)), MSIR.InsnExtractIdx (i));
  END AddrExpr;

(* base + n bytes, in size_t. *)
PROCEDURE Offset (base: TEXT;  n: INTEGER): TEXT =
  BEGIN
    IF n = 0 THEN RETURN base END;
    IF n < 0 THEN
      RETURN "((ADDRESS)((size_t)" & base & " - " & Fmt.Int (-n) & "))";
    END;
    RETURN "((ADDRESS)((size_t)" & base & " + " & Fmt.Int (n) & "))";
  END Offset;

PROCEDURE Put (t: TEXT) =
  BEGIN
    Wr.PutText (body, "  " & t & "\n");
  END Put;

(* Name the source line of i, if it is a new one. *)
PROCEDURE LineOf (i: MSIR.Insn) =
  VAR line := MSIR.InsnSrcLine (i);
  BEGIN
    IF line > 0 AND line # curLine THEN
      Wr.PutText (body, "#line " & Fmt.Int (line) & " " & srcFile & "\n");
      curLine := line;
    END;
  END LineOf;

PROCEDURE LabelOf (b: MSIR.Block): TEXT =
  VAR r: REFANY;  l: TEXT;  e := EnteredScope (b);
  BEGIN
    IF e # NIL THEN RETURN RefLabel (e.tryL) END;  (* ex_seh: a __try *)
    EVAL refd.put (MSIR.BlockLabel (b), NIL);
    IF labels.get (MSIR.BlockLabel (b), r) THEN RETURN r END;
    l := Unique ("L_" & Ident (MSIR.BlockLabel (b)));
    EVAL labels.put (MSIR.BlockLabel (b), l);
    RETURN l;
  END LabelOf;

PROCEDURE GenProc (p: MSIR.Proc) =
  VAR sym := ProcSym (p);  b: MSIR.Block;  n := MSIR.ProcParamCount (p);
      vi: VInfo;  r: REFANY;
  BEGIN
    vals := NEW (TextRefTbl.Default).init ();
    cnames := NEW (TextRefTbl.Default).init ();
    labels := NEW (TextRefTbl.Default).init ();
    refd := NEW (TextRefTbl.Default).init ();
    curProc := p;
    body := TextWr.New ();
    decls := TextWr.New ();
    curLine := -1;
    EVAL DeclareProc (p);
    ehOn := MSIR.ProcScopeCount (p) > 1 OR MSIR.ProcChecksRaises (p);
    Survey (p);
    MergeCopies (p);
    SetupEH (p);

    (* the header *)
    Wr.PutText (bodyWr, "\n");
    IF MSIR.ProcSrcLine (p) > 0 THEN
      Wr.PutText (bodyWr, "#line " & Fmt.Int (MSIR.ProcSrcLine (p)) & " "
                          & srcFile & "\n");
    END;
    curLine := MSIR.ProcSrcLine (p);
    IF MSIR.ProcGetLinkage (p) = MSIR.Linkage.Internal THEN
      Wr.PutText (bodyWr, "static ");
    END;
    Wr.PutText (bodyWr, RetText (p) & " "
                        & CallConv (MSIR.ProcGetCallingConvention (p)) & " "
                        & sym & "(");
    IF n = 0 THEN Wr.PutText (bodyWr, "void") END;
    FOR k := 0 TO n - 1 DO
      vi := InfoOf (MSIR.ProcParam (p, k));
      IF k > 0 THEN Wr.PutText (bodyWr, ", ") END;
      Wr.PutText (bodyWr, vi.ct & " " & vi.c);
    END;
    Wr.PutText (bodyWr, ")\n{\n");

    FOR k := 0 TO n - 1 DO
      vi := InfoOf (MSIR.ProcParam (p, k));
      IF vi.uses = 0 OR DeadSlot (vi.spill) THEN
        Put ("(void)" & vi.c & ";");
      END;
    END;
    PushRaisesFrame (p);
    IF seh AND ehs # NIL OR ract # NIL THEN SehPlanOrder (p) END;
    (* each block's code, then its label if a jump names it *)
    VAR head := body;  code := NEW (REF ARRAY OF TEXT, MSIR.ProcBlockCount (p));
        pads: TEXT;
    BEGIN
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        body := TextWr.New ();
        curScope := MSIR.BlockScope (b);
        IF ehs # NIL AND NOT seh THEN
          (* a protected scope is entered at its entry block *)
          FOR k := 0 TO LAST (ehs^) DO
            IF ehs[k].frame # NIL AND MSIR.ScopeEntry (ehs[k].s) = b THEN
              LinkFrame (ehs[k]);
            END;
          END;
        END;
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          GenInsn (MSIR.BlockInsn (b, ii), bi);
        END;
        code[bi] := TextWr.ToText (body);
      END;
      IF sehOrder # NIL THEN
        (* ex_seh: by scope, inside the constructs *)
        body := head;
        SehTexts (p);
        SehAssemble (p, code^);
      ELSE
        body := TextWr.New ();
        GenPads ();
        pads := TextWr.ToText (body);
        body := head;
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          IF bi > 0 AND refd.get (MSIR.BlockLabel (b), r) THEN
            Wr.PutText (body, LabelOf (b) & ":;\n");
          END;
          Wr.PutText (body, code[bi]);
        END;
        Wr.PutText (body, pads);
      END;
    END;

    DeclareLocals (p);
    DeclareEH ();
    Wr.PutText (bodyWr, TextWr.ToText (decls));
    Wr.PutText (bodyWr, TextWr.ToText (body));
    Wr.PutText (bodyWr, "}\n");
    vals := NIL;  cnames := NIL;  labels := NIL;
    body := NIL;  decls := NIL;  curProc := NIL;
    ehs := NIL;  rframe := NIL;  retSlot := NIL;  curScope := NIL;  ehOn := FALSE;
    sehOrder := NIL;  sehNext := NIL;  ract := NIL;
  END GenProc;

(* The procedure's locals: its allocas, its values that are made, and its
   blocks' parameters that are read. *)
PROCEDURE DeclareLocals (p: MSIR.Proc) =
  VAR b: MSIR.Block;  vi: VInfo;  res: MSIR.Value;
  PROCEDURE Decl (vi: VInfo) =
    VAR init: TEXT;
    BEGIN
      IF vi.arr THEN
        (* at least a whole unit of its alignment, as MSIRToM3CG declares
           it, and a slot zeroed: m3front copies a word from an empty
           array's slot it never sets (p167) *)
        IF vi.kind = VKind.Alloca THEN init := " = {0}" ELSE init := "" END;
        Wr.PutText (decls, "  M3_ALIGNED(" & Fmt.Int (vi.align) & ") " & Vol (vi) & "UINT8 "
                           & vi.c & "[" & Fmt.Int (RoundUp (MAX (vi.bytes, 1), vi.align))
                           & "]" & init & ";\n");
      ELSIF vi.struct # NIL THEN
        Wr.PutText (decls, "  M3_ALIGNED(" & Fmt.Int (vi.align) & ") " & Vol (vi)
                           & vi.ct & " " & vi.c & ";\n");
      ELSIF vi.kind = VKind.Alloca THEN
        (* a variable may be read before it is set (its value is then
           arbitrary in Modula-3); zero, so C's is not indeterminate *)
        Wr.PutText (decls, "  " & Vol (vi) & vi.ct & " " & vi.c & " = 0;\n");
      ELSE
        Wr.PutText (decls, "  " & Vol (vi) & vi.ct & " " & vi.c & ";\n");
      END;
    END Decl;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
        vi := InfoOf (MSIR.BlockParamValue (b, k));
        IF vi.uses > 0 THEN Decl (vi) END;
      END;
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        res := MSIR.InsnResult (MSIR.BlockInsn (b, ii));
        IF res # NIL THEN
          vi := InfoOf (res);
          IF vi.kind IN SET OF VKind {VKind.Local, VKind.Agg, VKind.Alloca}
             AND vi.uses > 0 AND vi.spill = NIL AND NOT DeadSlot (vi) THEN
            Decl (vi);
          END;
        END;
      END;
    END;
  END DeclareLocals;

(*------------------------------------------------------------ instructions *)

(* res := e, if res is read; else e, for its effect. *)
PROCEDURE Def (res: MSIR.Value;  e: TEXT) =
  VAR vi := InfoOf (res);  t := MSIR.ValueType (res);
  BEGIN
    IF IsOddInt (t) THEN e := OddVal (t, e) END;
    IF vi.kind # VKind.Local THEN
      (* nothing *)
    ELSIF vi.uses > 0 THEN
      Put (vi.c & " = " & e & ";");
    ELSE
      (* an operation that is not pure (a division may fault), whose
         result no one reads *)
      Put ("(void)" & e & ";");
    END;
  END Def;

(* The address of the bytes of a multi-word set constant x of type t: a
   static constant of the procedure, its words as MSIRLayout.WideWord. *)
PROCEDURE WideConst (READONLY x: Target.Int;  t: MSIR.T): TEXT =
  VAR n := Unique ("_set");  e := "";  w: Target.Int;  u: INTEGER;
  BEGIN
    FOR k := 0 TO SetBytes (t) DIV WordBytes - 1 DO
      w := MSIRLayout.WideWord (x, k);
      EVAL TInt.ToInt (w, u);
      IF k > 0 THEN e := e & ", " END;
      e := e & "(" & WordC & ")" & Lit64 (u);
    END;
    Wr.PutText (decls, "  static const " & WordC & " " & n & "[] = {" & e & "};\n");
    RETURN "((ADDRESS)" & n & ")";
  END WideConst;

(* The value of odd-width type t whose container's low bits e holds:
   sign-extended from t's width, as MSIRToM3CG's Canon and LLVM's iN. *)
PROCEDURE OddVal (t: MSIR.T;  e: TEXT): TEXT =
  VAR w := ContBits (t);
  BEGIN
    RETURN "m3_sext" & Fmt.Int (w) & "(" & Cast (UType (w), e) & ", "
           & Fmt.Int (MSIR.BitWidth (t)) & ")";
  END OddVal;

(* The bits of x, of integer type t, as the unsigned type of t's width: an
   odd-width integer's n bits, zero-extended. *)
PROCEDURE UVal (t: MSIR.T;  x: TEXT): TEXT =
  VAR w: INTEGER;
  BEGIN
    IF NOT IsOddInt (t) THEN RETURN Cast (UType (IntBits (t)), x) END;
    w := ContBits (t);
    RETURN "m3_zext" & Fmt.Int (w) & "(" & Cast (UType (w), x) & ", "
           & Fmt.Int (MSIR.BitWidth (t)) & ")";
  END UVal;

(* The width of an odd-width integer's container. *)
PROCEDURE ContBits (t: MSIR.T): INTEGER =
  BEGIN
    IF MSIR.BitWidth (t) < 32 THEN RETURN 32 END;
    RETURN 64;
  END ContBits;

(* The C name of res's local. *)
PROCEDURE ResName (res: MSIR.Value): TEXT =
  BEGIN
    RETURN InfoOf (res).c;
  END ResName;

PROCEDURE IsRead (res: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN res # NIL AND InfoOf (res).uses > 0;
  END IsRead;

(* Cast e to the C type ct. *)
PROCEDURE Cast (ct, e: TEXT): TEXT =
  BEGIN
    RETURN "((" & ct & ")" & e & ")";
  END Cast;

PROCEDURE Fault (code: M3CG.RuntimeError;  line: INTEGER) =
  BEGIN
    usesFault := TRUE;
    EVAL HookSym (MSIR.RtHook.ReportFault);
    Put ("m3_fault(" & Fmt.Int (MAX (line, 0) * 32 + ORD (code)) & ");");
  END Fault;

(* The copies of a branch's arguments to target's parameters, in parallel:
   through temporaries if one reads a parameter another sets. *)
PROCEDURE PassArgs (i: MSIR.Insn;  k: INTEGER;  target: MSIR.Block) =
  VAR n := MSIR.InsnBrArgCount (i, k);  live := 0;  clash := FALSE;
      pv, av: VInfo;
  BEGIN
    FOR j := 0 TO n - 1 DO
      IF InfoOf (MSIR.BlockParamValue (target, j)).uses > 0 THEN INC (live) END;
    END;
    IF live = 0 THEN RETURN END;
    IF live > 1 THEN
      FOR j := 0 TO n - 1 DO
        av := InfoOf (MSIR.InsnBrArg (i, k, j));
        FOR q := 0 TO n - 1 DO
          pv := InfoOf (MSIR.BlockParamValue (target, q));
          IF q # j AND av = pv AND pv.uses > 0 THEN clash := TRUE END;
        END;
      END;
    END;
    IF NOT clash THEN
      FOR j := 0 TO n - 1 DO
        pv := InfoOf (MSIR.BlockParamValue (target, j));
        IF pv.uses > 0 AND pv # InfoOf (MSIR.InsnBrArg (i, k, j)) THEN
          Put (pv.c & " = " & Val (MSIR.InsnBrArg (i, k, j)) & ";");
        END;
      END;
    ELSE
      Wr.PutText (body, "  {\n");
      FOR j := 0 TO n - 1 DO
        pv := InfoOf (MSIR.BlockParamValue (target, j));
        IF pv.uses > 0 THEN
          Put ("  " & pv.ct & " _a" & Fmt.Int (j) & " = "
               & Val (MSIR.InsnBrArg (i, k, j)) & ";");
        END;
      END;
      FOR j := 0 TO n - 1 DO
        pv := InfoOf (MSIR.BlockParamValue (target, j));
        IF pv.uses > 0 THEN Put ("  " & pv.c & " = _a" & Fmt.Int (j) & ";") END;
      END;
      Wr.PutText (body, "  }\n");
    END;
  END PassArgs;

(* A jump to b, unless b is next. *)
PROCEDURE Jump (b: MSIR.Block;  next: MSIR.Block) =
  BEGIN
    IF b # next THEN Put ("goto " & LabelOf (b) & ";") END;
  END Jump;

PROCEDURE NextBlock (bi: INTEGER): MSIR.Block =
  BEGIN
    IF sehNext # NIL THEN RETURN sehNext[bi] END;  (* ex_seh's order *)
    IF bi + 1 < MSIR.ProcBlockCount (curProc) THEN
      RETURN MSIR.ProcBlock (curProc, bi + 1);
    END;
    RETURN NIL;
  END NextBlock;

TYPE Mem = {None, Copy, Move, Zero, Compare};

(* The C library's memory functions, which m3front calls for aggregate
   copies, zeroing and comparison: the preamble's m3_memcpy etc., the
   compilers' built-ins, not declarations that would clash with them. *)
PROCEDURE MemOp (p: MSIR.Proc): Mem =
  VAR n := MSIR.ProcName (p);
  BEGIN
    IF MSIR.ProcBlockCount (p) > 0 OR n = NIL THEN RETURN Mem.None END;
    IF Text.Equal (n, "memcpy") THEN RETURN Mem.Copy END;
    IF Text.Equal (n, "memmove") THEN RETURN Mem.Move END;
    IF Text.Equal (n, "memset") THEN RETURN Mem.Zero END;
    IF Text.Equal (n, "memcmp") THEN RETURN Mem.Compare END;
    RETURN Mem.None;
  END MemOp;

VAR argPre := "";  (* ArgList's statements before the call *)

PROCEDURE ArgList (i: MSIR.Insn;  first: INTEGER;  p: MSIR.Proc): TEXT =
  VAR wr := TextWr.New ();  n := MSIR.InsnOperandCount (i);  ct, a: TEXT;
      v: MSIR.Value;  cs: CStruct;
  BEGIN
    argPre := "";
    Wr.PutText (wr, "(");
    FOR k := first TO n - 1 DO
      IF k > first THEN Wr.PutText (wr, ", ") END;
      v := MSIR.InsnOperand (i, k);
      cs := NIL;
      IF p # NIL AND MSIR.ProcIsExternal (p) THEN
        cs := ExtStruct (MSIR.ValueType (MSIR.ProcParam (p, k - first)));
      END;
      IF cs # NIL THEN
        (* a record by value: a C struct, copied from its bytes *)
        a := "_arg" & Fmt.Int (k);
        argPre := argPre & cs.name & " " & a & "; m3_memcpy(&" & a & ", " & Val (v)
                  & ", sizeof " & a & "); ";
        Wr.PutText (wr, a);
      ELSE
        IF p # NIL THEN
          ct := SigInt (CType (MSIR.ValueType (MSIR.ProcParam (p, k - first))));
        ELSE
          ct := SigInt (CType (MSIR.ValueType (v)));
        END;
        Wr.PutText (wr, Cast (ct, Val (v)));
      END;
    END;
    Wr.PutText (wr, ")");
    RETURN TextWr.ToText (wr);
  END ArgList;

(* The C function type of an indirect call. *)
PROCEDURE FnType (i: MSIR.Insn): TEXT =
  VAR wr := TextWr.New ();  n := MSIR.InsnOperandCount (i);
      rt := MSIR.InsnTargetType (i);
  BEGIN
    IF rt = NIL OR MSIR.Kind (rt) = TypeKind.Void
      THEN Wr.PutText (wr, "void")
      ELSE Wr.PutText (wr, SigInt (CType (rt)));
    END;
    Wr.PutText (wr, " (" & CallConv (MSIR.InsnCallConv (i)) & " *)(");
    IF n <= 1 THEN Wr.PutText (wr, "void") END;
    FOR k := 1 TO n - 1 DO
      IF k > 1 THEN Wr.PutText (wr, ", ") END;
      Wr.PutText (wr, SigInt (CType (MSIR.ValueType (MSIR.InsnOperand (i, k)))));
    END;
    Wr.PutText (wr, ")");
    RETURN TextWr.ToText (wr);
  END FnType;

(* A call's statement: res := e if its result is read, else e. *)
PROCEDURE CallStmt (res: MSIR.Value;  e: TEXT;  rs: CStruct := NIL) =
  BEGIN
    IF rs # NIL AND IsRead (res) THEN
      (* a record result: into the bytes of res *)
      Put ("{ " & rs.name & " _r = " & e & "; m3_memcpy((ADDRESS)" & ResName (res)
           & ", &_r, sizeof _r); }");
    ELSIF IsRead (res) THEN
      Put (ResName (res) & " = " & Cast (InfoOf (res).ct, e) & ";");
    ELSE
      Put (e & ";");
    END;
  END CallStmt;

PROCEDURE HookSym (h: MSIR.RtHook): TEXT =
  BEGIN
    RETURN DeclareProc (MSIR.ModuleRtHook (mod, h));
  END HookSym;

(* The RefHeader word of the heap object at e: its fields are at
   M3RT.RH_shift in it (D24). *)
PROCEDURE Header (e: TEXT): TEXT =
  BEGIN
    RETURN "m3_ld_" & IntC & "(" & HeaderAddr (e) & ")";
  END Header;

PROCEDURE HeaderAddr (e: TEXT): TEXT =
  BEGIN
    RETURN "(ADDRESS)((size_t)" & e & " - " & Fmt.Int (Target.Address.bytes) & ")";
  END HeaderAddr;

(* The CM3 write barrier on the heap object c. *)
PROCEDURE WriteBarrier (c: MSIR.Value) =
  VAR e := Val (c);
  BEGIN
    Put ("if (m3_unlikely((" & Header (e) & " & "
         & Lit64 (Word.Shift (1, M3RT.RH_shift (M3RT.RH_dirty_offset,
                                                M3RT.RH_dirty_size)))
         & ") == 0)) " & HookSym (MSIR.RtHook.CheckStoreTraced) & "(" & e & ");");
  END WriteBarrier;

(* The atomic operations, as M3C does M3CG's (CTarget.AtomicsHelper's
   m3_atomic_* macros, on the integer type of the memory's size: an
   address as a word).  A traced store's object (the last operand, when
   there is one) gets the write barrier first, and a traced reference read
   the read barrier after it where the front end decided so (D30), as
   MSIRToM3CG's GenAtomic. *)
CONST
  OrderText = ARRAY MSIR.MemOrder OF TEXT {
    "m3_relaxed", "m3_release", "m3_acquire", "m3_acq_rel", "m3_seq_cst" };
  RMWName = ARRAY MSIR.AtomicRMWOp OF TEXT {
    "exchange", "fetch_add", "fetch_sub", "fetch_and", "fetch_or", "fetch_xor" };

PROCEDURE GenAtomic (i: MSIR.Insn) =
  VAR op := MSIR.InsnOp (i);  n := MSIR.InsnOperandCount (i);
      res := MSIR.InsnResult (i);  ord := OrderText[MSIR.InsnMemOrder (i)];
      e: TEXT;
  PROCEDURE NT (t: MSIR.T): TEXT =
    (* "N, T" of the memory's type *)
    VAR a: INTEGER;
    BEGIN
      IF IsPtr (t) THEN t := MSIR.TW (Target.Address.size) END;
      RETURN Fmt.Int (Size (t, a)) & ", " & CType (t);
    END NT;
  PROCEDURE O (k: INTEGER): TEXT =
    BEGIN
      RETURN Val (MSIR.InsnOperand (i, k));
    END O;
  PROCEDURE Done (e: TEXT) =
    (* the value, where it occurs *)
    BEGIN
      IF res = NIL THEN Put (e & ";");  RETURN END;
      IF IsRead (res) THEN
        Put (ResName (res) & " = " & Cast (InfoOf (res).ct, e) & ";");
      ELSE
        Put ("(void)" & e & ";");
      END;
    END Done;
  BEGIN
    atomicsUsed := TRUE;
    CASE op OF
    | Op.AtomicFence => Put ("m3_fence(" & ord & ");");
    | Op.AtomicLoad =>
        Done ("m3_atomic_load(" & NT (MSIR.ValueType (res)) & ", " & O (0) & ", " & ord & ")");
    | Op.AtomicStore =>
        IF n = 3 THEN WriteBarrier (MSIR.InsnOperand (i, 2)) END;
        Put ("m3_atomic_store(" & NT (MSIR.ValueType (MSIR.InsnOperand (i, 0))) & ", "
             & O (1) & ", " & O (0) & ", " & ord & ");");
    | Op.AtomicRMW =>
        IF n = 3 THEN WriteBarrier (MSIR.InsnOperand (i, 2)) END;
        Done ("m3_atomic_" & RMWName[MSIR.InsnAtomicOp (i)] & "("
              & NT (MSIR.ValueType (res)) & ", " & O (0) & ", " & O (1) & ", " & ord & ")");
    | Op.AtomicCmpXchg =>
        IF n = 4 THEN WriteBarrier (MSIR.InsnOperand (i, 3)) END;
        e := "m3_atomic_compare_exchange(" & NT (MSIR.InsnTargetType (i)) & ", " & O (0)
             & ", " & O (1) & ", " & Val (MSIR.InsnOperand (i, 2)) & ", " & ord
             & ", " & OrderText[MSIR.InsnMemOrder2 (i)] & ")";
        Done (e);
    ELSE <* ASSERT FALSE *>
    END;
  END GenAtomic;

(* A load of type t through addr into res. *)
PROCEDURE GenLoad (res: MSIR.Value;  addr: MSIR.Value;  t: MSIR.T) =
  VAR lv := Lv (addr, t);  vi := InfoOf (res);  a: INTEGER;
  BEGIN
    IF vi.from # NIL THEN RETURN END;  (* its store copies it *)
    IF vi.kind = VKind.Agg THEN
      IF vi.uses > 0 AND Size (t, a) = 0 THEN
        (* An empty record: nothing to copy.  A copy of no bytes would
           pass its source, a variable never written, as a const pointer,
           which clang reports in C (-Wuninitialized-const-pointer); the
           operands are named, not read, so that none is unused. *)
        Put ("(void)" & vi.c & "; (void)(" & Val (addr) & ");");
      ELSIF vi.uses > 0 THEN
        Put ("m3_memcpy((ADDRESS)" & vi.c & ", " & Val (addr) & ", "
             & Fmt.Int (Size (t, a)) & ");");
      ELSE
        (* read nothing but its first byte, where it might fault *)
        Put ("(void)m3_ld_UINT8(" & Val (addr) & ");");
      END;
    ELSIF IsOddInt (t) THEN
      Def (res, OddLoad (t, Val (addr)));
    ELSIF lv # NIL THEN
      IF vi.uses > 0 THEN Put (vi.c & " = " & lv & ";") ELSE Put ("(void)" & lv & ";") END;
    ELSIF vi.uses > 0 THEN
      Put (vi.c & " = m3_ld_" & vi.ct & "(" & Val (addr) & ");");
    ELSE
      Put ("(void)m3_ld_" & CType (t) & "(" & Val (addr) & ");");
    END;
  END GenLoad;

(* An odd-width integer's OddIntBytes bytes at a, one at a time in the
   target's byte order (MSIRToM3CG's LoadOddInt), as its container's
   unsigned type; Def sign-extends it. *)
PROCEDURE OddLoad (t: MSIR.T;  a: TEXT): TEXT =
  VAR n := OddIntBytes (t);  ut := UType (ContBits (t));  e := "";
  BEGIN
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN e := e & " | " END;
      e := e & "(" & Cast (ut, "((const UINT8*)" & a & ")[" & Fmt.Int (k) & "]")
             & " << " & Fmt.Int (MSIRLayout.OddIntShift (k, n)) & ")";
    END;
    RETURN Cast (ut, "(" & e & ")");
  END OddLoad;

(* The n bytes at addr were just copied there, and the C compiler must use
   them, not load again from where they came (MSIROnce). *)
PROCEDURE KeepCopy (addr: TEXT;  n: INTEGER) =
  BEGIN
    IF n > 0 THEN Put ("m3_once_copy(" & addr & ", " & Fmt.Int (n) & ");") END;
  END KeepCopy;

PROCEDURE GenStore (val, addr: MSIR.Value) =
  VAR t := MSIR.ValueType (val);  lv := Lv (addr, t);  a: INTEGER;
      av := InfoOf (addr);
  BEGIN
    IF av # NIL AND av.spill # NIL AND av.spill = InfoOf (val) THEN
      RETURN;  (* the formal is its variable *)
    END;
    IF lv # NIL AND DeadSlot (av) THEN RETURN END;
    IF IsOddInt (t) THEN
      VAR n := OddIntBytes (t);  ut := UType (ContBits (t));
          a := Val (addr);  v := Cast (ut, Val (val));
      BEGIN
        FOR k := 0 TO n - 1 DO
          Put ("((UINT8*)" & a & ")[" & Fmt.Int (k) & "] = (UINT8)(" & v & " >> "
               & Fmt.Int (MSIRLayout.OddIntShift (k, n)) & ");");
        END;
      END;
    ELSIF IsAgg (t) THEN
      IF Size (t, a) = 0 THEN
        (* an empty record: nothing to store (GenLoad) *)
        Put ("(void)(" & Val (addr) & "); (void)(" & Val (val) & ");");
      ELSIF MSIR.GetValueKind (val) = ValueKind.ConstNil THEN
        Put ("m3_memset(" & Val (addr) & ", 0, " & Fmt.Int (Size (t, a)) & ");");
      ELSE
        WITH vi = InfoOf (val) DO
          IF vi # NIL AND vi.from # NIL THEN val := vi.from END;
        END;
        Put ("m3_memmove(" & Val (addr) & ", " & Val (val) & ", "
             & Fmt.Int (Size (t, a)) & ");");
      END;
    ELSIF lv # NIL THEN
      Put (lv & " = " & Val (val) & ";");
    ELSE
      Put ("m3_st_" & CType (t) & "(" & Val (addr) & ", " & Val (val) & ");");
    END;
  END GenStore;

(* The unsigned type a shift's or rotate's count n is tested or masked
   in: a word's, or n's own if wider (a LONGINT's count on a 32-bit
   target), so that no bit of it is lost. *)
PROCEDURE CountType (n: MSIR.Value): TEXT =
  BEGIN
    RETURN UType (MAX (WordBits, IntBits (MSIR.ValueType (n))));
  END CountType;

(* x op y in the unsigned type of the width, as t. *)
PROCEDURE Arith (i: MSIR.Insn;  op: TEXT): TEXT =
  VAR t := MSIR.ValueType (MSIR.InsnResult (i));  at := AType (IntBits (t));
  BEGIN
    RETURN Cast (CType (t), "(" & Cast (at, Val (MSIR.InsnOperand (i, 0))) & " "
                               & op & " " & Cast (at, Val (MSIR.InsnOperand (i, 1)))
                               & ")");
  END Arith;

PROCEDURE CmpText (p: MSIR.CmpPred): TEXT =
  BEGIN
    CASE p OF
    | MSIR.CmpPred.Eq => RETURN "==";
    | MSIR.CmpPred.Ne => RETURN "!=";
    | MSIR.CmpPred.Slt, MSIR.CmpPred.Ult => RETURN "<";
    | MSIR.CmpPred.Sle, MSIR.CmpPred.Ule => RETURN "<=";
    | MSIR.CmpPred.Sgt, MSIR.CmpPred.Ugt => RETURN ">";
    | MSIR.CmpPred.Sge, MSIR.CmpPred.Uge => RETURN ">=";
    END;
  END CmpText;

(* Generate i, of the procedure's block bi. *)
PROCEDURE GenInsn (i: MSIR.Insn;  bi: INTEGER) =
  VAR op := MSIR.InsnOp (i);  res := MSIR.InsnResult (i);
      nOps := MSIR.InsnOperandCount (i);  rt: MSIR.T;  ct: TEXT;
      a: INTEGER;
  PROCEDURE Op0 (): TEXT = BEGIN RETURN Val (MSIR.InsnOperand (i, 0)) END Op0;
  PROCEDURE Op1 (): TEXT = BEGIN RETURN Val (MSIR.InsnOperand (i, 1)) END Op1;
  BEGIN
    IF op = Op.Alloca THEN RETURN END;
    IF res # NIL THEN
      rt := MSIR.ValueType (res);  ct := CType (rt);
      (* a pure value no one reads, or an address its loads and stores
         name *)
      IF NOT IsRead (res) AND op IN Pure THEN RETURN END;
    END;
    LineOf (i);
    CASE op OF
    | Op.AllocaDyn =>
        Def (res, "(ADDRESS)alloca((size_t)" & Op0 () & ")");
    | Op.Load =>
        GenLoad (res, MSIR.InsnOperand (i, 0), rt);
        IF MSIR.InsnOnce (i) THEN
          VAR vi := InfoOf (res);
          BEGIN
            IF vi.uses > 0 AND vi.from = NIL THEN
              IF vi.kind = VKind.Local THEN
                Put ("m3_once(" & vi.c & ");");
              ELSIF vi.kind = VKind.Agg THEN
                KeepCopy (vi.c, Size (rt, a));
              END;
            END;
          END;
        END;
    | Op.Store =>
        GenStore (MSIR.InsnOperand (i, 0), MSIR.InsnOperand (i, 1));
        IF MSIR.InsnOnce (i) THEN
          KeepCopy (Op1 (), Size (MSIR.ValueType (MSIR.InsnOperand (i, 0)), a));
        END;
    | Op.GcStore =>
        IF nOps = 3 AND MSIR.InsnOperand (i, 2) # NIL THEN
          WriteBarrier (MSIR.InsnOperand (i, 2));
        END;
        GenStore (MSIR.InsnOperand (i, 0), MSIR.InsnOperand (i, 1));
    | Op.GcDirty => WriteBarrier (MSIR.InsnOperand (i, 0));
    | Op.GcLoadBlock =>
        VAR off := MSIRLayout.Bytes (lay, MSIR.InsnBlockMap (i), "gc_map (block copy)");
            n := "1";
        BEGIN
          IF nOps > 1 AND MSIR.InsnOperand (i, 1) # NIL THEN
            n := Val (MSIR.InsnOperand (i, 1));
          END;
          Put (HookSym (MSIR.RtHook.CheckLoadTracedBlock) & "(" & Op0 () & ", "
               & SegAddr (lay.cseg, off) & ", (" & IntC & ")" & n & ", "
               & Fmt.Int (MSIR.InsnBlockStride (i)) & ");");
        END;

    | Op.PtrAdd, Op.FieldAddr => Def (res, AddrExpr (i));
    | Op.PtrAddDyn =>
        Def (res, "((ADDRESS)((size_t)" & Op0 () & " + (size_t)" & Op1 () & "))");
    | Op.ArrayElemAddr =>
        VAR t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        BEGIN
          IF IsPtr (t) THEN t := MSIR.EltType (t) END;
          Def (res, "((ADDRESS)((size_t)" & Op0 () & " + (size_t)" & Op1 ()
                    & " * " & Fmt.Int (Size (MSIR.FixedArrayElt (t), a)) & "))");
        END;
    | Op.OpenArraySize =>
        Def (res, Cast (ct, "m3_ld_" & IntC & "(" & Offset (Op0 (),
               B (M3RT.OA_sizes) + MSIR.GetIntVal (MSIR.InsnOperand (i, 1))
                                    * Target.Integer.bytes) & ")"));
    | Op.OpenArrayElemAddr =>
        (* data + ((i0*n1 + i1)*n2 + ...) * sizeof (elt), in size_t *)
        VAR oa := Op0 ();  t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
            idx := "(size_t)" & Val (MSIR.InsnOperand (i, 1));
        BEGIN
          FOR k := 1 TO MSIR.OpenArrayRank (t) - 1 DO
            idx := "(" & idx & " * (size_t)m3_ld_" & IntC & "("
                   & Offset (oa, B (M3RT.OA_sizes) + k * Target.Integer.bytes)
                   & ") + (size_t)" & Val (MSIR.InsnOperand (i, 1 + k)) & ")";
          END;
          Def (res, "((ADDRESS)((size_t)m3_ld_ADDRESS(" & Offset (oa, B (M3RT.OA_elt_ptr))
                    & ") + " & idx & " * " & Fmt.Int (Size (MSIR.OpenArrayElt (t), a))
                    & "))");
        END;

    | Op.IAdd => Def (res, Arith (i, "+"));
    | Op.ISub => Def (res, Arith (i, "-"));
    | Op.IMul => Def (res, Arith (i, "*"));
    | Op.IAnd => Def (res, Arith (i, "&"));
    | Op.IOr => Def (res, Arith (i, "|"));
    | Op.IXor => Def (res, Arith (i, "^"));
    | Op.IDiv, Op.IMod =>
        VAR st := SType (IntBits (rt));  f := "m3_div_";
        BEGIN
          IF op = Op.IMod THEN f := "m3_mod_" END;
          Def (res, Cast (ct, f & st & "(" & Cast (st, Op0 ()) & ", "
                              & Cast (st, Op1 ()) & ")"));
        END;
    | Op.IUDiv, Op.IUMod =>
        VAR ut := UType (IntBits (rt));  o := " / ";
        BEGIN
          IF op = Op.IUMod THEN o := " % " END;
          Def (res, Cast (ct, "(" & Cast (ut, UVal (rt, Op0 ())) & o
                              & Cast (ut, UVal (rt, Op1 ())) & ")"));
        END;
    | Op.IShl, Op.ILShr, Op.IAShr =>
        VAR w := IntBits (rt);  x := Op0 ();  n := Op1 ();
            ut := UType (w);  st := SType (w);
            big := "(" & CountType (MSIR.InsnOperand (i, 1)) & ")" & n & " >= " & Fmt.Int (w);
            e: TEXT;
        BEGIN
          CASE op OF
          | Op.IShl =>
              e := "(" & big & " ? 0 : (" & Cast (AType (w), x) & " << " & n & "))";
          | Op.ILShr =>
              e := "(" & big & " ? 0 : (" & Cast (ut, UVal (rt, x)) & " >> " & n & "))";
          ELSE (* IAShr: on the complement for a negative x, so in unsigned *)
              n := "(" & big & " ? " & Fmt.Int (w - 1) & " : " & n & ")";
              e := "(" & Cast (st, x) & " < 0 ? " & Cast (ut, "~" & Cast (ut, "("
                       & Cast (ut, "~" & Cast (ut, x)) & " >> " & n & ")"))
                   & " : " & Cast (ut, "(" & Cast (ut, x) & " >> " & n & ")") & ")";
          END;
          Def (res, Cast (ct, Cast (ut, e)));
        END;
    | Op.IRotL, Op.IRotR =>
        VAR w := IntBits (rt);  ut := UType (w);  x := Cast (ut, Op0 ());
            k := "((" & CountType (MSIR.InsnOperand (i, 1)) & ")" & Op1 () & " & "
                 & Fmt.Int (w - 1) & ")";
            l := "<<";  r := ">>";
        BEGIN
          IF op = Op.IRotR THEN l := ">>";  r := "<<" END;
          Def (res, Cast (ct, Cast (ut, "(" & Cast (AType (w), x) & " " & l & " " & k
                    & ") | (" & Cast (AType (w), x) & " " & r & " ((" & Fmt.Int (w)
                    & " - " & k & ") & " & Fmt.Int (w - 1) & "))")));
        END;
    | Op.Select =>
        Def (res, "(" & Op0 () & " ? " & Op1 () & " : "
                  & Val (MSIR.InsnOperand (i, 2)) & ")");

    | Op.FAdd => Def (res, "(" & Op0 () & " + " & Op1 () & ")");
    | Op.FSub => Def (res, "(" & Op0 () & " - " & Op1 () & ")");
    | Op.FMul => Def (res, "(" & Op0 () & " * " & Op1 () & ")");
    | Op.FDiv => Def (res, "(" & Op0 () & " / " & Op1 () & ")");
    | Op.FNeg => Def (res, "(-" & Op0 () & ")");
    | Op.FPAbs =>
        (* as M3C's abs: -0.0 stays -0.0 *)
        Def (res, "(" & Op0 () & " < 0 ? -" & Op0 () & " : " & Op0 () & ")");
    | Op.FPFloor, Op.FPCeil, Op.FPRound =>
        (* Not through an integer, which could not hold every result.  The
           helper calls floor, ceil or trunc of the C library, as FLOOR,
           CEILING and TRUNC did before; C has no operator for it. *)
        VAR cop := RoundOp[op];
        BEGIN
          roundUsed[cop] := TRUE;
          Def (res, Cast (ct, "m3_f" & ConvertName[cop] & "(" & Op0 () & ")"));
        END;

    | Op.AtomicFence, Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW,
      Op.AtomicCmpXchg => GenAtomic (i);
    | Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows =>
        (* whether the signed operation overflows, computed wrapping and
           tested, as MSIRToM3CG's OverflowFlag *)
        VAR t := MSIR.ValueType (MSIR.InsnOperand (i, 0));  w := IntBits (t);
            st := SType (w);  ut := UType (w);
            a := Cast (st, Op0 ());  b := Cast (st, Op1 ());  e: TEXT;
        BEGIN
          CASE op OF
          | Op.IAddOverflows =>
              e := "((" & a & " ^ " & Cast (st, "(" & Cast (ut, a) & " + " & Cast (ut, b) & ")")
                   & ") & (" & b & " ^ " & Cast (st, "(" & Cast (ut, a) & " + " & Cast (ut, b) & ")")
                   & ")) < 0";
          | Op.ISubOverflows =>
              e := "((" & a & " ^ " & b & ") & (" & a & " ^ "
                   & Cast (st, "(" & Cast (ut, a) & " - " & Cast (ut, b) & ")") & ")) < 0";
          ELSE
              e := "(" & a & " == -1 ? " & b & " == " & Cast (st, "(" & Cast (ut, "1") & " << "
                   & Fmt.Int (w - 1) & ")") & " : " & a & " != 0 && "
                   & Cast (st, "(" & Cast (ut, a) & " * " & Cast (ut, b) & ")") & " / " & a
                   & " != " & b & ")";
          END;
          Def (res, Cast (ct, "(" & e & ")"));
        END;
    | Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetSymDifference =>
        (* word by word into res's bytes (M3C's m3_set_union and friends) *)
        IF IsRead (res) THEN
          VAR o: TEXT;  wb := Fmt.Int (WordBytes);
              y := "m3_ld_" & WordC & "(" & Op1 () & " + " & wb & " * _k)";
          BEGIN
            CASE op OF
            | Op.SetUnion => o := " | " & y;
            | Op.SetIntersect => o := " & " & y;
            | Op.SetDifference => o := " & ~" & y;
            ELSE o := " ^ " & y;
            END;
            Put ("{ size_t _k; for (_k = 0; _k < " & Fmt.Int (SetBytes (rt) DIV WordBytes)
                 & "; ++_k) m3_st_" & WordC & "((ADDRESS)" & ResName (res)
                 & " + " & wb & " * _k, m3_ld_" & WordC & "(" & Op0 () & " + " & wb
                 & " * _k)" & o & "); }");
          END;
        END;
    | Op.SetSingleton, Op.SetRange =>
        IF IsRead (res) THEN
          VAR lo := "(" & WordC & ")" & Op0 ();  hi := lo;
              wb := Fmt.Int (WordBytes);  wn := Fmt.Int (WordBits);
          BEGIN
            IF op = Op.SetRange THEN hi := "(" & WordC & ")" & Op1 () END;
            Put ("m3_memset((ADDRESS)" & ResName (res) & ", 0, " & Fmt.Int (SetBytes (rt)) & ");");
            Put ("{ " & WordC & " _a = " & lo & ", _b = " & hi & ", _e;");
            Put ("  for (_e = _a; _e <= _b && _e >= _a; ++_e) m3_st_" & WordC & "((ADDRESS)"
                 & ResName (res) & " + " & wb & " * (_e / " & wn & "), m3_ld_" & WordC
                 & "((ADDRESS)" & ResName (res) & " + " & wb & " * (_e / " & wn
                 & ")) | ((" & WordC & ")1 << (_e % " & wn & "))); }");
          END;
        END;
    | Op.SetMember =>
        VAR e := "(" & WordC & ")" & Op1 ();  wn := Fmt.Int (WordBits);
        BEGIN
          Def (res, Cast (ct, "((m3_ld_" & WordC & "(" & Op0 () & " + " & Fmt.Int (WordBytes)
                              & " * (" & e & " / " & wn & ")) >> (" & e & " % " & wn
                              & ")) & 1)"));
        END;
    | Op.ICmp =>
        VAR p := MSIR.InsnCmpPred (i);  t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
            k: TEXT;
        BEGIN
          IF IsWideSet (t) THEN
            k := "==";
            IF p = MSIR.CmpPred.Ne THEN k := "!=" END;
            Def (res, Cast (ct, "(m3_memcmp(" & Op0 () & ", " & Op1 () & ", "
                                & Fmt.Int (SetBytes (t)) & ") " & k & " 0)"));
            RETURN;
          END;
          IF IsPtr (t) THEN
            k := "size_t";
          ELSIF p IN SET OF MSIR.CmpPred {MSIR.CmpPred.Ult, MSIR.CmpPred.Ule,
                                          MSIR.CmpPred.Ugt, MSIR.CmpPred.Uge,
                                          MSIR.CmpPred.Eq, MSIR.CmpPred.Ne} THEN
            k := UType (IntBits (t));
            Def (res, Cast (ct, "(" & Cast (k, UVal (t, Op0 ())) & " " & CmpText (p) & " "
                                & Cast (k, UVal (t, Op1 ())) & ")"));
            RETURN;
          ELSE
            k := SType (IntBits (t));
          END;
          Def (res, Cast (ct, "(" & Cast (k, Op0 ()) & " " & CmpText (p) & " "
                              & Cast (k, Op1 ()) & ")"));
        END;
    | Op.FCmp =>
        VAR x := Op0 ();  y := Op1 ();  e: TEXT;
        BEGIN
          CASE MSIR.InsnFCmpPred (i) OF
          | MSIR.FCmpPred.OEq => e := x & " == " & y;
          | MSIR.FCmpPred.ONe => e := x & " < " & y & " || " & x & " > " & y;
          | MSIR.FCmpPred.OLt => e := x & " < " & y;
          | MSIR.FCmpPred.OLe => e := x & " <= " & y;
          | MSIR.FCmpPred.OGt => e := x & " > " & y;
          | MSIR.FCmpPred.OGe => e := x & " >= " & y;
          | MSIR.FCmpPred.ORd => e := x & " == " & x & " && " & y & " == " & y;
          | MSIR.FCmpPred.UNe => e := x & " != " & y;
          | MSIR.FCmpPred.ULt => e := "!(" & x & " >= " & y & ")";
          | MSIR.FCmpPred.ULe => e := "!(" & x & " > " & y & ")";
          | MSIR.FCmpPred.UGt => e := "!(" & x & " <= " & y & ")";
          | MSIR.FCmpPred.UGe => e := "!(" & x & " < " & y & ")";
          END;
          Def (res, Cast (ct, "(" & e & ")"));
        END;

    | Op.Br =>
        VAR target := MSIR.InsnBrTarget (i, 0);
        BEGIN
          PassArgs (i, 0, target);
          Jump (target, NextBlock (bi));
        END;
    | Op.CondBr =>
        VAR t := MSIR.InsnBrTarget (i, 0);  f := MSIR.InsnBrTarget (i, 1);
            usual := MSIR.InsnUsual (i);
        BEGIN
          IF t = NextBlock (bi) AND f # t THEN
            CASE usual OF
            | MSIR.Usual.Unknown => Put ("if (!" & Op0 () & ") {");
            | MSIR.Usual.True    => Put ("if (m3_unlikely(!" & Op0 () & ")) {");
            | MSIR.Usual.False   => Put ("if (m3_likely(!" & Op0 () & ")) {");
            END;
            PassArgs (i, 1, f);
            Put ("  goto " & LabelOf (f) & ";");
            Put ("}");
            PassArgs (i, 0, t);
          ELSE
            CASE usual OF
            | MSIR.Usual.Unknown => Put ("if (" & Op0 () & ") {");
            | MSIR.Usual.True    => Put ("if (m3_likely(" & Op0 () & ")) {");
            | MSIR.Usual.False   => Put ("if (m3_unlikely(" & Op0 () & ")) {");
            END;
            PassArgs (i, 0, t);
            Put ("  goto " & LabelOf (t) & ";");
            Put ("}");
            PassArgs (i, 1, f);
            Jump (f, NextBlock (bi));
          END;
        END;
    | Op.Ret =>
        PopRaisesFrame ();
        IF NeverReturns (curProc) THEN
          (* Control does not get here, but the C compiler cannot tell, and
             clang rejects a return.  RTHooks, which defines ReportFault, has
             NIL checks that call it. *)
          Fault (M3CG.RuntimeError.UnhandledException, MSIR.InsnSrcLine (i));
        ELSIF nOps = 0 OR MSIR.InsnOperand (i, 0) = NIL THEN
          Put ("return;");
        ELSE
          Put ("return " & Cast (RetText (curProc), Op0 ()) & ";");
        END;
    | Op.UnwindTo => Leave (curScope, MSIR.InsnBrTarget (i, 0), i, FALSE, NIL);
    | Op.RetThroughEnvelope =>
        IF nOps = 0 OR MSIR.InsnOperand (i, 0) = NIL THEN
          Leave (curScope, NIL, NIL, TRUE, NIL);
        ELSE
          Leave (curScope, NIL, NIL, TRUE, MSIR.InsnOperand (i, 0));
        END;
    | Op.EndFinally => EndFinally (curScope);
    | Op.HandlerActivation =>
        (* the handled exception's activation; in FINALLY code, the one
           that entered it, or NIL if none did *)
        VAR e := EHOf (MSIREHPlan.HandlerOwner (curScope));
        BEGIN
          IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Except THEN
            Def (res, ActOf (e));
          ELSE
            (* ex_frame, or ex_seh's FINALLY lowered as a handler (IsCorner) *)
            Def (res, "(" & e.sel & " == " & Fmt.Int (MSIREHPlan.Sel_Exc) & " ? "
                      & ActOf (e) & " : (ADDRESS)0)");
          END;
        END;
    | Op.Unreachable =>
        Fault (M3CG.RuntimeError.UnhandledException, MSIR.InsnSrcLine (i));
    | Op.Case => GenCase (i);
    | Op.Typecase =>
        (* the index of the first clause whose type the referent has, or of
           the last, ELSE, as MSIRToM3CG's case_jump on ScanTypecase *)
        VAR h := MSIR.ModuleRtHook (mod, MSIR.RtHook.ScanTypecase);
            n := MSIR.InsnTypecaseClauseCount (i);
        BEGIN
          Put ("switch ((" & IntC & ")" & DeclareProc (h) & "("
               & Cast (CType (MSIR.ValueType (MSIR.ProcParam (h, 0))), Op0 ()) & ", "
               & Cast (CType (MSIR.ValueType (MSIR.ProcParam (h, 1))),
                       SegAddr (lay.dseg, MSIRLayout.TypecaseOff (lay, i))) & ")) {");
          FOR k := 0 TO n - 2 DO
            Put ("case " & Fmt.Int (k) & ": goto "
                 & LabelOf (MSIR.InsnTypecaseClause (i, k).block) & ";");
          END;
          Put ("default: goto " & LabelOf (MSIR.InsnTypecaseClause (i, n - 1).block) & ";");
          Put ("}");
        END;

    | Op.Call =>
        VAR callee := MSIR.InsnCallee (i);
        BEGIN
          CASE MemOp (callee) OF
          | Mem.Copy, Mem.Move =>
              VAR f := "m3_memcpy(";
              BEGIN
                IF MemOp (callee) = Mem.Move THEN f := "m3_memmove(" END;
                Put (f & Op0 () & ", " & Op1 () & ", (size_t)"
                     & Val (MSIR.InsnOperand (i, 2)) & ");");
                Def (res, Op0 ());
                IF MSIR.InsnOnce (i) THEN
                  WITH n = MSIR.InsnOperand (i, 2) DO
                    IF MSIR.GetValueKind (n) = ValueKind.ConstInt AND MSIR.IntValFits (n)
                      THEN KeepCopy (Op0 (), MSIR.GetIntVal (n));
                      ELSE Put ("m3_once_copy_n(" & Op0 () & ");");
                    END;
                  END;
                END;
              END;
          | Mem.Zero =>
              Put ("m3_memset(" & Op0 () & ", (int)" & Op1 () & ", (size_t)"
                   & Val (MSIR.InsnOperand (i, 2)) & ");");
              Def (res, Op0 ());
          | Mem.Compare =>
              CallStmt (res, "m3_memcmp(" & Op0 () & ", " & Op1 () & ", (size_t)"
                             & Val (MSIR.InsnOperand (i, 2)) & ")");
          | Mem.None =>
              VAR args := ArgList (i, 0, callee);
              BEGIN
                IF Text.Length (argPre) > 0 THEN Put ("{ " & argPre) END;
                CallStmt (res, DeclareProc (callee) & args, ExtStruct (MSIR.ProcResultType (callee)));
                IF Text.Length (argPre) > 0 THEN Put ("}") END;
              END;
          END;
        END;
    | Op.CallIndirect =>
        CallStmt (res, "((" & FnType (i) & ")" & Op0 () & ")" & ArgList (i, 1, NIL));

    | Op.Convert => GenConvert (i);
    | Op.SIToFP =>
        Def (res, Cast (ct, Cast (SType (IntBits (MSIR.ValueType (MSIR.InsnOperand (i, 0)))),
                                  Op0 ())));
    | Op.FPToSI =>
        truncUsed := TRUE;
        Def (res, Cast (ct, "m3_trunc(" & Op0 () & ")"));
    | Op.FPExt, Op.FPTrunc => Def (res, Cast (ct, Op0 ()));
    | Op.ZExt =>
        Def (res, Cast (ct, UVal (MSIR.ValueType (MSIR.InsnOperand (i, 0)), Op0 ())));
    | Op.SExt =>
        VAR st := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        BEGIN
          IF IntBits (st) = 1 THEN
            Def (res, Cast (ct, "(-" & Cast ("INT32", Op0 ()) & ")"));
          ELSE
            Def (res, Cast (ct, Cast (SType (IntBits (st)), Op0 ())));
          END;
        END;
    | Op.INarrow =>
        IF IntBits (rt) = 1 THEN
          Def (res, Cast (ct, "(" & Op0 () & " & 1)"));
        ELSE
          Def (res, Cast (ct, Cast (UType (IntBits (rt)), Op0 ())));
        END;

    | Op.NilCheck =>
        (* a local's or the unit's address is never NIL (and gcc's -Waddress
           says so) *)
        IF NOT (IsSlot (MSIR.InsnOperand (i, 0)) OR IsSymbol (MSIR.InsnOperand (i, 0))) THEN
          Put ("if (" & Op0 () & " == 0)");
          Fault (VAL (MSIR.InsnCheckCode (i), M3CG.RuntimeError), MSIR.InsnSrcLine (i));
        END;
    | Op.SubscriptCheck =>
        (* 0 <= idx < bound, compared unsigned, at INTEGER's width *)
        VAR ut := UType (MAX (Target.Integer.size,
                              MAX (IntBits (MSIR.ValueType (MSIR.InsnOperand (i, 0))),
                                   IntBits (MSIR.ValueType (MSIR.InsnOperand (i, 1))))));
        BEGIN
          Put ("if ((" & ut & ")" & Op0 () & " >= (" & ut & ")" & Op1 () & ")");
        END;
        Fault (VAL (MSIR.InsnCheckCode (i), M3CG.RuntimeError), MSIR.InsnSrcLine (i));
    | Op.RangeCheck =>
        VAR v := MSIR.InsnOperand (i, 0);  t := MSIR.ValueType (v);
            u := MSIR.InsnCheckUnsigned (i);  w := IntBits (t);
            lo := MSIR.InsnOperand (i, 1);  hi := MSIR.InsnOperand (i, 2);
            noLo := MSIRRuntime.Extreme (lo, TRUE, u, w);
            noHi := MSIRRuntime.Extreme (hi, FALSE, u, w);
            k := SType (w);  x, c: TEXT;
        PROCEDURE Bound (e: TEXT): TEXT =
          (* as compared: an odd width's bits when unsigned *)
          BEGIN
            IF u THEN RETURN Cast (k, UVal (t, e)) END;
            RETURN Cast (k, e);
          END Bound;
        BEGIN
          IF u THEN k := UType (w) END;
          x := Bound (Val (v));
          IF NOT (noLo AND noHi) THEN
            IF noLo THEN
              c := Bound (Val (hi)) & " < " & x;
            ELSIF noHi THEN
              c := x & " < " & Bound (Val (lo));
            ELSE
              c := x & " < " & Bound (Val (lo)) & " || " & Bound (Val (hi))
                   & " < " & x;
            END;
            Put ("if (" & c & ")");
            Fault (VAL (MSIR.InsnCheckCode (i), M3CG.RuntimeError), MSIR.InsnSrcLine (i));
          END;
        END;
    ELSE
      <* ASSERT FALSE *>
    END;
  END GenInsn;

CONST
  (* Ops with a result and no effect: not generated if the result is not
     read. *)
  Pure = SET OF Op {
    Op.IAdd, Op.ISub, Op.IMul, Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr,
    Op.IAShr, Op.IRotL, Op.IRotR, Op.Select, Op.FAdd, Op.FSub, Op.FMul,
    Op.FDiv, Op.FNeg, Op.FPAbs, Op.FPFloor, Op.FPCeil, Op.FPRound, Op.ICmp,
    Op.FCmp, Op.Convert, Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc, Op.ZExt,
    Op.SExt, Op.INarrow, Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn,
    Op.ArrayElemAddr };
  RoundOp = ARRAY [Op.FPFloor .. Op.FPRound] OF M3CG.ConvertOp {
    M3CG.ConvertOp.Floor, M3CG.ConvertOp.Ceiling, M3CG.ConvertOp.Round };
  ConvertName = ARRAY M3CG.ConvertOp OF TEXT {"round", "trunc", "floor", "ceil"};


(* Convert: a representation change (MSIR.BuildConvert): integers widen
   by the source's signedness and narrow by truncation; pointers and words
   convert; a float and an integer of its size are a bit copy. *)
PROCEDURE GenConvert (i: MSIR.Insn) =
  VAR res := MSIR.InsnResult (i);  src := MSIR.InsnOperand (i, 0);
      st := MSIR.ValueType (src);  dt := MSIR.InsnTargetType (i);
      x := Val (src);  ct: TEXT;
  BEGIN
    IF dt = NIL THEN dt := MSIR.ValueType (res) END;
    ct := InfoOf (res).ct;
    IF IsPtr (st) AND IsPtr (dt) THEN
      Def (res, x);
    ELSIF IsFloat (st) AND IsPtr (dt) AND MSIR.BitWidth (st) # Target.Address.size THEN
      IF IsRead (res) THEN
        Put ("{ " & CType (st) & " _f = " & x & "; " & UType (MSIR.BitWidth (st))
             & " _b; m3_memcpy(&_b, &_f, sizeof _b); " & ResName (res)
             & " = (ADDRESS)(size_t)_b; }");
      END;
    ELSIF IsPtr (st) AND IsFloat (dt) AND MSIR.BitWidth (dt) # Target.Address.size THEN
      IF IsRead (res) THEN
        Put ("{ " & UType (MSIR.BitWidth (dt)) & " _b = (" & UType (MSIR.BitWidth (dt))
             & ")(size_t)" & x & "; m3_memcpy((ADDRESS)&" & ResName (res) & ", &_b, sizeof _b); }");
      END;
    ELSIF (IsFloat (st) AND IsPtr (dt)) OR (IsPtr (st) AND IsFloat (dt)) THEN
      (* the same bits, as the other type *)
      IF IsRead (res) THEN
        Put ("{ " & CType (st) & " _b = " & x & "; m3_memcpy((ADDRESS)&" & ResName (res)
             & ", &_b, sizeof _b); }");
      END;
    ELSIF IsFloat (st) AND NOT IsFloat (dt) THEN
      (* a bitcast to the integer of the float's width, then resized to the
         result: zero-extended or truncated (MSIRToM3CG's) *)
      VAR ft := UType (MSIR.BitWidth (st));
      BEGIN
        Put ("{ " & CType (st) & " _f = " & x & "; " & ft
             & " _b; m3_memcpy(&_b, &_f, sizeof _b);");
        Def (res, Cast (ct, "_b"));
        Put ("}");
      END;
    ELSIF IsFloat (dt) AND NOT IsFloat (st) THEN
      (* the integer's bits, zero-extended or truncated to the float's
         width, as the float *)
      VAR ft := UType (MSIR.BitWidth (dt));
      BEGIN
        IF IsRead (res) THEN
          Put ("{ " & ft & " _b = " & Cast (ft, UVal (st, x)) & "; m3_memcpy((ADDRESS)&"
               & ResName (res) & ", &_b, sizeof _b); }");
        END;
      END;
    ELSIF IsPtr (st) THEN
      Def (res, Cast (ct, "(size_t)" & x));
    ELSIF IsPtr (dt) THEN
      (* extended by the integer's signedness, as MSIRToM3CG's IntToAddr *)
      IF MSIR.IsSignedInt (st) THEN
        Def (res, "((ADDRESS)(size_t)" & Cast ("INT64", x) & ")");
      ELSE
        Def (res, "((ADDRESS)(size_t)" & Cast ("UINT64", UVal (st, x)) & ")");
      END;
    ELSIF IsFloat (st) THEN
      Def (res, Cast (ct, x));
    ELSIF IntBits (dt) > IntBits (st) THEN
      (* by the source's signedness (MSIR.BuildConvert) *)
      IF MSIR.IsSignedInt (st) THEN
        Def (res, Cast (ct, Cast (SType (IntBits (st)), x)));
      ELSE
        Def (res, Cast (ct, UVal (st, x)));
      END;
    ELSE
      Def (res, Cast (ct, Cast (UType (IntBits (dt)), x)));
    END;
  END GenConvert;

(* CASE: a C switch on the selector's value as a Modula-3 value (unsigned
   if no value of it is negative); a label range of more than 64 values is
   tested before the switch. *)
PROCEDURE GenCase (i: MSIR.Insn) =
  CONST Wide = 64;
  VAR sel := MSIR.InsnOperand (i, 0);  t := MSIR.ValueType (sel);
      selMin, selMax: INTEGER;  k: TEXT;  x: TEXT;  cl: MSIR.CaseLabel;
      n := MSIR.InsnCaseLabelCount (i);
  BEGIN
    MSIR.InsnCaseBounds (i, selMin, selMax);
    IF selMin >= 0 THEN k := UType (IntBits (t)) ELSE k := SType (IntBits (t)) END;
    x := Cast (SType (MAX (IntBits (t), Target.Integer.size)), Cast (k, Val (sel)));
    FOR j := 0 TO n - 1 DO
      cl := MSIR.InsnCaseLabel (i, j);
      IF cl.hi - cl.lo >= Wide OR cl.hi - cl.lo < 0 THEN
        Put ("if (" & x & " >= " & Lit64 (cl.lo) & " && " & x & " <= "
             & Lit64 (cl.hi) & ") goto " & LabelOf (cl.block) & ";");
      END;
    END;
    Put ("switch (" & x & ") {");
    FOR j := 0 TO n - 1 DO
      cl := MSIR.InsnCaseLabel (i, j);
      IF NOT (cl.hi - cl.lo >= Wide OR cl.hi - cl.lo < 0) THEN
        (* not FOR v := cl.lo TO cl.hi: on a 32-bit cm3, hi may be
           LAST (INTEGER) (p186) *)
        VAR v := cl.lo;
        BEGIN
          LOOP
            Put ("case " & Lit64 (v) & ":");
            IF v = cl.hi THEN EXIT END;
            INC (v);
          END;
        END;
        Put ("  goto " & LabelOf (cl.block) & ";");
      END;
    END;
    Put ("default:");
    Put ("  goto " & LabelOf (MSIR.InsnCaseDefault (i)) & ";");
    Put ("}");
  END GenCase;

(* An integer literal of the value v, as C reads it the same whatever the
   width of the compiler's own INTEGER (a 32-bit cm3 for a 32-bit target, or
   a 64-bit one generating its C). *)
PROCEDURE Lit64 (v: INTEGER): TEXT =
  CONST Min32 = -16_7FFFFFFF - 1;
  BEGIN
    IF -16_7FFFFFFF < v AND v < 16_7FFFFFFF THEN RETURN Fmt.Int (v) END;
    IF v = FIRST (INTEGER) AND FIRST (INTEGER) < Min32 THEN
      RETURN "(-INT64_(9223372036854775807) - 1)";
    END;
    RETURN "INT64_(" & Fmt.Int (v) & ")";
  END Lit64;

BEGIN
END MSIRToC.
