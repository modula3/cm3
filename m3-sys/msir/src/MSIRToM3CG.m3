(* MSIRToM3CG; the interface has the overview.  Sections, in order:
   fallback reasons (Why, Fail); Lower's shared state; MSIR types to M3CG
   types and layout; linker names (CSymbol); the Lowerable checks; segment
   layout (Setup) and emission (GenSeg, the Emit* items); object link
   procedures; procedure declarations and imports; the unit (Lower);
   values (temporaries, aggregate copies, bitcasts, odd-width integers,
   wide-set constants, Push/Def); EH scope state and block placement;
   ex_frame frames; landing pads, handler dispatch, exits and FINALLY;
   GenProc and argument passing; instruction helpers (compares, GC
   barriers, memory ops, returns); GenInsn. *)

MODULE MSIRToM3CG;

IMPORT RTParams, Stdio, MSIR, MSIRPrinter, MSIRRuntime, M3CG, M3CG_Ops, M3ID, RefSeq, TextIntTbl, M3RT, Target, TargetMap, TFloat, TInt, TWord, TextRefTbl, Fmt,
       Text, Word, Wr, Thread, FileWr, OSError, TextSeq, TextArraySort, TextWr;

FROM MSIR IMPORT Op, TypeKind, ValueKind;
IMPORT MSIRLayout, MSIREHPlan, MSIROutline;
FROM MSIREHPlan IMPORT Sel_Exc, Sel_Return, FirstTarget, IsProtected, HasPad,
     HandlerOwner, FirstFinally;
FROM MSIRLayout IMPORT Seg, Item, Loc, Backing, CharsItem, BytesItem,
     ProcInfoItem, ModuleInfoItem, GlobalsItem, SpaceItem, ImportsItem,
     TypecellItem, BrandItem, MethodsItem, TypeLinkItem, RevItem, ExcItem,
     TextMethodsItem, TextLitItem, ConstArrayItem, TypecaseItem, HandlesItem,
     LinkMode, MethodMode, TK_Obj, TK_Array, IsStandalone, IsBacking,
     IsInt, IsOddInt, IsPtr, IsFloat, IsWideSet, SetBytes, IntBits,
     OddIntBytes, B, RoundUp, Size, FieldOffset;

CONST
  KindText = ARRAY TypeKind OF TEXT {
    "void", "i1", "i8", "i16", "i32", "i64", "iwide", "w8", "w16", "w32",
    "w64", "f32", "f64", "f128", "ptr", "gcref", "gcslot", "struct", "object",
    "openarray", "fixedarray", "enum" };

TYPE
  Features = REF RECORD
    n    : INTEGER := 0;
    list : ARRAY [0..63] OF TEXT;
  END;

PROCEDURE Note (f: Features;  what: TEXT) =
  BEGIN
    FOR i := 0 TO f.n - 1 DO
      IF Text.Equal (f.list[i], what) THEN RETURN END;
    END;
    IF f.n < NUMBER (f.list) THEN f.list[f.n] := what;  INC (f.n) END;
  END Note;

PROCEDURE HasPrefix (t, p: TEXT): BOOLEAN =
  BEGIN
    RETURN Text.Length (t) >= Text.Length (p)
       AND Text.Equal (Text.Sub (t, 0, Text.Length (p)), p);
  END HasPrefix;


(*=================================================================== Lower *)

(* The lowering follows CG's data conventions, so a lowered unit links with
   units compiled through the front end's own M3CG stream:
   - one data segment ("M_<Mod>" / "I_<Mod>"): RT0.ModuleInfo, then the
     user globals at the front end's offsets, then the RT0.ImportInfo
     records;
   - one constant segment: procedure names, the RT0.ProcInfo table, the
     source file name and the global GC map.
   SSA values live in locals.  Integers are held at CG's stack width
   (StackZ: Target.Integer.cg_type, or Int64 for a type wider than
   INTEGER), sign-extended from their MSIR width (i1 as 0/1), so every
   operation is computed at that width and re-canonicalised. *)

TYPE

  ValKind = {Temp, AddrOf, Param};
  ValLoc = REF RECORD
    kind : ValKind;
    var  : M3CG.Var;
    t    : MSIR.T;
    pool : Pool := NIL;  (* var is a shared slot of pool's, given back after
                            the value's last use (SlotReuse) *)
  END;
  FreeList = REF RECORD name: TEXT;  next: FreeList END;

  ProcRef = REF RECORD p: M3CG.Proc END;
  LabelRef = REF RECORD l: M3CG.Label END;

VAR
  (* State of one Lower call; the compiler is single-threaded here. *)
  cg        : M3CG_Ops.Public;
  mod       : MSIR.Module;
  modName   : TEXT;
  isIface   : BOOLEAN;
  procs     : TextRefTbl.T;   (* C symbol -> ProcRef *)
  vals      : TextRefTbl.T;   (* SSA name -> ValLoc, per procedure *)
  deferred  : TextRefTbl.T;   (* SSA name -> its Insn, if built at its use (B59) *)
  dead      : TextRefTbl.T;   (* SSA name -> its Insn, if pure and unused *)
  unused    : TextRefTbl.T;   (* SSA name -> its Insn, if impure and unused *)
  discard   : ARRAY M3CG.ZType OF M3CG.Var;  (* per procedure: where unused results go *)
  stats     := FALSE;         (* @M3msircgstats[=FILE]: why values have temporaries *)
  whyTemp   : TextRefTbl.T;   (* SSA name -> TEXT, the reason, per procedure *)
  crossBlk  : TextRefTbl.T;   (* @M3msircgstats: SSA names used outside their block *)
  statTbl   : TextRefTbl.T := NIL;  (* reason -> REF INTEGER, per compiler run *)
  inlineVal : MSIR.Value := NIL;  (* the deferred value being built *)
  noTrees   := FALSE;        (* @M3nomsirtrees *)
  noRuns    := FALSE;        (* @M3nomsirruns *)
  noDead    := FALSE;        (* @M3nomsirdead: a temporary for every value, used or not *)
  noCalls   := FALSE;        (* @M3nomsircalltrees: every call result a temporary *)
  noFree    := FALSE;        (* @M3nomsirfreetemps: every temporary a local, never freed *)
  blockTemp : TextRefTbl.T;   (* SSA name -> its DefAt, if read only in its own run (FindRuns) *)
  insnTemps := NEW (RefSeq.T).init ();  (* Held slots of the current instruction *)
  freeAfter : REF ARRAY OF REF ARRAY OF FreeList;
  inRun     : REF ARRAY OF BOOLEAN;  (* block k continues block k-1's run *)
  nextBlk   : MSIR.Block := NIL;  (* the block to be generated after this one *)
                              (* [block][insn]: temporaries to free after the
                                 instruction is generated, per procedure *)
  noTypes  := FALSE;        (* @M3nomsirtypes: no type declarations (B52) *)
  debugDecls := FALSE;      (* the back end reads the declarations that are
                               debug information only (export_unit, an
                               object's methods): not M3C, which has no use for
                               them (decision 3, 6b.3) *)
  noChecks  := FALSE;        (* @M3nomsirchecks: expand every check (B57) *)
  trace     := FALSE;        (* @M3msircgtrace: name each procedure *)
  blocks    : TextRefTbl.T;   (* block label -> LabelRef, per procedure *)
  binder    : M3CG.Proc;
  curLine   : INTEGER;
  Int, Wrd  : M3CG.IType;     (* Target.Integer.cg_type, Target.Word.cg_type *)

CONST
  Int64 = M3CG.Type.Int64;
  RoundOp = ARRAY [Op.FPFloor .. Op.FPRound] OF M3CG.ConvertOp {
    M3CG.ConvertOp.Floor, M3CG.ConvertOp.Ceiling, M3CG.ConvertOp.Round };
  Word64 = M3CG.Type.Word64;
  Addr = M3CG.Type.Addr;

(*--------------------------------------------------------------- reasons *)

TYPE Why = OBJECT wr: Wr.T;  ok := TRUE;  mod: TEXT;  seen: Features END;

PROCEDURE Fail (w: Why;  what: TEXT) =
  VAR n: INTEGER;
  BEGIN
    IF w.seen = NIL THEN w.seen := NEW (Features) END;
    n := w.seen.n;
    Note (w.seen, what);
    IF w.seen.n > n AND w.wr # NIL THEN
      TRY
        Wr.PutText (w.wr, "msir-cg: " & w.mod & " fallback: " & what & "\n");
      EXCEPT Wr.Failure, Thread.Alerted =>
      END;
    END;
    w.ok := FALSE;
  END Fail;

(*------------------------------------------------------------------ types *)





(* Aggregates live in memory; their SSA values are addresses of temps. *)
PROCEDURE IsAgg (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND (MSIR.Kind (t) IN SET OF TypeKind {
             TypeKind.Struct, TypeKind.FixedArray, TypeKind.OpenArray }
             OR IsWideSet (t));
  END IsAgg;



PROCEDURE IsValue (t: MSIR.T): BOOLEAN =
  VAR a: INTEGER;
  BEGIN
    RETURN IsScalar (t) OR IsAgg (t) AND Size (t, a) >= 0;
  END IsValue;

PROCEDURE IsScalar (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN IsInt (t) OR IsPtr (t) OR IsFloat (t);
  END IsScalar;


(* The width of a float type, in bits. *)
PROCEDURE FloatBits (t: MSIR.T): INTEGER =
  BEGIN
    CASE MSIR.Kind (t) OF
    | TypeKind.F32 => RETURN 32;
    | TypeKind.F64 => RETURN 64;
    ELSE RETURN Target.Extended.size;
    END;
  END FloatBits;

PROCEDURE RType (t: MSIR.T): M3CG.RType =
  BEGIN
    CASE MSIR.Kind (t) OF
    | TypeKind.F32 => RETURN M3CG.Type.Reel;
    | TypeKind.F64 => RETURN M3CG.Type.LReel;
    ELSE RETURN M3CG.Type.XReel;
    END;
  END RType;

(* The operator type of a value of type t on the M3CG stack. *)
PROCEDURE ZType (t: MSIR.T): M3CG.ZType =
  BEGIN
    IF IsFloat (t) THEN RETURN RType (t) END;
    IF IsPtr (t) THEN RETURN Addr END;
    RETURN StackZ (t);
  END ZType;

(* CG's StackType (CG.Init): an integer no wider than INTEGER is computed
   at Target.Integer.cg_type, a wider one (LONGINT on a 32-bit target) at
   Int64; StackW is the unsigned type of the same width, and StackBits the
   width.  On a 64-bit target every integer is computed at 64 bits. *)
PROCEDURE StackZ (t: MSIR.T): M3CG.IType =
  BEGIN
    IF IntBits (t) > Target.Integer.size THEN RETURN Int64 END;
    RETURN Target.Integer.cg_type;
  END StackZ;

PROCEDURE StackW (t: MSIR.T): M3CG.IType =
  BEGIN
    IF IntBits (t) > Target.Integer.size THEN RETURN Word64 END;
    RETURN Target.Word.cg_type;
  END StackW;

PROCEDURE StackBits (t: MSIR.T): INTEGER =
  BEGIN
    IF IntBits (t) > Target.Integer.size THEN RETURN 64 END;
    RETURN Target.Integer.size;
  END StackBits;

(* Convert the integer on the stack, held at StackZ (from), to StackZ (to):
   M3CG's loophole between integer types of different widths is a C cast,
   sign-extending or truncating, as CG's VAL between INTEGER and LONGINT. *)
PROCEDURE Restack (from, to: MSIR.T) =
  BEGIN
    IF StackZ (from) # StackZ (to) THEN cg.loophole (StackZ (from), StackZ (to)) END;
  END Restack;

(* Push the integer v at the stack type z (for an index, count or shift
   amount, which M3CG takes at Target.Integer.cg_type). *)
PROCEDURE PushAs (v: MSIR.Value;  z: M3CG.IType) =
  VAR t := MSIR.ValueType (v);
  BEGIN
    Push (v);
    IF IsInt (t) AND StackZ (t) # z THEN cg.loophole (StackZ (t), z) END;
  END PushAs;

(* The memory type for loading or storing a value of type t.  Integers load
   signed, so the stack holds them sign-extended. *)
PROCEDURE MType (t: MSIR.T): M3CG.MType =
  BEGIN
    IF IsFloat (t) THEN RETURN RType (t) END;
    IF IsPtr (t) THEN RETURN Addr END;
    CASE IntBits (t) OF
    | 1 => RETURN M3CG.Type.Word8;
    | 8 => RETURN M3CG.Type.Int8;
    | 16 => RETURN M3CG.Type.Int16;
    | 32 => RETURN M3CG.Type.Int32;
    ELSE
      (* An odd width (the i24 of BITS 24 FOR ...), as a parameter, a
         result or a temporary: the next width up.  Not 64 bits for one
         of 32 or fewer, which on a 32-bit target is wider than the stack
         type it is computed at (M3x86 asserts that it is not). *)
      IF IntBits (t) < 32 THEN RETURN M3CG.Type.Int32 END;
      RETURN Int64;
    END;
  END MType;

(* The type a procedure's parameter or result is declared with.  An
   unsigned one is declared unsigned, as the CG walk declares it (Word8
   for CHAR or [0..255]): M3C gives C that type, and the C compiler
   extends the value as the target's convention says, by its sign (a C
   function taking an unsigned char trusts its caller to have
   zero-extended it on x86-64, Apple arm64 and s390x).  The stack still
   holds the value sign-extended: a parameter is loaded at MType, and a
   call's result is made canonical (Canon). *)
PROCEDURE SigType (t: MSIR.T): M3CG.Type =
  BEGIN
    IF t = NIL OR MSIR.Kind (t) = TypeKind.Void THEN
      RETURN M3CG.Type.Void
    END;
    IF IsAgg (t) THEN RETURN Addr END;
    CASE MSIR.Kind (t) OF
    | TypeKind.W8  => RETURN M3CG.Type.Word8;
    | TypeKind.W16 => RETURN M3CG.Type.Word16;
    | TypeKind.W32 => RETURN M3CG.Type.Word32;
    ELSE RETURN MType (t);
    END;
  END SigType;

(* The declared result type.  Only a C function (an <*EXTERNAL*>
   procedure) has an aggregate result: MSIR gives any other procedure's a
   hidden Result parameter (MSIR.ParamMode).  M3CG returns it through a
   hidden "_return" address parameter, and the procedure returns nothing;
   M3C makes it the C function's own result (ResultParam). *)
PROCEDURE RetType (t: MSIR.T): M3CG.Type =
  BEGIN
    IF t # NIL AND IsAgg (t) THEN RETURN M3CG.Type.Void END;
    RETURN SigType (t);
  END RetType;

PROCEDURE HasAggResult (p: MSIR.Proc): BOOLEAN =
  VAR t := MSIR.ProcResultType (p);
  BEGIN
    RETURN t # NIL AND IsAgg (t);
  END HasAggResult;

(* Whether a C function's aggregate result is M3CG's Struct, as the CG
   walk's ProcType.CGResult makes it where the calling convention leaves
   structures to the back end (standard_structs FALSE: the integrated x86
   back end).  The caller still passes the hidden result parameter, but
   the back end knows the call returns a record, of which type
   (ResultTypeid), and applies C's rules to it: M3x86 returns a record of
   1, 2, 4 or 8 bytes in registers and stores it through the pointer
   (#1664).  Elsewhere the result is Void, the front end's hidden
   parameter is the whole convention, and M3C makes it the C function's
   own result (ResultParam). *)
PROCEDURE StructResult (p: MSIR.Proc): BOOLEAN =
  BEGIN
    RETURN HasAggResult (p)
       AND NOT Conv (MSIR.ProcGetCallingConvention (p)).standard_structs;
  END StructResult;

(* The result type a C function is imported and called with. *)
PROCEDURE ProcRetType (p: MSIR.Proc): M3CG.Type =
  BEGIN
    IF StructResult (p) THEN RETURN M3CG.Type.Struct END;
    RETURN RetType (MSIR.ProcResultType (p));
  END ProcRetType;

(* The type UID of a C function's aggregate result, if it is declared (as
   the hidden result parameter's referent, ResultParam); 0 otherwise. *)
PROCEDURE ResultTypeid (p: MSIR.Proc): INTEGER =
  VAR ti := InfoOf (MSIR.ProcResultDbg (p));  a: INTEGER;
  BEGIN
    IF ti = NIL OR NOT ti.ok THEN RETURN 0 END;
    RETURN TypeidFor (ti.d, Size (MSIR.ProcResultType (p), a));
  END ResultTypeid;

(* Whether a C function's hidden result parameter is declared first,
   before its formals, as CG's DeclareFormals; ResultBeforeArgs says when
   a call passes it first.  A Modula-3 procedure's is MSIR's Result
   parameter, always first. *)
PROCEDURE ResultFirst (): BOOLEAN =
  BEGIN
    RETURN Target.DefaultCall.results_on_left;
  END ResultFirst;

(* The size and alignment a parameter of type t is declared with. *)
PROCEDURE ParamSize (t: MSIR.T;  VAR a: INTEGER): INTEGER =
  BEGIN
    IF IsAgg (t) THEN a := Target.Address.bytes;  RETURN a END;
    RETURN Size (t, a);
  END ParamSize;





(*----------------------------------------------------------- C symbols *)

(* "tc_obj_-123" -> "tc_obj_m123": an LLVM symbol made a C identifier. *)
PROCEDURE MinusToM (n: TEXT): TEXT =
  VAR i := Text.FindChar (n, '-');
  BEGIN
    WHILE i >= 0 DO
      n := Text.Sub (n, 0, i) & "m" & Text.Sub (n, i + 1);
      i := Text.FindChar (n, '-', i + 1);
    END;
    RETURN n;
  END MinusToM;

PROCEDURE DotsToUnderscore (n: TEXT): TEXT =
  VAR result := "";  start, dot: INTEGER;
  BEGIN
    start := 0;
    LOOP
      dot := Text.FindChar (n, '.', start);
      IF dot < 0 THEN RETURN result & Text.Sub (n, start) END;
      result := result & Text.Sub (n, start, dot - start) & "__";
      start := dot + 1;
    END;
  END DotsToUnderscore;

(* The linker name of p. *)
PROCEDURE CSymbol (p: MSIR.Proc): TEXT =
  BEGIN
    RETURN MSIRLayout.ProcSymbol (mod, p);
  END CSymbol;

PROCEDURE ID (t: TEXT): M3ID.T =
  BEGIN
    RETURN M3ID.Add (t);
  END ID;

(*------------------------------------------------------------- checking *)

CONST
  Supported = SET OF Op {
    Op.Alloca, Op.Load, Op.Store, Op.GcStore, Op.GcDirty,
    Op.GcLoadBlock,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAddOvf, Op.ISubOvf, Op.IMulOvf,
    Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows,
    Op.NilCheck, Op.SubscriptCheck, Op.RangeCheck,  (* kept: KeepCheck *)
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR,
    Op.Select,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound, Op.Typecase, Op.Case,
    Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetSymDifference,
    Op.SetMember, Op.SetSingleton, Op.SetRange,
    Op.ICmp, Op.FCmp,
    Op.Br, Op.CondBr, Op.Ret, Op.Unreachable,
    Op.UnwindTo, Op.RetThroughEnvelope, Op.EndFinally, Op.HandlerActivation,
    Op.Call, Op.CallIndirect,
    Op.Convert, Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc,
    Op.ZExt, Op.SExt, Op.INarrow,
    Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.OpenArraySize, Op.OpenArrayElemAddr, Op.AllocaDyn,
    Op.AtomicFence, Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW,
    Op.AtomicCmpXchg };

PROCEDURE CheckSigType (w: Why;  what: TEXT;  t: MSIR.T) =
  BEGIN
    IF t = NIL OR MSIR.Kind (t) = TypeKind.Void THEN RETURN END;
    IF NOT IsValue (t) THEN
      Fail (w, what & " " & KindText[MSIR.Kind (t)]);
    END;
  END CheckSigType;

PROCEDURE CheckProcSig (w: Why;  p: MSIR.Proc) =
  BEGIN
    CheckSigType (w, "result", MSIR.ProcResultType (p));
    FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
      CheckSigType (w, "param", MSIR.ValueType (MSIR.ProcParam (p, k)));
    END;
  END CheckProcSig;

PROCEDURE CheckValue (w: Why;  v: MSIR.Value) =
  VAR name: TEXT;
  BEGIN
    IF v = NIL THEN RETURN END;
    name := MSIR.ValueName (v);
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt, ValueKind.ConstFloat, ValueKind.ConstNil,
      ValueKind.Param, ValueKind.BlockParam =>
    | ValueKind.ConstProc => CheckProcSig (w, MSIR.GetConstProc (v));
    | ValueKind.StructFieldRef, ValueKind.InsnResult =>
        IF MSIR.ValueDefInsn (v) = NIL AND name # NIL
           AND HasPrefix (name, "@") THEN
          VAR r: REFANY;
          BEGIN
            IF NOT lay.syms.get (Text.Sub (name, 1), r) THEN
              Fail (w, "symbol " & name);
            END;
          END;
        END;
    | ValueKind.GlobalRef =>
        VAR r: REFANY;  key := name;
        BEGIN
          IF key # NIL AND HasPrefix (key, "@") THEN key := Text.Sub (key, 1) END;
          IF FindGlobal (key) = NIL OR NOT lay.syms.get (key, r) THEN
            Fail (w, "global " & name);
          END;
        END;
    | ValueKind.ConstTextLit =>
    | ValueKind.ConstStruct, ValueKind.ConstAggArray =>
        IF NOT IsInitConst (v) THEN Fail (w, "constant aggregate") END;
    END;
    IF NOT IsValue (MSIR.ValueType (v)) THEN
      Fail (w, "value " & KindText[MSIR.Kind (MSIR.ValueType (v))]);
    END;
  END CheckValue;

PROCEDURE CheckInsn (w: Why;  i: MSIR.Insn) =
  VAR op := MSIR.InsnOp (i);  res := MSIR.InsnResult (i);  a: INTEGER;
      t: MSIR.T;
  BEGIN
    IF NOT op IN Supported THEN
      Fail (w, "op " & MSIRPrinter.OpText (op));
      RETURN;
    END;
    IF res # NIL AND op # Op.Alloca THEN
      t := MSIR.ValueType (res);
      IF NOT IsScalar (t) AND NOT (IsAgg (t) AND IsValue (t) AND op IN SET OF Op {
               Op.Load, Op.Call, Op.CallIndirect, Op.Select,
               Op.SetUnion, Op.SetIntersect, Op.SetDifference,
               Op.SetSymDifference, Op.SetSingleton, Op.SetRange }) THEN
        Fail (w, MSIRPrinter.OpText (op) & " result "
                   & KindText[MSIR.Kind (t)]);
      END;
    END;
    FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
      VAR v := MSIR.InsnOperand (i, k);
      BEGIN
        CheckValue (w, v);
        (* constant aggregates only as a value to store *)
        IF v # NIL AND IsAgg (MSIR.ValueType (v))
           AND MSIR.GetValueKind (v) IN SET OF ValueKind {
                 ValueKind.ConstNil, ValueKind.ConstStruct,
                 ValueKind.ConstAggArray }
           AND NOT (op = Op.Store AND k = 0) THEN
          Fail (w, "constant aggregate operand of " & MSIRPrinter.OpText (op));
        END;
      END;
    END;
    CASE op OF
    | Op.Br, Op.CondBr, Op.UnwindTo =>
        FOR k := 0 TO ORD (op = Op.CondBr) DO
          FOR j := 0 TO MSIR.InsnBrArgCount (i, k) - 1 DO
            CheckValue (w, MSIR.InsnBrArg (i, k, j));
          END;
        END;
    | Op.ICmp =>
        IF IsWideSet (MSIR.ValueType (MSIR.InsnOperand (i, 0)))
           AND NOT MSIR.InsnCmpPred (i) IN SET OF MSIR.CmpPred {
                     MSIR.CmpPred.Eq, MSIR.CmpPred.Ne } THEN
          Fail (w, "ordered icmp on a multi-word set");
        END;
    | Op.Alloca =>
        IF Size (MSIR.InsnTargetType (i), a) < 0 THEN
          Fail (w, "alloca of unsized type");
        END;
    | Op.Call =>
        IF MemOp (MSIR.InsnCallee (i)) = Mem.Zero THEN
          VAR c := MSIR.InsnOperand (i, 1);
          BEGIN
            IF NOT IsZeroConst (c) THEN
              Fail (w, "memset with a non-zero fill");
            END;
            c := MSIR.InsnOperand (i, 2);
            IF MSIR.GetValueKind (c) # ValueKind.ConstInt THEN
              Fail (w, "memset of a non-constant size");
            END;
          END;
        ELSIF MemOp (MSIR.InsnCallee (i)) = Mem.None THEN
          CheckProcSig (w, MSIR.InsnCallee (i));
        END;
    | Op.CallIndirect => CheckSigType (w, "result", MSIR.InsnTargetType (i));
    | Op.ArrayElemAddr =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        IF IsPtr (t) THEN t := MSIR.EltType (t) END;
        IF t = NIL OR MSIR.Kind (t) # TypeKind.FixedArray
           OR Size (MSIR.FixedArrayElt (t), a) < 0 THEN
          Fail (w, "array.elem_addr on unsized array");
        END;
    | Op.IRotL, Op.IRotR =>
        VAR rt := MSIR.ValueType (res);
        BEGIN
          IF IntBits (rt) # StackBits (rt) THEN Fail (w, "narrow rotate") END;
        END;
    | Op.FCmp =>
        IF NOT MSIR.InsnFCmpPred (i) IN SET OF MSIR.FCmpPred {
                 MSIR.FCmpPred.OEq, MSIR.FCmpPred.OLt, MSIR.FCmpPred.OLe,
                 MSIR.FCmpPred.OGt, MSIR.FCmpPred.OGe, MSIR.FCmpPred.UNe } THEN
          Fail (w, "fcmp predicate");
        END;
    | Op.Convert =>
        VAR s := MSIR.ValueType (MSIR.InsnOperand (i, 0));
            d := MSIR.InsnTargetType (i);
        BEGIN
          IF d = NIL THEN d := MSIR.ValueType (res) END;
          (* A float <-> integer or float <-> pointer convert is a bitcast,
             the integer or address resized (truncated or zero-extended) to
             the float's width, as in MSIRToLLVM.  M3CG's loophole
             reinterprets only between a float and an integer of its size
             (Reel/Int32, LReel/Int64), so the float must be 32 or 64 bits:
             not EXTENDED where it is 128 (AMD64_LINUX). *)
          IF IsFloat (s) # IsFloat (d) THEN
            VAR f := s;
            BEGIN
              IF IsFloat (d) THEN f := d END;
              IF NOT FloatBits (f) IN SET OF [0..128] {32, 64} THEN
                IF IsPtr (s) OR IsPtr (d)
                  THEN Fail (w, "convert between float and pointer: float of "
                                  & Fmt.Int (FloatBits (f)) & " bits");
                  ELSE Fail (w, "convert between float and integer: float of "
                                  & Fmt.Int (FloatBits (f)) & " bits");
                END;
              END;
            END;
          END;
        END;
    ELSE
    END;
  END CheckInsn;

(* Scopes are lowered to CG's ex_stack scheme, or to its ex_frame scheme on
   a target without a stack walker. *)
PROCEDURE CheckScopes (w: Why;  m: MSIR.Module;  p: MSIR.Proc) =
  VAR s: MSIR.Scope;  h: MSIR.Handler;  b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    FOR k := 0 TO MSIR.ProcScopeCount (p) - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Except THEN
        FOR j := 0 TO MSIR.ScopeHandlerCount (s) - 1 DO
          h := MSIR.ScopeHandler (s, j);
          IF MSIR.BlockParamCount (h.entry) = 1
             AND NOT MSIR.ExcDescArgByRef (h.exc)
             AND IsFloat (MSIR.ValueType (MSIR.BlockParamValue (h.entry, 0)))
             AND NOT FloatBits (MSIR.ValueType (MSIR.BlockParamValue (h.entry, 0)))
                       IN SET OF [0..128] {32, 64} THEN
            Fail (w, "exception argument: float of "
                       & Fmt.Int (FloatBits (MSIR.ValueType (
                                    MSIR.BlockParamValue (h.entry, 0))))
                       & " bits by value");
          END;
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.UnwindTo AND MSIR.InsnBrArgCount (i, 0) > 0
           AND FirstFinally (MSIR.BlockScope (b), MSIR.InsnBrTarget (i, 0),
                             FALSE) # NIL THEN
          Fail (w, "unwind_to with arguments through FINALLY");
        END;
      END;
    END;
  END CheckScopes;

PROCEDURE Lowerable (m: MSIR.Module;  why: Wr.T := NIL): BOOLEAN =
  VAR w := NEW (Why, wr := why, mod := MSIR.ModuleName (m));
      p: MSIR.Proc;  b: MSIR.Block;  v: MSIR.Value;
  BEGIN
    (* Every runtime procedure the module needs bound; checked before
       Expand, which removes the runtime ops Hooks looks for. *)
    VAR u := MSIRRuntime.Unbound (m);
    BEGIN
      IF u # NIL THEN Fail (w, "runtime hook not bound: " & u);  RETURN FALSE END;
    END;
    MSIRRuntime.Expand (m, KeepCheck);  (* D31-D36: the runtime ops become code *)
    Setup (m);
    IF MSIR.ModuleIncomplete (m) # NIL THEN
      Fail (w, "incomplete: " & MSIR.ModuleIncomplete (m));
    END;
    FOR i := 0 TO MSIR.ModuleConstArrayCount (m) - 1 DO
      VAR ca := MSIR.ModuleConstArray (m, i);  a: INTEGER;
      BEGIN
        IF Size (MSIR.ConstArrayEltType (ca), a) < 0 THEN
          Fail (w, "constant array of unsized type");
        END;
        FOR j := 0 TO MSIR.ConstArrayEltCount (ca) - 1 DO
          IF NOT IsInitConst (MSIR.ConstArrayElt (ca, j)) THEN
            Fail (w, "constant array element");
          END;
        END;
      END;
    END;
    FOR i := 0 TO MSIR.ModuleTypeDescCount (m) - 1 DO
      VAR d := MSIR.ModuleTypeDesc (m, i);  r: REFANY;
      BEGIN
        IF MSIR.TypeDescKind (d) = TK_Obj
           AND MethodMode (d) = LinkMode.Inits THEN
          FOR j := 0 TO MSIR.TypeDescMethodInitCount (d) - 1 DO
            IF NOT MSIR.TypeDescMethodInitBaseKnown (d, j)
               AND NOT lay.syms.get ("tl_obj_" & Fmt.Int (
                         MSIR.TypeDescMethodInitDeclUID (d, j)), r) THEN
              Fail (w, "method of unlinked type");
            END;
          END;
        END;
      END;
    END;
    FOR i := 0 TO MSIR.ModuleGlobalCount (m) - 1 DO
      VAR g := MSIR.ModuleGlobal (m, i);
      BEGIN
        IF NOT MSIR.GlobalIsExternal (g) THEN
          IF MSIR.GlobalByteOffset (g) < 0 AND NOT IsBacking (g)
             AND NOT IsStandalone (g) THEN
            Fail (w, "standalone global " & MSIR.GlobalName (g));
          END;
        ELSE
          (* External globals are <*EXTERNAL*> C variables (D28); an
             interface variable is reached through the import chain. *)
          VAR a: INTEGER;
          BEGIN
            IF Size (MSIR.GlobalType (g), a) < 0 THEN
              Fail (w, "external global of unsized type " & MSIR.GlobalName (g));
            END;
          END;
        END;
      END;
    END;
    FOR i := 0 TO MSIR.ModuleGlobalInitCount (m) - 1 DO
      v := MSIR.ModuleGlobalInitValue (m, i);
      IF NOT IsInitConst (v) THEN Fail (w, "global initializer") END;
    END;
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      IF MSIR.ProcBlockCount (p) > 0 THEN
        IF MSIR.ProcScopeCount (p) > 1 THEN CheckScopes (w, m, p) END;
        CheckProcSig (w, p);
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
            CheckValue (w, MSIR.BlockParamValue (b, k));
          END;
          FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
            CheckInsn (w, MSIR.BlockInsn (b, ii));
          END;
        END;
      END;
    END;
    IF w.ok AND w.wr # NIL THEN
      TRY
        Wr.PutText (w.wr, "msir-cg: " & w.mod & " lowered\n");
      EXCEPT Wr.Failure, Thread.Alerted =>
      END;
    END;
    RETURN w.ok;
  END Lowerable;

(*---------------------------------------------------------------- layout *)

(* MSIRLayout lays the unit's data out; the Emitter emits each item's
   init_* calls when its segment is generated. *)

VAR
  lay      : MSIRLayout.T;
  segVar   : REF ARRAY OF M3CG.Var;   (* per Seg.index *)
  linkProcs: REF ARRAY OF M3CG.Proc;  (* per TypecellItem.index *)

PROCEDURE Setup (m: MSIR.Module) =
  BEGIN
    mod := m;
    modName := MSIR.ModuleName (m);
    isIface := MSIR.ModuleIsInterface (m);
    exFrame := NOT Target.Has_stack_walker;
    allocaProc := NIL;  setjmpProc := NIL;  jmpbufSize := NIL;
    lay := MSIRLayout.New (m, exFrame);
    segVar := NEW (REF ARRAY OF M3CG.Var, lay.segs.size ());
    linkProcs := NEW (REF ARRAY OF M3CG.Proc, lay.typecells);
  END Setup;

PROCEDURE SegVar (s: Seg): M3CG.Var =
  BEGIN
    RETURN segVar[s.index];
  END SegVar;

PROCEDURE SetSegVar (s: Seg;  v: M3CG.Var) =
  BEGIN
    segVar[s.index] := v;
  END SetSegVar;

(* An <*EXTERNAL*> variable's M3CG type: its memory type if it is a
   scalar, else a struct. *)
PROCEDURE BackingType (bs: Backing): M3CG.Type =
  VAR t := MSIR.GlobalType (bs.global);
  BEGIN
    IF IsScalar (t) AND NOT IsAgg (t) THEN RETURN MType (t) END;
    RETURN M3CG.Type.Struct;
  END BackingType;

PROCEDURE FindGlobal (name: TEXT): MSIR.Global =
  VAR g: MSIR.Global;
  BEGIN
    FOR i := 0 TO MSIR.ModuleGlobalCount (mod) - 1 DO
      g := MSIR.ModuleGlobal (mod, i);
      IF Text.Equal (MSIR.GlobalName (g), name) THEN RETURN g END;
    END;
    RETURN NIL;
  END FindGlobal;

TYPE
  Emitter = MSIRLayout.Visitor OBJECT OVERRIDES
    chars := EmitChars;  bytes := EmitBytes;  procInfo := EmitProcInfo;
    moduleInfo := EmitModuleInfo;  globals := EmitGlobalInits;
    space := EmitNothing;  imports := EmitImports;  typecell := EmitTypecell;
    brand := EmitBrand;  methods := EmitMethods;  typeLink := EmitTypeLink;
    revs := EmitRevs;  exc := EmitExc;  textMethods := EmitTextMethods;
    textLit := EmitTextLit;  constArray := EmitConstArray;
    typecase := EmitTypecase;  handles := EmitHandles;
  END;

VAR emitter := NEW (Emitter);

(*----- emission *)

PROCEDURE GenSeg (s: Seg) =
  BEGIN
    cg.bind_segment (SegVar (s), RoundUp (MAX (s.size, 1), 16), 16,
                     M3CG.Type.Struct, FALSE, TRUE);
    cg.begin_init (SegVar (s));
    FOR i := 0 TO s.items.size () - 1 DO
      MSIRLayout.Visit (s.items.get (i), emitter);
    END;
    cg.end_init (SegVar (s));
  END GenSeg;

PROCEDURE InitInt (off, v: INTEGER;  t: M3CG.Type) =
  VAR i: Target.Int;
  BEGIN
    EVAL TInt.FromInt (v, i);
    InitIntT (off, i, t);
  END InitInt;

(* Initialise the integer of memory type t at off to v, sign-extended from
   t's width if t is a signed type narrower than 64 bits (a uid, or a set
   word, given as an unsigned value). *)
PROCEDURE InitIntT (off: INTEGER;  READONLY v: Target.Int;  t: M3CG.Type) =
  VAR i := v;
  BEGIN
    IF TInt.EQ (i, TInt.Zero) THEN RETURN END;
    FitIntT (i, t);
    cg.init_int (off, i, t);
  END InitIntT;

PROCEDURE InitPtr (off: INTEGER;  s: Seg;  target: INTEGER) =
  BEGIN
    IF target >= 0 THEN cg.init_var (off, SegVar (s), target) END;
  END InitPtr;

PROCEDURE EmitChars (<*UNUSED*> v: MSIRLayout.Visitor;  it: CharsItem) =
  VAR printable := TRUE;  c: CHAR;
  BEGIN
    FOR i := 0 TO Text.Length (it.chars) - 1 DO
      c := Text.GetChar (it.chars, i);
      IF c < ' ' OR c > '~' THEN printable := FALSE END;
    END;
    IF printable THEN
      cg.init_chars (it.off, it.chars);
    ELSE
      FOR i := 0 TO Text.Length (it.chars) - 1 DO
        InitInt (it.off + i, ORD (Text.GetChar (it.chars, i)), M3CG.Type.Word8);
      END;
    END;
  END EmitChars;

PROCEDURE EmitBytes (<*UNUSED*> v: MSIRLayout.Visitor;  it: BytesItem) =
  BEGIN
    FOR k := 0 TO LAST (it.b^) DO
      InitInt (it.off + k, it.b[k], M3CG.Type.Word8);
    END;
  END EmitBytes;

PROCEDURE EmitProcInfo (<*UNUSED*> v: MSIRLayout.Visitor;  it: ProcInfoItem) =
  VAR off := it.off;
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (mod) - 1 DO
      VAR p := MSIR.ModuleProc (mod, i);
      BEGIN
        IF MSIR.ProcBlockCount (p) > 0 THEN
          cg.init_proc (off + B (M3RT.PI_proc), InfoProc (p));
          InitPtr (off + B (M3RT.PI_name), lay.cseg, it.names[i]);
          INC (off, B (M3RT.PI_SIZE));
        END;
      END;
    END;
  END EmitProcInfo;

(* The procedure a ProcInfo entry names: the binder for the unit's body. *)
PROCEDURE InfoProc (p: MSIR.Proc): M3CG.Proc =
  BEGIN
    IF p = BodyProc () THEN RETURN binder END;
    RETURN ProcFor (p);
  END InfoProc;

PROCEDURE EmitModuleInfo (<*UNUSED*> v: MSIRLayout.Visitor;  it: ModuleInfoItem) =
  BEGIN
    InitPtr (it.off + B (M3RT.MI_file), lay.cseg, lay.fileOff);
    InitPtr (it.off + B (M3RT.MI_type_cells), lay.dseg, lay.firstTC);
    InitPtr (it.off + B (M3RT.MI_type_cell_ptrs), lay.dseg, lay.lastTL);
    InitPtr (it.off + B (M3RT.MI_full_rev), lay.dseg, lay.fullRevOff);
    InitPtr (it.off + B (M3RT.MI_part_rev), lay.dseg, lay.partRevOff);
    InitPtr (it.off + B (M3RT.MI_proc_info), lay.cseg, lay.procInfoOff);
    InitPtr (it.off + B (M3RT.MI_var_map), lay.cseg, lay.gcMapOff);
    InitPtr (it.off + B (M3RT.MI_gc_map), lay.cseg, lay.gcMapOff);
    IF MSIR.ModuleImportBinderCount (mod) > 0 THEN
      VAR r: REFANY;
      BEGIN
        EVAL lay.syms.get (modName & "_M3_imp.0", r);
        InitPtr (it.off + B (M3RT.MI_imports), lay.dseg, NARROW (r, Loc).off);
      END;
    END;
    cg.init_proc (it.off + B (M3RT.MI_binder), binder);
    InitInt (it.off + B (M3RT.MI_gc_flags), MSIR.ModuleGcFlags (mod), Int);
  END EmitModuleInfo;

TYPE GInit = RECORD off: INTEGER;  v: MSIR.Value END;

(* Initial values of user globals, in offset order. *)
(* Zero-filled space: a standalone private global the code initializes
   itself (e.g. Formal's constdope_N, a constant open array's dope). *)
PROCEDURE EmitNothing (<*UNUSED*> v: MSIRLayout.Visitor;  <*UNUSED*> it: SpaceItem) =
  BEGIN
  END EmitNothing;

PROCEDURE EmitGlobalInits (<*UNUSED*> v: MSIRLayout.Visitor;  <*UNUSED*> it: GlobalsItem) =
  VAR nInits := MSIR.ModuleGlobalInitCount (mod);
      inits := NEW (REF ARRAY OF GInit, nInits);  tmp: GInit;
  BEGIN
    FOR i := 0 TO nInits - 1 DO
      inits[i].off := MSIR.ModuleGlobalInitOffset (mod, i);
      inits[i].v := MSIR.ModuleGlobalInitValue (mod, i);
    END;
    FOR i := 1 TO nInits - 1 DO
      tmp := inits[i];
      VAR j := i;
      BEGIN
        WHILE j > 0 AND inits[j-1].off > tmp.off DO
          inits[j] := inits[j-1];  DEC (j);
        END;
        inits[j] := tmp;
      END;
    END;
    FOR i := 0 TO nInits - 1 DO
      InitConst (inits[i].off, inits[i].v, MSIR.ValueType (inits[i].v));
    END;
  END EmitGlobalInits;

(* Initialise the bytes at off in the segment being generated to the
   constant v of type t. *)
PROCEDURE InitConst (off: INTEGER;  v: MSIR.Value;  t: MSIR.T) =
  VAR f: Target.Float;  r: REFANY;  name := MSIR.ValueName (v);
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt =>
        IF IsWideSet (t) THEN
          FOR k := 0 TO SetBytes (t) DIV Target.Integer.bytes - 1 DO
            InitIntT (off + k * Target.Integer.bytes,
                      MSIRLayout.WideWord (MSIR.GetTIntVal (v), k), Int);
          END;
        ELSIF IsPtr (t) THEN
          (* an address constant other than NIL: its bits, as a word (as
             the front end's CG walk gave them to init_int; M3C has no
             literal of type Addr) *)
          InitIntT (off, MSIR.GetTIntVal (v), Int);
        ELSIF IsOddInt (t) THEN
          (* no memory type: its bytes, as LoadOddInt reads them *)
          VAR n := OddIntBytes (t);  b: Target.Int;
          BEGIN
            FOR k := 0 TO n - 1 DO
              EVAL TWord.Extract (MSIR.GetTIntVal (v), MSIRLayout.OddIntShift (k, n), 8, b);
              InitIntT (off + k, b, M3CG.Type.Word8);
            END;
          END;
        ELSE
          InitIntT (off, MSIRLayout.Canon (MSIR.GetTIntVal (v), IntBits (t)), MType (t));
        END;
    | ValueKind.ConstFloat =>
        MSIR.GetFloatVal (v, f);
        cg.init_float (off, f);
    | ValueKind.ConstNil =>
    | ValueKind.ConstProc =>
        cg.init_proc (off, ProcFor (MSIR.GetConstProc (v)));
    | ValueKind.ConstTextLit =>
        EVAL lay.syms.get ("textlit_" & Fmt.Int (MSIR.GetTextLitUID (v)), r);
        InitPtr (off, NARROW (r, Loc).s, NARROW (r, Loc).off + Target.Address.bytes);
    | ValueKind.ConstStruct =>
        (* A record laid out as bits is declared as bytes; its image, where
           it has pointers, is a struct of byte runs and pointers
           (RecordExpr.TryPackedRecordConst).  Take the layout from the
           value. *)
        IF MSIR.Kind (t) # MSIR.TypeKind.Struct THEN
          t := MSIR.ValueType (v);
        END;
        FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
          VAR fld := MSIR.StructField (t, i);
          BEGIN
            InitConst (off + FieldOffset (t, i), MSIR.GetConstStructField (v, i),
                       fld.type);
          END;
        END;
    | ValueKind.ConstAggArray =>
        (* A wide SET constant is a word array whose slot type is IWide;
           take the array shape from the value itself. *)
        IF MSIR.Kind (t) # MSIR.TypeKind.FixedArray
           OR (MSIR.Kind (MSIR.ValueType (v)) = MSIR.TypeKind.FixedArray
               AND MSIR.Kind (MSIR.FixedArrayElt (MSIR.ValueType (v)))
                     = MSIR.TypeKind.Struct) THEN
          (* ... as is an array of such images, declared as bytes *)
          t := MSIR.ValueType (v);
        END;
        VAR elt := MSIR.FixedArrayElt (t);  a: INTEGER;
            sz := Size (elt, a);
        BEGIN
          FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
            InitConst (off + i * sz, MSIR.GetConstStructField (v, i), elt);
          END;
        END;
    | ValueKind.StructFieldRef =>
        EVAL lay.syms.get (Text.Sub (name, 1), r);
        InitPtr (off, NARROW (r, Loc).s,
                 NARROW (r, Loc).off + MSIR.GetStructFieldOffset (v));
    ELSE
      IF name # NIL AND HasPrefix (name, "@")
         AND lay.syms.get (Text.Sub (name, 1), r) THEN
        InitPtr (off, NARROW (r, Loc).s, NARROW (r, Loc).off);
      END;
    END;
  END InitConst;

(* TRUE if InitConst can lay out v. *)
PROCEDURE IsInitConst (v: MSIR.Value): BOOLEAN =
  VAR r: REFANY;  name := MSIR.ValueName (v);
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt, ValueKind.ConstFloat, ValueKind.ConstNil,
      ValueKind.ConstProc, ValueKind.ConstTextLit => RETURN TRUE;
    | ValueKind.ConstStruct, ValueKind.ConstAggArray =>
        FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
          IF NOT IsInitConst (MSIR.GetConstStructField (v, i)) THEN
            RETURN FALSE;
          END;
        END;
        RETURN TRUE;
    ELSE
      RETURN name # NIL AND HasPrefix (name, "@")
             AND lay.syms.get (Text.Sub (name, 1), r);
    END;
  END IsInitConst;

PROCEDURE EmitImports (<*UNUSED*> v: MSIRLayout.Visitor;  it: ImportsItem) =
  VAR off := it.off;  n := MSIR.ModuleImportBinderCount (mod);
  BEGIN
    FOR k := 0 TO n - 1 DO
      cg.init_proc (off + B (M3RT.II_binder),
                    ImportBinder (MSIR.ModuleImportBinder (mod, k)));
      IF k < n - 1 THEN
        InitPtr (off + B (M3RT.II_next), lay.dseg, off + B (M3RT.II_SIZE));
      END;
      INC (off, B (M3RT.II_SIZE));
    END;
  END EmitImports;

PROCEDURE EmitTypecell (<*UNUSED*> v: MSIRLayout.Visitor;  it: TypecellItem) =
  VAR d := it.d;  o := it.off;  ipName := MSIR.TypeDescInitProcName (d);
  BEGIN
    InitInt (o + B (M3RT.TC_selfID), MSIR.TypeDescUID (d), Int);
    FOR i := 0 TO 7 DO
      InitInt (o + B (M3RT.TC_fp) + i, MSIR.TypeDescFPByte (d, i),
               M3CG.Type.Word8);
    END;
    InitInt (o + B (M3RT.TC_traced), ORD (MSIR.TypeDescTraced (d)),
             M3CG.Type.Word8);
    InitInt (o + B (M3RT.TC_kind), MSIR.TypeDescKind (d), M3CG.Type.Word8);
    InitInt (o + B (M3RT.TC_dataAlignment), MSIR.TypeDescAlign (d),
             M3CG.Type.Word8);
    InitInt (o + B (M3RT.TC_dataSize), MSIR.TypeDescSize (d), Int);
    InitPtr (o + B (M3RT.TC_type_map), lay.cseg, it.typeMap);
    InitPtr (o + B (M3RT.TC_gc_map), lay.cseg, it.gcMap);
    InitPtr (o + B (M3RT.TC_type_desc), lay.cseg, it.desc);
    IF ipName # NIL THEN
      cg.init_proc (o + B (M3RT.TC_initProc), ProcByName (ipName));
    END;
    InitPtr (o + B (M3RT.TC_brand), lay.cseg, it.brand);
    InitPtr (o + B (M3RT.TC_name), lay.cseg, it.name);
    InitPtr (o + B (M3RT.TC_next), lay.dseg, it.next);
    CASE MSIR.TypeDescKind (d) OF
    | TK_Obj =>
        InitInt (o + B (M3RT.OTC_parentID), MSIR.TypeDescParentUID (d), Int);
        IF linkProcs[it.index] # NIL THEN
          cg.init_proc (o + B (M3RT.OTC_linkProc), linkProcs[it.index]);
        END;
        InitInt (o + B (M3RT.OTC_methodSize), MSIR.TypeDescMethodBytes (d), Int);
        InitPtr (o + B (M3RT.OTC_defaultMethods), lay.cseg, it.methods);
    | TK_Array =>
        InitInt (o + B (M3RT.ATC_nDimensions), MSIR.TypeDescNDimensions (d), Int);
        InitInt (o + B (M3RT.ATC_elementSize), MSIR.TypeDescElementSize (d), Int);
    ELSE
    END;
  END EmitTypecell;

(* The RT0 brand record, as Brand.Compile lays it out: an INTEGER count of
   the characters' bytes, then the characters and a NUL character. *)
PROCEDURE EmitBrand (<*UNUSED*> v: MSIRLayout.Visitor;  it: BrandItem) =
  VAR cb: INTEGER;  chars := MSIR.TypeDescBrand (it.d, cb);
  BEGIN
    InitInt (it.off, NUMBER (chars^), Int);
    FOR i := 0 TO LAST (chars^) DO
      InitInt (it.off + Target.Integer.bytes + i, chars[i], M3CG.Type.Word8);
    END;
  END EmitBrand;

PROCEDURE EmitMethods (<*UNUSED*> v: MSIRLayout.Visitor;  it: MethodsItem) =
  BEGIN
    FOR j := 0 TO MSIR.TypeDescMethodCount (it.d) - 1 DO
      cg.init_proc (it.off + j * Target.Address.bytes,
                    ProcByName (MSIR.TypeDescMethod (it.d, j)));
    END;
  END EmitMethods;

PROCEDURE EmitTypecase (<*UNUSED*> v: MSIRLayout.Visitor;  it: TypecaseItem) =
  VAR ptr := Target.Address.bytes;
  BEGIN
    FOR k := 0 TO MSIR.InsnTypecaseClauseCount (it.insn) - 1 DO
      VAR uid := MSIR.InsnTypecaseClause (it.insn, k).uid;
      BEGIN
        IF uid # 0 THEN InitInt (it.off + k * 2 * ptr + ptr, uid, Int) END;
      END;
    END;
  END EmitTypecase;

PROCEDURE EmitHandles (<*UNUSED*> v: MSIRLayout.Visitor;  it: HandlesItem) =
  BEGIN
    FOR k := 0 TO LAST (it.uids^) DO
      InitInt (it.off + k * Target.Integer.bytes, it.uids[k], Int);
    END;
  END EmitHandles;




PROCEDURE EmitTypeLink (<*UNUSED*> v: MSIRLayout.Visitor;  it: TypeLinkItem) =
  BEGIN
    InitPtr (it.off, lay.dseg, it.prev);
    InitInt (it.off + Target.Address.bytes, MSIR.TypeLinkUID (it.tl), Int);
  END EmitTypeLink;


PROCEDURE EmitRevs (<*UNUSED*> v: MSIRLayout.Visitor;  it: RevItem) =
  VAR off := it.off;
  BEGIN
    FOR i := 0 TO MSIR.ModuleRevelationCount (mod) - 1 DO
      VAR r := MSIR.ModuleRevelation (mod, i);
      BEGIN
        IF MSIR.RevelationIsPartial (r) = it.partial THEN
          InitInt (off + B (M3RT.RV_lhs_id), MSIR.RevelationLhsUID (r), Int);
          InitInt (off + B (M3RT.RV_rhs_id), MSIR.RevelationRhsUID (r), Int);
          INC (off, B (M3RT.RV_SIZE));
        END;
      END;
    END;
  END EmitRevs;

PROCEDURE EmitExc (<*UNUSED*> v: MSIRLayout.Visitor;  it: ExcItem) =
  BEGIN
    InitInt (it.off + B (M3RT.ED_uid), MSIR.ExcDescUID (it.d), Int);
    InitPtr (it.off + B (M3RT.ED_name), lay.cseg, it.name);
    InitInt (it.off + B (M3RT.ED_implicit), ORD (MSIR.ExcDescImplicit (it.d)), Int);
  END EmitExc;

PROCEDURE EmitTextMethods (<*UNUSED*> v: MSIRLayout.Visitor;  it: TextMethodsItem) =
  BEGIN
    FOR i := 0 TO 4 DO
      cg.init_proc (it.off + i * Target.Address.bytes,
                    ProcFor (MSIR.ModuleRtHook(mod, VAL(ORD(MSIR.RtHook.TextLitInfo) + i, MSIR.RtHook))));
    END;
  END EmitTextMethods;

CONST TEXT_typecode = M3RT.TEXT_typecode;

PROCEDURE EmitTextLit (v: MSIRLayout.Visitor;  it: TextLitItem) =
  VAR ptr := Target.Address.bytes;
      chars := MSIR.ModuleTextLitChars (mod, it.uid);
      cnt := MSIR.ModuleTextLitCnt (mod, it.uid);
  BEGIN
    InitInt (it.off, Word.Shift (TEXT_typecode,
                                 M3RT.RH_shift (M3RT.RH_typecode_offset,
                                                M3RT.RH_typecode_size)), Int);
    InitPtr (it.off + ptr, lay.cseg, it.methods);
    InitInt (it.off + 2 * ptr, cnt, Int);
    EmitChars (v, NEW (CharsItem, off := it.off + 3 * ptr, chars := chars));
  END EmitTextLit;

PROCEDURE EmitConstArray (<*UNUSED*> v: MSIRLayout.Visitor;  it: ConstArrayItem) =
  VAR ca := it.ca;  t := MSIR.ConstArrayEltType (ca);  a: INTEGER;
      sz := Size (t, a);
  BEGIN
    FOR j := 0 TO MSIR.ConstArrayEltCount (ca) - 1 DO
      InitConst (it.off + j * sz, MSIR.ConstArrayElt (ca, j), t);
    END;
  END EmitConstArray;

(*------------------------------------------------------------ link procs *)


(* Generate the link procedures of the unit's object typecells.  Each
   stores method procedures into the vtable RTLinker allocated:
   PROCEDURE (tp: ADDRESS (* the typecell *)). *)
PROCEDURE GenLinkProcs () =
  VAR ptr := Target.Address.bytes;
  BEGIN
    FOR i := 0 TO lay.dseg.items.size () - 1 DO
      TYPECASE lay.dseg.items.get (i) OF
      | TypecellItem (it) =>
          VAR d := it.d;  mode := LinkMode.None;  q: M3CG.Proc;  tp: M3CG.Var;
          BEGIN
            IF MSIR.TypeDescKind (d) = TK_Obj THEN mode := MethodMode (d) END;
            IF mode IN SET OF LinkMode {LinkMode.Inits, LinkMode.Slots} THEN
              (* Qualified by the unit, as the CG walk's <unit>_M3_t<uid>_LINK
                 is: M3C gives a non-exported procedure external linkage,
                 and two units may each build one for the same type. *)
              q := cg.declare_procedure (
                     ID (modName & "_" & MinusToM (MSIR.TypeDescName (d))
                         & "_linkproc"), 1,
                     M3CG.Type.Void, 0, Target.DefaultCall, FALSE, NIL);
              tp := cg.declare_param (ID ("tp"), ptr, ptr, Addr, 0, FALSE,
                                      FALSE, M3CG.Always);
              linkProcs[it.index] := q;
              StartLine (1);
              cg.begin_procedure (q);
              CASE mode OF
              | LinkMode.Inits =>
                  FOR j := 0 TO MSIR.TypeDescMethodInitCount (d) - 1 DO
                    VAR mname := MSIR.TypeDescMethodInitProc (d, j);
                        off := MSIR.TypeDescMethodInitOff (d, j);
                        r: REFANY;
                    BEGIN
                      IF mname # NIL THEN
                        PushMethods (tp);
                        IF MSIR.TypeDescMethodInitBaseKnown (d, j) THEN
                          cg.add_offset (MSIR.TypeDescMethodInitBase (d, j) + off);
                        ELSE
                          (* + the declaring type's OTC_methodOffset *)
                          EVAL lay.syms.get ("tl_obj_" & Fmt.Int (
                                 MSIR.TypeDescMethodInitDeclUID (d, j)), r);
                          cg.load_address (SegVar (NARROW (r, Loc).s), NARROW (r, Loc).off);
                          cg.load_indirect (0, Addr, Addr);
                          cg.load_indirect (B (M3RT.OTC_methodOffset), Int, Int);
                          cg.index_address (Int, 1);
                          cg.add_offset (off);
                        END;
                        cg.load_procedure (ProcByName (mname));
                        cg.store_indirect (0, Addr, Addr);
                      END;
                    END;
                  END;
              | LinkMode.Slots =>
                  FOR j := 0 TO MSIR.TypeDescMethodCount (d) - 1 DO
                    VAR mname := MSIR.TypeDescMethod (d, j);
                    BEGIN
                      IF mname # NIL THEN
                        PushMethods (tp);
                        cg.add_offset (j * ptr);
                        cg.load_procedure (ProcByName (mname));
                        cg.store_indirect (0, Addr, Addr);
                      END;
                    END;
                  END;
              ELSE
              END;
              cg.exit_proc (M3CG.Type.Void);
              cg.end_procedure (q);
            END;
          END;
      ELSE
      END;
    END;
  END GenLinkProcs;

(* Push tp.defaultMethods, the vtable. *)
PROCEDURE PushMethods (tp: M3CG.Var) =
  BEGIN
    cg.load (tp, 0, Addr, Addr);
    cg.load_indirect (B (M3RT.OTC_defaultMethods), Addr, Addr);
  END PushMethods;

(* The procedure with linker name sym: the unit's own, or imported as
   PROCEDURE () if not already known. *)
PROCEDURE ProcByName (sym: TEXT): M3CG.Proc =
  VAR r: REFANY;  q: M3CG.Proc;
  BEGIN
    IF procs.get (sym, r) THEN RETURN NARROW (r, ProcRef).p END;
    q := cg.import_procedure (ID (sym), 0, M3CG.Type.Void, Target.DefaultCall);
    EVAL procs.put (sym, NEW (ProcRef, p := q));
    RETURN q;
  END ProcByName;

(*------------------------------------------------------------ procedures *)

PROCEDURE ProcFor (p: MSIR.Proc): M3CG.Proc =
  VAR r: REFANY;  sym := CSymbol (p);
  BEGIN
    IF procs.get (sym, r) THEN RETURN NARROW (r, ProcRef).p END;
    RETURN ImportProc (sym, p);
  END ProcFor;

PROCEDURE ImportProc (sym: TEXT;  p: MSIR.Proc): M3CG.Proc =
  VAR n := MSIR.ProcParamCount (p);  q: M3CG.Proc;  name := sym;
  BEGIN
    (* The C library's memcmp, which m3front uses to compare blocks, is
       called as M3C's m3_memcmp: M3C's preamble declares it with C's
       types, where a prototype from M3CG's (ADDRESS, INTEGER) conflicts
       with the builtin memcmp. *)
    IF Text.Equal (sym, "memcmp") AND MSIR.ProcBlockCount (p) = 0 THEN
      name := "m3_memcmp";
    END;
    (* a Struct result carries its type, as the CG walk's Declarer gives
       it (ProcType.CGResult # Void) *)
    VAR uid := 0;  tn := M3ID.NoID;
    BEGIN
      IF StructResult (p) THEN
        uid := ResultTypeid (p);
        IF uid # 0 THEN tn := TypenameOf (MSIR.ProcResultDbg (p)) END;
      END;
      q := cg.import_procedure (ID (name), n + ORD (HasAggResult (p)),
                                ProcRetType (p),
                                Conv (MSIR.ProcGetCallingConvention (p)),
                                uid, tn, external := MSIR.ProcIsExternal (p));
    END;
    EVAL DeclareParams (p);
    EVAL procs.put (sym, NEW (ProcRef, p := q));
    RETURN q;
  END ImportProc;

(* Declare p's parameters, including a C function's hidden result
   parameter; return the formals' Vars, and the result parameter's in the
   last element. *)
PROCEDURE DeclareParams (p: MSIR.Proc): REF ARRAY OF M3CG.Var =
  VAR n := MSIR.ProcParamCount (p);  t: MSIR.T;  a: INTEGER;
      pv := NEW (REF ARRAY OF M3CG.Var, n + 1);
      ptr := Target.Address.bytes;
  BEGIN
    IF HasAggResult (p) AND ResultFirst () THEN pv[n] := ResultParam (p) END;
    FOR k := 0 TO n - 1 DO
      t := MSIR.ValueType (MSIR.ProcParam (p, k));
      VAR sz := ParamSize (t, a);
      BEGIN
        IF ExternalStruct (p, k) # 0 THEN
          (* a C function's record VALUE parameter: the record itself *)
          sz := Size (t, a);
          pv[k] := cg.declare_param (ID (ParamName (p, k)), sz, a,
                                     M3CG.Type.Struct, ExternalStruct (p, k),
                                     FALSE, FALSE, M3CG.Maybe);
        ELSE
        VAR d := ParamDbg (p, k);  uid := 0;  tn := M3ID.NoID;
        BEGIN
          (* A scalar's type only: an aggregate is passed by address, or
             as a word. *)
          IF IsScalarDbg (d) THEN uid := TypeidFor (d, sz) END;
          IF uid # 0 THEN tn := TypenameOf (d) END;
          IF d = NIL AND sz = Target.Address.bytes THEN
            uid := RefPtrFor (MSIR.ParamDbgType (p, k));
          END;
          (* a formal with a slot may become that slot (SpillOf); a Copied
             one's parameter is its actual's address, and the copy the
             callee makes carries the formal's name, as M3C names the CG
             walk's *)
          VAR name := ParamName (p, k);
          BEGIN
            IF MSIR.ProcParamMode (p, k) = MSIR.ParamMode.Copied THEN
              name := "_param_struct_pointer_" & name;
            END;
            pv[k] := cg.declare_param (ID (name), sz, a, SigType (t),
                                       uid, d # NIL, FALSE, M3CG.Maybe, tn);
          END;
        END;
        END;
      END;
    END;
    IF HasAggResult (p) AND NOT ResultFirst () THEN pv[n] := ResultParam (p) END;
    RETURN pv;
  END DeclareParams;

(* A C function's hidden result parameter: m3front's "_return", of the
   indirect type to its record, from which M3C makes the record the C
   function's own result (#1218); "_result" if its type is unknown. *)
PROCEDURE ResultParam (p: MSIR.Proc): M3CG.Var =
  VAR ptr := Target.Address.bytes;
  BEGIN
    <* ASSERT MSIR.ProcIsExternal (p) *>
    IF ResultTypeid (p) # 0 THEN
      RETURN cg.declare_param (ID ("_return"), ptr, ptr, Addr,
                               IndirectTo (InfoOf (MSIR.ProcResultDbg (p))),
                               FALSE, FALSE, M3CG.Maybe);
    END;
    RETURN cg.declare_param (ID ("_result"), ptr, ptr, Addr, 0, FALSE,
                             FALSE, M3CG.Maybe);
  END ResultParam;

(* The type UID of an <*EXTERNAL*> procedure's k'th parameter, if it is a
   record passed by value, as C passes it (#1539); 0 otherwise. *)
PROCEDURE ExternalStruct (p: MSIR.Proc;  k: INTEGER): INTEGER =
  VAR t: MSIR.T;  a: INTEGER;
  BEGIN
    IF NOT MSIR.ProcIsExternal (p) OR MSIR.ParamDbgType (p, k) = NIL
      OR MSIR.ProcParamMode (p, k) # MSIR.ParamMode.ByValue THEN
      RETURN 0;
    END;
    t := MSIR.ValueType (MSIR.ProcParam (p, k));
    (* only a record: C has no array or set values (#1655), so m3front
       makes those Copied *)
    IF NOT MSIR.IsRecord (t) THEN RETURN 0 END;
    RETURN TypeidFor (MSIR.ParamDbgType (p, k), Size (t, a));
  END ExternalStruct;

(* A binder: PROCEDURE (mode: INTEGER): ADDRESS. *)
PROCEDURE ImportBinder (sym: TEXT): M3CG.Proc =
  VAR r: REFANY;  q: M3CG.Proc;
  BEGIN
    IF procs.get (sym, r) THEN RETURN NARROW (r, ProcRef).p END;
    q := cg.import_procedure (ID (sym), 1, Addr, Target.DefaultCall);
    EVAL cg.declare_param (ID ("mode"), Target.Integer.bytes,
                           Target.Integer.bytes, Int, 0, FALSE, FALSE,
                           M3CG.Maybe);
    EVAL procs.put (sym, NEW (ProcRef, p := q));
    RETURN q;
  END ImportBinder;

PROCEDURE ParamName (p: MSIR.Proc;  k: INTEGER): TEXT =
  VAR n := MSIR.ProcParamName (p, k);
  BEGIN
    IF n = NIL OR Text.Equal (n, "") THEN RETURN "p" & Fmt.Int (k) END;
    IF HasPrefix (n, "a.") OR HasPrefix (n, "c.") THEN
      n := Text.Sub (n, 2);  (* MSIR's "a.x", and a capture's "c.x" *)
    END;
    IF Text.FindChar (n, '.') >= 0 THEN n := "_" & DotsToUnderscore (n) END;
    RETURN n;
  END ParamName;

(* The body procedure of the unit, if the unit has one. *)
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

(*------------------------------------------------------------- the unit *)

PROCEDURE Lower (m: MSIR.Module;  c: M3CG.T;  loadMap := FALSE) =
  VAR p: MSIR.Proc;  binderName: TEXT;  modeVar: M3CG.Var;
  BEGIN
    Int := Target.Integer.cg_type;  Wrd := Target.Word.cg_type;
    MSIRRuntime.Expand (m, KeepCheck);  (* D31-D36; idempotent after Lowerable *)
    IF NOT Target.Has_stack_walker AND NOT RTParams.IsPresent ("nomsircleanup") THEN
      MSIROutline.ForFrames (m);
    END;
    Setup (m);
    cg := c;  (* M3CG.T's methods are revealed by M3CG_Ops *)
    procs := NEW (TextRefTbl.Default).init ();
    paramVars := NEW (TextRefTbl.Default).init ();
    generated := NEW (TextRefTbl.Default).init ();
    curLine := -1;
    noTrees := RTParams.IsPresent ("nomsirtrees");
    noRuns := RTParams.IsPresent ("nomsirruns");
    noDead := RTParams.IsPresent ("nomsirdead");
    noCalls := RTParams.IsPresent ("nomsircalltrees");
    noFree := RTParams.IsPresent ("nomsirfreetemps");
    noTypes := RTParams.IsPresent ("nomsirtypes");
    debugDecls := NOT (Target.BackendMode IN Target.BackendCSet);
    noChecks := RTParams.IsPresent ("nomsirchecks");
    tinfos := NIL;  refPtrs := NIL;  opaques := NIL;
    trace := RTParams.IsPresent ("msircgtrace");
    stats := RTParams.IsPresent ("msircgstats");
    IF stats AND statTbl = NIL THEN statTbl := NEW (TextRefTbl.Default).init () END;

    cg.begin_unit (0);
    cg.widechar_size (Target.WideCharSize ());
    cg.set_source_file (MSIRLayout.SourceFile (mod));
    IF debugDecls THEN
      (* the interfaces the unit exports: the gcc back end lists them in
         the unit's stabs *)
      FOR k := 0 TO MSIR.ModuleExportCount (m) - 1 DO
        cg.export_unit (ID (MSIR.ModuleExport (m, k)));
      END;
    END;
    SetSegVar (lay.cseg, cg.declare_segment (M3ID.NoID, -1, TRUE));
    IF isIface
      THEN SetSegVar (lay.dseg, cg.declare_segment (ID ("I_" & modName), -1, FALSE));
      ELSE SetSegVar (lay.dseg, cg.declare_segment (ID ("M_" & modName), -1, FALSE));
    END;
    IF NOT noTypes THEN DeclareTypes (m) END;  (* B52 *)
    IF exFrame THEN
      FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
        FOR k := 1 TO MSIR.ProcScopeCount (MSIR.ModuleProc (m, pi)) - 1 DO
          IF HasPad (MSIR.ProcScopeAt (MSIR.ModuleProc (m, pi), k)) THEN
            DeclareFrameImports ();
          END;
        END;
      END;
    END;
    IF UsesAllocaDyn (m) THEN DeclareAllocaImport () END;
    FOR k := 0 TO lay.backing.size () - 1 DO
      WITH bs = NARROW (lay.backing.get (k), Backing) DO
        IF bs.external THEN
          SetSegVar (bs.seg, cg.import_global (ID (bs.name), bs.seg.size, bs.align,
                                          BackingType (bs), 0));
        ELSE
          SetSegVar (bs.seg, cg.declare_global (ID (bs.name), bs.seg.size, bs.align,
                                           M3CG.Type.Struct, 0, FALSE, FALSE));
        END;
      END;
    END;

    (* The unit's binder. *)
    IF isIface THEN binderName := modName & "_I3"
    ELSE binderName := modName & "_M3"
    END;
    binder := cg.declare_procedure (ID (binderName), 1, Addr, 0,
                                    Target.DefaultCall, TRUE, NIL);
    modeVar := cg.declare_param (ID ("mode"), Target.Integer.bytes,
                                 Target.Integer.bytes, Int, 0, FALSE, FALSE,
                                 M3CG.Always);
    EVAL procs.put (binderName, NEW (ProcRef, p := binder));

    (* The unit's own procedures, then everything they call, so each
       import carries its real signature. *)
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      IF MSIR.ProcBlockCount (p) > 0 THEN DeclareProc (p) END;
    END;
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      ImportCallees (MSIR.ModuleProc (m, i));
    END;
    FOR k := 0 TO MSIR.ModuleImportBinderCount (m) - 1 DO
      EVAL ImportBinder (MSIR.ModuleImportBinder (m, k));
    END;

    GenBinder (modeVar);
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      IF MSIR.ProcBlockCount (p) > 0 AND NOT Generated (p) THEN GenProc (p) END;
    END;
    GenLinkProcs ();

    (* The runtime procedures, as the CG walk's RunTyme names them: the
       integrated back end's checks and abort call ReportFault (B60). *)
    FOR h := FIRST (MSIR.RtHook) TO LAST (MSIR.RtHook) DO
      VAR q := MSIR.ModuleRtHook (m, h);
      BEGIN
        IF q # NIL THEN
          cg.set_runtime_proc (ID (MSIRRuntime.HookNameOf (h)), ProcFor (q));
        END;
      END;
    END;

    DeclareGlobalRecords ();
    GenSeg (lay.cseg);
    GenSeg (lay.dseg);
    IF stats THEN DumpStats () END;
    IF loadMap THEN  (* where the CG walk put it *)
      cg.comment ("load map", Wr.EOL, SegMap (lay.dseg, FALSE), SegMap (lay.cseg, TRUE));
    END;
    cg.end_unit ();
    cg := NIL;
    mod := NIL;
  END Lower;

(* The load map of segment s, in the CG walk's form: a heading, then a
   line for each thing in it, in order, with its byte offset, size and
   alignment, and last the segment's total.  The data segment's user
   globals are at the front end's offsets (Variable.AllocGlobalVarSpace);
   Setup lays out the rest after them. *)
PROCEDURE SegMap (s: Seg;  isConst: BOOLEAN): TEXT =
  CONST Heading = ARRAY BOOLEAN OF TEXT
          {" global data allocation for ", " global constants for "};
        Prefix = ARRAY BOOLEAN OF TEXT {"M_", "I_"};
  VAR wr := TextWr.New ();  ptr := Target.Address.bytes;
  PROCEDURE Line (off, size, align: INTEGER;  tag: TEXT) =
    <*FATAL Wr.Failure, Thread.Alerted*>
    BEGIN
      Wr.PutText (wr, Fmt.Pad (Fmt.Int (off), 6) & Fmt.Pad (Fmt.Int (size), 6)
                      & Fmt.Pad (Fmt.Int (align), 3) & "  ");
      IF tag # NIL THEN Wr.PutText (wr, tag) END;
      Wr.PutText (wr, Wr.EOL);
    END Line;
  <*FATAL Wr.Failure, Thread.Alerted*>
  BEGIN
    Wr.PutText (wr, Wr.EOL & Wr.EOL & Heading[isConst]
                    & Prefix[isIface] & modName & Wr.EOL);
    FOR i := 0 TO s.items.size () - 1 DO
      VAR it: Item := s.items.get (i);
      BEGIN
        TYPECASE it OF
        | GlobalsItem =>  MapGlobals (it.off, it.off + it.size, Line);
        | ImportsItem =>
            FOR k := 0 TO MSIR.ModuleImportBinderCount (mod) - 1 DO
              Line (it.off + k * B (M3RT.II_SIZE), B (M3RT.II_SIZE), ptr,
                    "import " & MSIR.ModuleImportBinder (mod, k));
            END;
        ELSE Line (it.off, it.size, it.align, it.tag);
        END;
      END;
    END;
    Line (RoundUp (s.size, ptr), 0, ptr, "*TOTAL*");
    RETURN TextWr.ToText (wr);
  END SegMap;

(* The load map's lines for the module's global struct, [lo..hi), by
   offset: its user globals, and the slots outside them that it initializes
   (a structured constant's address, a large global's).  Space that none of
   them covers, other than the padding that aligns the next one, is what the
   front end reserved there for something Setup lays out on its own. *)
PROCEDURE MapGlobals (lo, hi: INTEGER;
                      line: PROCEDURE (off, size, align: INTEGER;  tag: TEXT)) =
  CONST Reserved = "*reserved by the front end*";
  TYPE E = RECORD off, size, align: INTEGER;  tag: TEXT END;
  VAR n := 0;  a, sz: INTEGER;  next := lo;
      es := NEW (REF ARRAY OF E, MSIR.ModuleGlobalCount (mod)
                                   + MSIR.ModuleGlobalInitCount (mod));
  PROCEDURE Add (READONLY e: E) =
    VAR j := n;
    BEGIN
      WHILE j > 0 AND es[j-1].off > e.off DO es[j] := es[j-1];  DEC (j) END;
      es[j] := e;  INC (n);
    END Add;
  PROCEDURE Covered (off: INTEGER): BOOLEAN =
    BEGIN
      FOR k := 0 TO n - 1 DO
        IF es[k].off <= off AND off < es[k].off + es[k].size THEN RETURN TRUE END;
      END;
      RETURN FALSE;
    END Covered;
  BEGIN
    FOR i := 0 TO MSIR.ModuleGlobalCount (mod) - 1 DO
      VAR g := MSIR.ModuleGlobal (mod, i);
      BEGIN
        IF NOT MSIR.GlobalIsExternal (g) AND MSIR.GlobalByteOffset (g) >= 0 THEN
          sz := Size (MSIR.GlobalType (g), a);
          IF MSIR.GlobalIsTraced (g) THEN  (* a reference *)
            sz := Target.Address.bytes;  a := Target.Address.bytes;
          END;
          Add (E {MSIR.GlobalByteOffset (g), MAX (sz, 0), MAX (a, 1),
                  MSIR.GlobalName (g)});
        END;
      END;
    END;
    FOR i := 0 TO MSIR.ModuleGlobalInitCount (mod) - 1 DO
      VAR off := MSIR.ModuleGlobalInitOffset (mod, i);
          v := MSIR.ModuleGlobalInitValue (mod, i);
      BEGIN
        IF NOT Covered (off) THEN
          sz := Size (MSIR.ValueType (v), a);
          Add (E {off, MAX (sz, 0), MAX (a, 1), "*init* " & MSIR.ValueName (v)});
        END;
      END;
    END;
    FOR k := 0 TO n - 1 DO
      IF es[k].off > RoundUp (next, es[k].align) THEN
        line (next, es[k].off - next, 1, Reserved);
      END;
      line (es[k].off, es[k].size, es[k].align, es[k].tag);
      next := MAX (next, es[k].off + es[k].size);
    END;
    IF hi > next THEN line (next, hi - next, 1, Reserved) END;
  END MapGlobals;

PROCEDURE ImportCallees (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  v: MSIR.Value;
  BEGIN
    IF MSIR.ProcMayReraise (p) THEN
      EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.ResumeRaiseEx));
    END;
    IF NOT exFrame AND MSIR.ProcChecksRaises (p) THEN
      EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.CheckRaises));
      EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.ResumeRaiseEx));
    END;
    IF exFrame
       AND (MSIR.ProcScopeCount (p) > 1 OR MSIR.ProcChecksRaises (p)) THEN
      EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PushEFrame));
      EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PopEFrame));
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.Call AND MemOp (MSIR.InsnCallee (i)) = Mem.None THEN
          EVAL ProcFor (MSIR.InsnCallee (i));
        END;
        IF MSIR.InsnOp (i) = Op.Typecase THEN
          EVAL ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.ScanTypecase));
        END;
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          v := MSIR.InsnOperand (i, k);
          IF v # NIL AND MSIR.GetValueKind (v) = ValueKind.ConstProc THEN
            EVAL ProcFor (MSIR.GetConstProc (v));
          END;
        END;
      END;
    END;
  END ImportCallees;

(* The unit may list a procedure twice (a hook both compiled here and
   looked up again); generate it once. *)
VAR generated: TextRefTbl.T;

PROCEDURE Generated (p: MSIR.Proc): BOOLEAN =
  VAR r: REFANY;
  BEGIN
    IF generated.get (CSymbol (p), r) THEN RETURN TRUE END;
    EVAL generated.put (CSymbol (p), p);
    RETURN FALSE;
  END Generated;

PROCEDURE DeclareProc (p: MSIR.Proc) =
  VAR n := MSIR.ProcParamCount (p);  q: M3CG.Proc;
      sym := CSymbol (p);  r: REFANY;
  BEGIN
    IF procs.get (sym, r) THEN RETURN END;
    (* no C function: no hidden "_return" (RetType) *)
    q := cg.declare_procedure (ID (sym), n, SigType (MSIR.ProcResultType (p)),
                               0, Conv (MSIR.ProcGetCallingConvention (p)),
                               TRUE, NIL);
    EVAL procs.put (sym, NEW (ProcRef, p := q));
    EVAL paramVars.put (sym, DeclareParams (p));
  END DeclareProc;

VAR paramVars: TextRefTbl.T;
    curProc: MSIR.Proc;   (* the procedure being generated *)

(* The binder calls the module body, which the CG walk compiles into the
   binder itself.  Its code is at the body's END, where the body returns,
   so that stepping out of the body does not stop at line 1. *)
PROCEDURE GenBinder (modeVar: M3CG.Var) =
  VAR done: M3CG.Label;  body := BodyProc ();  q: M3CG.Proc;
  BEGIN
    StartLine (ReturnLine (body));
    cg.begin_procedure (binder);
    IF body # NIL THEN
      done := cg.next_label ();
      cg.load (modeVar, 0, Int, Int);
      IfZero (Int, done, M3CG.Maybe);
      q := ProcFor (body);
      cg.start_call_direct (q, 0, M3CG.Type.Void);
      cg.call_direct (q, M3CG.Type.Void);
      cg.set_label (done);
    END;
    cg.load_address (SegVar (lay.dseg), 0);
    cg.exit_proc (Addr);
    cg.end_procedure (binder);
  END GenBinder;

(* The line of p's last return, or 1 if p is NIL or has none with a line. *)
PROCEDURE ReturnLine (p: MSIR.Proc): INTEGER =
  VAR b: MSIR.Block;  i: MSIR.Insn;  line := 1;
  BEGIN
    IF p = NIL THEN RETURN line END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        IF MSIR.InsnOp (i) = Op.Ret THEN
          line := MAX (line, MSIR.InsnSrcLine (i));
        END;
      END;
    END;
    RETURN line;
  END ReturnLine;

(*--------------------------------------------------------------- values *)

(* Slot reuse.  The memory that holds SSA values is shared by
   MSIRToM3CG itself, not left to the back end: M3C ignores free_temp and
   gives every declare_temp a C local of its own, so a procedure's frame
   at -O0 grew with every value it spilled (cm3's recursive
   Builder.GetLibraries.Recurse overflowed Windows' 1 MB main stack).

   A slot belongs to a pool, one per kind of slot: a scalar's by its
   ZType, an aggregate's by its size and alignment; slots of different
   pools are never shared, so a slot keeps one C type.  Slots are
   procedure-wide locals (declare_local), declared when a pool first runs
   short.  Only block-local values (PlanFrees) share them: such a value is
   written and read only while its block's code is generated, which is
   straight-line code generated once, so its lifetime is the interval from
   the instruction that defines it to the one that reads it last (in the
   order of generation), and the slot goes back to its pool once that
   instruction is generated (FreeTemps).  Intervals of one block are
   disjoint from those of every other, so taking the first free slot at
   each definition is an optimal colouring of them: a pool has as many
   slots as the most of its values live at once in any one block.  A
   scratch slot that only one instruction's code uses (PushWideConst, an
   aggregate Def's source, an overflow check) is taken and given back
   within that instruction.

   Safety.  A value read in another block, a block parameter, an alloca
   (whose address may escape), and the EH frames, selectors and saved
   result keep locals of their own.  No block-local value is live where
   control can leave its block's straight-line code, so none is live into
   a handler or FINALLY code, or across the second return of a setjmp
   (ex_frame), and sharing changes nothing #1638 asked of the locals that
   are; M3C still makes every local of a procedure that calls setjmp
   volatile.  A slot given back holds the dead value until it is reused;
   the collector scans frames conservatively, so a stale reference only
   keeps its referent (as a dead local always has), and a live one is
   never overwritten, since a slot is not handed out while its value is
   live.  When the slot goes back, nothing generated from the value is
   left on the M3CG stack (PlanFrees), so no back end reads it after
   another value is stored into it. *)

TYPE
  Pool = REF RECORD
    size, align: INTEGER;
    z    : M3CG.Type;       (* a ZType, or Struct for an aggregate *)
    inMem: BOOLEAN;
    free : VarList := NIL;  (* slots holding no live value *)
    next : Pool := NIL;     (* the procedure's next aggregate pool *)
  END;
  VarList = REF RECORD v: M3CG.Var;  next: VarList END;
  Held = REF RECORD pool: Pool;  v: M3CG.Var END;  (* an instruction's scratch *)

VAR
  scalarPools: ARRAY M3CG.ZType OF Pool;  (* per procedure *)
  aggPools   : Pool := NIL;               (* per procedure *)
  slotsOut   := 0;    (* slots taken and not given back, per procedure *)

PROCEDURE ResetPools () =
  BEGIN
    FOR z := FIRST (scalarPools) TO LAST (scalarPools) DO scalarPools[z] := NIL END;
    aggPools := NIL;  slotsOut := 0;
  END ResetPools;

PROCEDURE ScalarBytes (z: M3CG.ZType): INTEGER =
  BEGIN
    IF z = M3CG.Type.XReel THEN RETURN 16 END;
    RETURN TargetMap.CG_Bytes[z];
  END ScalarBytes;

PROCEDURE ScalarPool (z: M3CG.ZType): Pool =
  VAR sz := ScalarBytes (z);
  BEGIN
    IF scalarPools[z] = NIL THEN
      scalarPools[z] := NEW (Pool, size := sz, align := sz, z := z,
                             inMem := FALSE);
    END;
    RETURN scalarPools[z];
  END ScalarPool;

PROCEDURE AggPool (t: MSIR.T): Pool =
  VAR a: INTEGER;  sz := Size (t, a);  p := aggPools;
  BEGIN
    sz := RoundUp (MAX (sz, 1), a);
    WHILE p # NIL DO
      IF p.size = sz AND p.align = a THEN RETURN p END;
      p := p.next;
    END;
    aggPools := NEW (Pool, size := sz, align := a, z := M3CG.Type.Struct,
                     inMem := TRUE, next := aggPools);
    RETURN aggPools;
  END AggPool;

(* A free slot of p's, declared if it has none. *)
PROCEDURE Take (p: Pool): M3CG.Var =
  VAR v: M3CG.Var;
  BEGIN
    INC (slotsOut);
    IF p.free # NIL THEN
      v := p.free.v;  p.free := p.free.next;
      RETURN v;
    END;
    RETURN cg.declare_local (M3ID.NoID, p.size, p.align, p.z, 0, p.inMem,
                             FALSE, M3CG.Maybe);
  END Take;

(* v, one of p's slots, holds no live value any more. *)
PROCEDURE Give (p: Pool;  v: M3CG.Var) =
  BEGIN
    <* ASSERT slotsOut > 0 *>
    DEC (slotsOut);
    p.free := NEW (VarList, v := v, next := p.free);
  END Give;

(* A scratch slot for the instruction being generated, given back after
   it (FreeTemps). *)
PROCEDURE Scratch (p: Pool): M3CG.Var =
  VAR v := Take (p);
  BEGIN
    insnTemps.addhi (NEW (Held, pool := p, v := v));
    RETURN v;
  END Scratch;

(* A scalar's local of its own. *)
PROCEDURE TempFor (t: MSIR.T): M3CG.Var =
  VAR z := ZType (t);  sz := ScalarBytes (z);
  BEGIN
    RETURN cg.declare_local (M3ID.NoID, sz, sz, z, 0, FALSE, FALSE,
                             M3CG.Maybe);
  END TempFor;

(* The ValLoc of an SSA value defined in the current procedure, creating
   its temporary on first use: a shared slot if the value is block-local,
   otherwise a local of its own. *)
PROCEDURE Loc0 (v: MSIR.Value): ValLoc =
  VAR r: REFANY;  l: ValLoc;  name := MSIR.ValueName (v);
  BEGIN
    IF vals.get (name, r) THEN RETURN r END;
    <* ASSERT NOT IsDeferred (v) *>  (* no local: reached only by Push (B59) *)
    l := NEW (ValLoc, kind := ValKind.Temp, t := MSIR.ValueType (v));
    IF IsAgg (l.t) THEN l.kind := ValKind.AddrOf END;
    IF blockTemp # NIL AND blockTemp.get (name, r) THEN
      IF IsAgg (l.t) THEN l.pool := AggPool (l.t)
      ELSE l.pool := ScalarPool (ZType (l.t))
      END;
      l.var := Take (l.pool);
    ELSIF IsAgg (l.t) THEN
      l.var := AggTemp (l.t);
    ELSE
      l.var := TempFor (l.t);
    END;
    IF stats THEN CountTemp (v, IsAgg (l.t)) END;
    EVAL vals.put (name, l);
    RETURN l;
  END Loc0;

(* An aggregate's local of its own, in memory. *)
PROCEDURE AggTemp (t: MSIR.T): M3CG.Var =
  VAR a: INTEGER;  sz := Size (t, a);
  BEGIN
    RETURN cg.declare_local (M3ID.NoID, RoundUp (MAX (sz, 1), a), a,
                             M3CG.Type.Struct, 0, TRUE, FALSE, M3CG.Maybe);
  END AggTemp;

(* Copy an aggregate of type t: s1 is the destination, s0 the source. *)
PROCEDURE CopyAgg (t: MSIR.T) =
  VAR a: INTEGER;  sz := Size (t, a);
  BEGIN
    IF a >= 8 AND sz MOD 8 = 0 THEN cg.copy (sz DIV 8, Int64, FALSE)
    ELSIF a >= 4 AND sz MOD 4 = 0 THEN cg.copy (sz DIV 4, M3CG.Type.Int32, FALSE)
    ELSE cg.copy (sz, M3CG.Type.Word8, FALSE)
    END;
  END CopyAgg;

(* Store the constant aggregate v at the address on the stack. *)
PROCEDURE StoreConstAgg (v: MSIR.Value;  t: MSIR.T;  addr: MSIR.Value) =
  VAR a: INTEGER;  sz := Size (t, a);
  BEGIN
    Push (addr);
    cg.zero (sz, M3CG.Type.Word8);
    IF MSIR.GetValueKind (v) # ValueKind.ConstNil THEN
      StoreConstAt (addr, 0, v, t);
    END;
  END StoreConstAgg;

PROCEDURE StoreConstAt (addr: MSIR.Value;  off: INTEGER;  v: MSIR.Value;
                        t: MSIR.T) =
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstNil =>
    | ValueKind.ConstStruct =>
        (* A record laid out as bits is declared as bytes; its image, where
           it has pointers, is a struct of byte runs and pointers
           (RecordExpr.TryPackedRecordConst).  Take the layout from the
           value. *)
        IF MSIR.Kind (t) # MSIR.TypeKind.Struct THEN
          t := MSIR.ValueType (v);
        END;
        FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
          VAR fld := MSIR.StructField (t, i);
          BEGIN
            StoreConstAt (addr, off + FieldOffset (t, i),
                          MSIR.GetConstStructField (v, i), fld.type);
          END;
        END;
    | ValueKind.ConstAggArray =>
        (* A wide SET constant is a word array whose slot type is IWide;
           take the array shape from the value itself. *)
        IF MSIR.Kind (t) # MSIR.TypeKind.FixedArray
           OR (MSIR.Kind (MSIR.ValueType (v)) = MSIR.TypeKind.FixedArray
               AND MSIR.Kind (MSIR.FixedArrayElt (MSIR.ValueType (v)))
                     = MSIR.TypeKind.Struct) THEN
          (* ... as is an array of such images, declared as bytes *)
          t := MSIR.ValueType (v);
        END;
        VAR elt := MSIR.FixedArrayElt (t);  a: INTEGER;
            sz := Size (elt, a);
        BEGIN
          FOR i := 0 TO MSIR.GetConstStructFieldCount (v) - 1 DO
            StoreConstAt (addr, off + i * sz, MSIR.GetConstStructField (v, i), elt);
          END;
        END;
    ELSE
      IF IsZeroConst (v) THEN
        RETURN;  (* already zeroed *)
      END;
      IF IsOddInt (t) THEN
        (* no memory type: its bytes, as StoreOddInt writes them *)
        VAR n := OddIntBytes (t);
        BEGIN
          FOR k := 0 TO n - 1 DO
            Push (addr);
            IF off # 0 THEN cg.add_offset (off) END;
            Push (v);
            IF MSIRLayout.OddIntShift (k, n) # 0 THEN
              PushInt (MSIRLayout.OddIntShift (k, n));
              cg.shift_right (StackW (t));
            END;
            cg.store_indirect (k, StackZ (t), M3CG.Type.Word8);
          END;
        END;
        RETURN;
      END;
      Push (addr);
      IF off # 0 THEN cg.add_offset (off) END;
      Push (v);
      cg.store_indirect (0, ZType (t), MType (t));
    END;
  END StoreConstAt;

(* Reinterpret the address on the stack as the float t (32 or 64 bits): its
   low bits, zero-extended if the address is narrower, as MSIRToLLVM's
   ptrtoint to i<bits> then bitcast. *)
PROCEDURE AddrToFloat (t: MSIR.T) =
  VAR fz := FloatInt (t);
  BEGIN
    IF FloatBits (t) = Target.Address.size THEN
      cg.loophole (Addr, fz);
    ELSIF FloatBits (t) < Target.Address.size THEN
      cg.loophole (Addr, Int64);
      cg.loophole (Int64, fz);
    ELSE
      cg.loophole (Addr, Wrd);
      cg.loophole (Wrd, fz);
    END;
    cg.loophole (fz, RType (t));
  END AddrToFloat;

(* The integer type of a float's size (Reel/Int32, LReel/Int64). *)
PROCEDURE FloatInt (t: MSIR.T): M3CG.IType =
  BEGIN
    IF FloatBits (t) = 32 THEN RETURN M3CG.Type.Int32 END;
    RETURN Int64;
  END FloatInt;

(* Reinterpret the float t on the stack as an address: its bits,
   zero-extended to a word, as MSIRToLLVM's bitcast to i<bits> then
   inttoptr. *)
PROCEDURE FloatToAddr (t: MSIR.T) =
  VAR fz := FloatInt (t);
  BEGIN
    cg.loophole (RType (t), fz);
    IF FloatBits (t) < Target.Address.size THEN
      cg.loophole (fz, Int64);
      cg.extract_mn (Int64, FALSE, 0, FloatBits (t));
      cg.loophole (Int64, Addr);
    ELSIF FloatBits (t) > Target.Address.size THEN
      cg.loophole (fz, Int);          (* truncate to the address width *)
      cg.loophole (Int, Addr);
    ELSE
      cg.loophole (fz, Addr);
    END;
  END FloatToAddr;

(* The integer on the stack, of type it, as an address: truncated to the
   address width if wider, as MSIRToLLVM's inttoptr. *)
PROCEDURE IntToAddr (it: MSIR.T) =
  BEGIN
    IF StackZ (it) # Int THEN cg.loophole (StackZ (it), Int) END;
    cg.loophole (Int, Addr);
  END IntToAddr;

(* The address on the stack as the integer type it: zero-extended if it is
   wider than an address (ptrtoint), then canonicalised. *)
PROCEDURE AddrToInt (it: MSIR.T) =
  BEGIN
    IF StackBits (it) = Target.Address.size THEN
      cg.loophole (Addr, StackZ (it));
    ELSE
      cg.loophole (Addr, Wrd);
      cg.loophole (Wrd, StackZ (it));
    END;
    Canon (it);
  END AddrToInt;

(* Push the constant v at the integer type t (by default the target's
   INTEGER), sign-extended from t's width. *)
PROCEDURE PushInt (v: INTEGER;  t := M3CG.Type.Void) =
  VAR i: Target.Int;
  BEGIN
    IF t = M3CG.Type.Void THEN t := Int END;
    EVAL TInt.FromInt (v, i);
    PushIntT (i, t);
  END PushInt;

PROCEDURE PushIntT (READONLY v: Target.Int;  t: M3CG.IType) =
  VAR i := v;
  BEGIN
    FitIntT (i, t);
    cg.load_integer (t, i);
  END PushIntT;

(* v as a value of the integer memory or stack type t: sign-extended from
   t's width if t is a signed type narrower than 64 bits (a uid or a 32-bit
   set word given as an unsigned value). *)
PROCEDURE FitIntT (VAR v: Target.Int;  t: M3CG.Type) =
  BEGIN
    IF t IN SET OF M3CG.Type {M3CG.Type.Int8, M3CG.Type.Int16, M3CG.Type.Int32} THEN
      v := MSIRLayout.Canon (v, TargetMap.CG_Size[t]);
    END;
  END FitIntT;

PROCEDURE IsZeroConst (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN MSIR.GetValueKind (v) = ValueKind.ConstInt
       AND TInt.EQ (MSIR.GetTIntVal (v), TInt.Zero);
  END IsZeroConst;

(* Sign-extend the integer on the stack from its width in t. *)
PROCEDURE Canon (t: MSIR.T) =
  VAR bits := IntBits (t);  z := StackZ (t);
  BEGIN
    IF bits = 1 THEN
      PushInt (1, z);  cg.and (z);
    ELSIF bits < StackBits (t) THEN
      cg.extract_mn (z, TRUE, 0, bits);
    END;
  END Canon;


(* An odd-width integer (i24, i11, ...) has no M3CG memory type.  Like
   LLVM, load and store its (bits + 7) DIV 8 bytes, one byte at a time in
   the target's byte order; a loaded value is then sign-extended, as every
   integer on the stack is. *)

PROCEDURE LoadOddInt (i: MSIR.Insn;  addr: MSIR.Value;  t: MSIR.T) =
  VAR n := OddIntBytes (t);  off: INTEGER;  local := LocalPart (i, off);
  BEGIN
    FOR k := 0 TO n - 1 DO
      IF local # NIL THEN
        cg.load (local, off + k, M3CG.Type.Word8, StackZ (t));
      ELSE
        Push (addr);
        cg.load_indirect (k, M3CG.Type.Word8, StackZ (t));
      END;
      IF MSIRLayout.OddIntShift (k, n) # 0 THEN
        PushInt (MSIRLayout.OddIntShift (k, n));
        cg.shift_left (StackW (t));
      END;
      IF k > 0 THEN cg.or (StackZ (t)) END;
    END;
    Canon (t);
  END LoadOddInt;

PROCEDURE StoreOddInt (i: MSIR.Insn;  val: MSIR.Value;  t: MSIR.T;
                       addr: MSIR.Value) =
  VAR n := OddIntBytes (t);  off: INTEGER;  local := LocalPart (i, off);
  BEGIN
    FOR k := 0 TO n - 1 DO
      IF local = NIL THEN Push (addr) END;
      Push (val);
      IF MSIRLayout.OddIntShift (k, n) # 0 THEN
        PushInt (MSIRLayout.OddIntShift (k, n));
        cg.shift_right (StackW (t));
      END;
      IF local # NIL THEN
        cg.store (local, off + k, StackZ (t), M3CG.Type.Word8);
      ELSE
        cg.store_indirect (k, StackZ (t), M3CG.Type.Word8);
      END;
    END;
  END StoreOddInt;

(* Zero-extend the integer on the stack from its width in t. *)
PROCEDURE Mask (t: MSIR.T) =
  VAR bits := IntBits (t);
  BEGIN
    IF bits < StackBits (t) THEN cg.extract_mn (StackZ (t), FALSE, 0, bits) END;
  END Mask;


(* Push the address of a fresh temporary holding the constant v of type t.
   Only the instruction being generated reads it, so it is a scratch slot,
   given back once that instruction is generated (FreeTemps). *)
PROCEDURE PushWideConst (READONLY v: Target.Int;  t: MSIR.T) =
  VAR tmp: M3CG.Var;
  BEGIN
    tmp := Scratch (AggPool (t));
    FOR k := 0 TO SetBytes (t) DIV Target.Integer.bytes - 1 DO
      PushIntT (MSIRLayout.WideWord (v, k), Int);
      cg.store (tmp, k * Target.Integer.bytes, Int, Int);
    END;
    cg.load_address (tmp, 0);
  END PushWideConst;

PROCEDURE PushAddr (v: M3CG.Var;  off: INTEGER) =
  BEGIN
    cg.load_address (v, off);
  END PushAddr;

PROCEDURE Push (v: MSIR.Value) =
  VAR t := MSIR.ValueType (v);  r: REFANY;  f: Target.Float;
      name := MSIR.ValueName (v);
  BEGIN
    CASE MSIR.GetValueKind (v) OF
    | ValueKind.ConstInt =>
        IF IsWideSet (t) THEN
          PushWideConst (MSIR.GetTIntVal (v), t);
        ELSIF IsPtr (t) THEN
          IF IsZeroConst (v) THEN cg.load_nil ()
          ELSE PushIntT (MSIR.GetTIntVal (v), Int);  cg.loophole (Int, Addr)
          END;
        ELSE
          PushIntT (MSIRLayout.Canon (MSIR.GetTIntVal (v), IntBits (t)), StackZ (t));
        END;
    | ValueKind.ConstFloat =>
        MSIR.GetFloatVal (v, f);
        cg.load_float (RType (t), f);
    | ValueKind.ConstNil => cg.load_nil ();
    | ValueKind.ConstProc => cg.load_procedure (ProcFor (MSIR.GetConstProc (v)));
    | ValueKind.ConstTextLit =>
        EVAL lay.syms.get ("textlit_" & Fmt.Int (MSIR.GetTextLitUID (v)), r);
        PushAddr (SegVar (NARROW (r, Loc).s),
                  NARROW (r, Loc).off + Target.Address.bytes);
    | ValueKind.StructFieldRef =>
        EVAL lay.syms.get (Text.Sub (name, 1), r);
        PushAddr (SegVar (NARROW (r, Loc).s),
                  NARROW (r, Loc).off + MSIR.GetStructFieldOffset (v));
    | ValueKind.GlobalRef =>
        (* the address of a global with its own M3CG variable: an
           <*EXTERNAL*> C variable or a large global's storage *)
        VAR key := name;
        BEGIN
          IF HasPrefix (key, "@") THEN key := Text.Sub (key, 1) END;
          EVAL lay.syms.get (key, r);
          PushAddr (SegVar (NARROW (r, Loc).s), NARROW (r, Loc).off);
        END;
    ELSE
      IF MSIR.ValueDefInsn (v) = NIL AND name # NIL AND HasPrefix (name, "@")
         AND lay.syms.get (Text.Sub (name, 1), r) THEN
        PushAddr (SegVar (NARROW (r, Loc).s), NARROW (r, Loc).off);
        RETURN;
      END;
      IF IsDeferred (v) THEN
        VAR r: REFANY;  save := inlineVal;
        BEGIN
          EVAL deferred.get (name, r);
          <* ASSERT r # NIL *>          (* pushed once: see PushesOnce *)
          EVAL deferred.put (name, NIL);
          inlineVal := v;
          GenInsn (r);
          inlineVal := save;
        END;
        RETURN;
      END;
      VAR l := Loc0 (v);
      BEGIN
        <* ASSERT l.var # NIL *>  (* not read after FreeTemps freed it *)
        CASE l.kind OF
        | ValKind.AddrOf => cg.load_address (l.var, 0);
        | ValKind.Param => cg.load (l.var, 0, MType (l.t), ZType (l.t));
                           IF IsInt (l.t) THEN Canon (l.t) END;
        | ValKind.Temp => cg.load (l.var, 0, ZType (l.t), ZType (l.t));
        END;
      END;
    END;
  END Push;

(* The local an alloca's address v names, or NIL: a scalar is loaded and
   stored through it with load and store, as the CG walk accesses its
   variables, not load_address and load_indirect.  The integrated back
   end mishandled a 64-bit value moved the indirect way (SimFP on
   I386_NT, B67). *)
PROCEDURE AllocaVar (v: MSIR.Value): M3CG.Var =
  VAR d: MSIR.Insn;  r: REFANY;
  BEGIN
    IF v = NIL THEN RETURN NIL END;
    d := MSIR.ValueDefInsn (v);
    IF d = NIL OR MSIR.InsnOp (d) # Op.Alloca THEN RETURN NIL END;
    IF NOT vals.get (MSIR.ValueName (v), r) THEN RETURN NIL END;
    WITH l = NARROW (r, ValLoc) DO
      IF l.kind # ValKind.AddrOf THEN RETURN NIL END;
      RETURN l.var;
    END;
  END AllocaVar;

(* Accesses to a part of a local.  A load or store whose address is a
   constant offset into an alloca, through field.addr, ptr.add and
   array.elem_addr at a constant index, any number of them, is made to
   the local itself at that offset (load and store of the variable, as
   the CG walk accesses a field of a local record or an element of a
   local array at a constant index), not through the address
   (load_address, add_offset, load_indirect or store_indirect).  A back
   end then sees which variable is accessed: M3C, in a procedure that
   calls setjmp (ex_frame), makes every access to an automatic variable
   volatile (#1638, Var_Volatile), but not one through an address, so a
   store to a local record's field in a TRY, reached through its address,
   could be lost after the longjmp (p425 under g++ 14 on S390X_LINUX).
   The address computation, now unread there, is not generated unless
   something else reads it (ChooseDeferred notes no use, PlanFrees no
   read).  An access that does not fit wholly inside the local stays
   indirect. *)

(* The alloca and the byte offset into it that address v is, or NIL if
   it is not a constant offset into an alloca, or an access of size bytes
   there would not lie inside it.  The alloca itself is accessed whatever
   the size, as AllocaVar's users always have. *)
PROCEDURE AllocaPart (v: MSIR.Value;  size: INTEGER;  VAR off: INTEGER): MSIR.Value =
  VAR d: MSIR.Insn;  t: MSIR.T;  ix: MSIR.Value;  a, n: INTEGER;  part := FALSE;
  BEGIN
    off := 0;
    LOOP
      IF v = NIL THEN RETURN NIL END;
      d := MSIR.ValueDefInsn (v);
      IF d = NIL THEN RETURN NIL END;
      CASE MSIR.InsnOp (d) OF
      | Op.Alloca =>
          IF part THEN
            n := Size (MSIR.InsnTargetType (d), a) * MAX (1, MSIR.InsnExtractIdx (d));
            IF size < 0 OR n < 0 OR off + size > n THEN RETURN NIL END;
          END;
          RETURN v;
      | Op.PtrAdd, Op.FieldAddr =>
          INC (off, MSIR.InsnExtractIdx (d));
      | Op.ArrayElemAddr =>
          ix := MSIR.InsnOperand (d, 1);
          IF MSIR.GetValueKind (ix) # ValueKind.ConstInt
             OR NOT MSIR.IntValFits (ix) THEN RETURN NIL END;
          t := MSIR.ValueType (MSIR.InsnOperand (d, 0));
          IF IsPtr (t) THEN t := MSIR.EltType (t) END;
          n := Size (MSIR.FixedArrayElt (t), a);
          IF n < 0 OR MSIR.GetIntVal (ix) < 0
             OR MSIR.GetIntVal (ix) > LAST (INTEGER) DIV MAX (n, 1) THEN
            RETURN NIL;
          END;
          INC (off, MSIR.GetIntVal (ix) * n);
      ELSE RETURN NIL;
      END;
      IF off < 0 THEN RETURN NIL END;
      part := TRUE;
      v := MSIR.InsnOperand (d, 0);
    END;
  END AllocaPart;

(* The operand of load or store i that is its address, if i accesses a
   part of a local (see above); else -1. *)
PROCEDURE LocalAddrOperand (i: MSIR.Insn): INTEGER =
  VAR t: MSIR.T;  k, n, off, a: INTEGER;
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.Load =>
        IF MSIR.InsnResult (i) = NIL THEN RETURN -1 END;
        t := MSIR.ValueType (MSIR.InsnResult (i));  k := 0;
    | Op.Store, Op.GcStore =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));  k := 1;
    ELSE RETURN -1;
    END;
    IF t = NIL OR IsAgg (t) THEN RETURN -1 END;
    IF IsOddInt (t) THEN n := OddIntBytes (t)
    ELSIF IsScalar (t) THEN n := Size (t, a)
    ELSE n := -1;  (* only the alloca itself *)
    END;
    IF AllocaPart (MSIR.InsnOperand (i, k), n, off) = NIL THEN RETURN -1 END;
    RETURN k;
  END LocalAddrOperand;

(* The local and offset that load or store i accesses, if i accesses a part
   of a local (LocalAddrOperand); else NIL. *)
PROCEDURE LocalPart (i: MSIR.Insn;  VAR off: INTEGER): M3CG.Var =
  VAR k := LocalAddrOperand (i);
  BEGIN
    off := 0;
    IF k < 0 THEN RETURN NIL END;
    (* LocalAddrOperand checked the access's size *)
    VAR var := AllocaVar (AllocaPart (MSIR.InsnOperand (i, k), 0, off));
    BEGIN
      <* ASSERT var # NIL *>  (* GenProc declares every alloca's local *)
      RETURN var;
    END;
  END LocalPart;

(* Store the value on the stack as the result of insn i. *)
PROCEDURE Def (v: MSIR.Value) =
  VAR l: ValLoc;  r: REFANY;
  BEGIN
    IF Inlining (v) THEN RETURN END;  (* stays on the stack *)
    IF unused # NIL AND unused.get (MSIR.ValueName (v), r) THEN
      (* Nothing reads it, so it has no temporary of its own: it is stored
         into the procedure's one discard variable of its type.  Not popped:
         the gcc back end keeps a call with a result as an expression on its
         stack until something uses it, and pop drops it, call and all
         (EVAL Cstring.memcpy (...) in RTLinker.ExpandModuleTable vanished,
         and the gcc-built cm3 faulted at start-up).  A store makes the
         call a statement in every back end. *)
      VAR z: M3CG.ZType := Addr;
      BEGIN
        IF NOT IsAgg (MSIR.ValueType (v)) THEN z := ZType (MSIR.ValueType (v)) END;
        IF discard[z] = NIL THEN
          VAR sz: INTEGER;
          BEGIN
            IF z = M3CG.Type.XReel THEN sz := 16 ELSE sz := TargetMap.CG_Bytes[z] END;
            discard[z] := cg.declare_local (M3ID.NoID, sz, sz, z, 0, FALSE, FALSE,
                                            M3CG.Maybe);
          END;
        END;
        cg.store (discard[z], 0, z, z);
      END;
      RETURN;
    END;
    l := Loc0 (v);
    IF l.kind = ValKind.AddrOf THEN
      (* an aggregate: the stack holds the address of its new value *)
      VAR pool := ScalarPool (Addr);  src := Take (pool);
      BEGIN
        cg.store (src, 0, Addr, Addr);
        cg.load_address (l.var, 0);
        cg.load (src, 0, Addr, Addr);
        CopyAgg (l.t);
        Give (pool, src);
      END;
      RETURN;
    END;
    cg.store (l.var, 0, ZType (l.t), ZType (l.t));
  END Def;

PROCEDURE LabelOf (b: MSIR.Block): M3CG.Label =
  VAR r: REFANY;
  BEGIN
    IF blocks.get (MSIR.BlockLabel (b), r) THEN RETURN NARROW (r, LabelRef).l END;
    VAR l := NEW (LabelRef, l := cg.next_label ());
    BEGIN
      EVAL blocks.put (MSIR.BlockLabel (b), l);
      RETURN l.l;
    END;
  END LabelOf;

(*------------------------------------------------------------ procedures *)

(*---------------------------------------- EH scopes (ex_stack, ex_frame) *)

(* D26 scopes are lowered to CG's ex_stack scheme, as the front end's CG
   walk emitted it for TRY: each protected scope's blocks go between
   start_try and end_try, entered only through its entry; calls in them
   are invokes naming the scope's landing pad, which follows end_try.
   M3C turns these into a C++ try block whose catch jumps to the landing
   pad with the activation, so handler and FINALLY code, emitted outside
   the try block, run after the C++ catch has finished.  Leaving a scope
   needs code only for a Finally scope: record the outcome in its selector
   and run its FINALLY code, whose end_finally continues the outcome.

   The activation a pad catches is a heap copy that the runtime keeps
   alive, with its argument, only from the throw to the pad (RTExStack's
   raising slot).  So a pad whose code resumes it after Modula-3 code has
   run (a Finally scope's, the RAISES check's) keeps its address and its
   argument in the frame, which the collector scans, and stores the
   argument back into it before the resume, the use that keeps the frame's
   copy of it live (#1745, as master's Marker.CatchActivation and
   LoadCaught). *)

TYPE
  EHScope = REF RECORD
    s       : MSIR.Scope;
    pad     : M3CG.Label := M3CG.No_label;  (* protected scopes; not ex_frame's
                                               without one (HasPad) *)
    act     : M3CG.Var := NIL;              (* protected: the activation *)
    arg     : M3CG.Var := NIL;              (* ex_stack Finally: its argument *)
    sel     : M3CG.Var := NIL;              (* Finally: the outcome *)
    x       : MSIREHPlan.Exits;             (* its outcomes *)
    placed  := FALSE;                       (* its blocks have been emitted *)
    frame   : M3CG.Var := NIL;              (* ex_frame: its frame *)
    jbuf    : M3CG.Var := NIL;              (* ex_frame: its jmp_buf's address,
                                               if it has a pad *)
  END;

(* On a target without ex_stack (Target.Has_stack_walker FALSE) the scopes
   are lowered to CG's ex_frame scheme instead, as the front end's CG walk
   emitted it for TRY: entering a protected scope links an EF1
   frame (class Except, ExceptElse or Finally) with RTHooks.PushEFrame and
   calls setjmp on a jmp_buf allocated at the procedure's entry; a raise
   longjmps back, the runtime having already unlinked the frame, to the
   scope's "pad" label, where the activation is the frame's info field.
   FINALLY code that is a procedure (MSIROutline.ForFrames) and a LOCK need
   no pad (HasPad): the runtime calls the one and releases the other's mutex,
   from an EF2 or EF4 frame, and there is no setjmp.
   Calls are plain calls.  Leaving a protected scope normally unlinks its
   frame with RTHooks.PopEFrame; the rest (handler dispatch, the Finally
   selector, end_finally) is as for ex_stack. *)

VAR
  exFrame   := FALSE;                       (* lowering to ex_frame *)
  allocaProc, setjmpProc: M3CG.Proc := NIL; (* ex_frame imports, per unit *)
  jmpbufSize: M3CG.Var := NIL;
  raisesFrame: M3CG.Var := NIL;   (* ex_frame: the procedure's RAISES frame *)
  raisesPad  := M3CG.No_label;    (* ex_stack: the RAISES check's pad *)
  raisesAct  : M3CG.Var := NIL;   (* ex_stack: its activation *)
  raisesArg  : M3CG.Var := NIL;   (* ex_stack: and its argument *)

VAR
  eh        : REF ARRAY OF EHScope := NIL;  (* per scope; NIL: no scopes *)
  curScope  : MSIR.Scope;                   (* the block being emitted's *)
  curPad    : M3CG.Label := M3CG.No_label;  (* its invokes' landing pad *)
  retSlot   : M3CG.Var := NIL;              (* a RETURN's scalar result *)
  placedBlk : REF ARRAY OF BOOLEAN;

PROCEDURE EHOf (s: MSIR.Scope): EHScope =
  BEGIN
    RETURN eh[MSIR.ScopeIndex (s)];
  END EHOf;

(* The landing pad an exception raised in scope s goes to, or No_label. *)
PROCEDURE PadOf (s: MSIR.Scope): M3CG.Label =
  BEGIN
    IF exFrame THEN RETURN M3CG.No_label END;
    WHILE s # NIL DO
      IF IsProtected (s) THEN RETURN EHOf (s).pad END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN raisesPad;
  END PadOf;

(* Set up the scopes of p for GenProc; FALSE if it has none. *)
PROCEDURE SetupScopes (p: MSIR.Proc): BOOLEAN =
  VAR n := MSIR.ProcScopeCount (p);  s: MSIR.Scope;  e: EHScope;
      plan: MSIREHPlan.T;
      rt := MSIR.ProcResultType (p);  returns := FALSE;
  BEGIN
    eh := NIL;  retSlot := NIL;  curPad := raisesPad;
    IF n <= 1 THEN RETURN FALSE END;
    eh := NEW (REF ARRAY OF EHScope, n);
    plan := MSIREHPlan.Plan (p);
    FOR k := 0 TO n - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      e := NEW (EHScope, s := s, x := plan[k]);
      eh[k] := e;
      IF exFrame AND IsProtected (s) AND NOT HasPad (s) THEN
        VAR size := M3RT.EF2_SIZE;
        BEGIN
          IF MSIREHPlan.FrameClass (s) = M3RT.HandlerClass.Lock THEN size := M3RT.EF4_SIZE END;
          e.frame := cg.declare_local (M3ID.NoID, B (size), Target.Address.bytes,
                                       M3CG.Type.Struct, 0, TRUE, FALSE,
                                       M3CG.Never);
        END;
      ELSIF IsProtected (s) THEN
        e.pad := cg.next_label ();
        e.act := cg.declare_local (M3ID.NoID, Target.Address.bytes,
                                   Target.Address.bytes, Addr, 0, TRUE,
                                   FALSE, M3CG.Never);
        IF NOT exFrame AND MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Finally THEN
          e.arg := cg.declare_local (M3ID.NoID, Target.Address.bytes,
                                     Target.Address.bytes, Addr, 0, TRUE,
                                     FALSE, M3CG.Never);
        END;
        IF exFrame THEN
          e.frame := cg.declare_local (M3ID.NoID, B (M3RT.EF1_SIZE),
                                       Target.Address.bytes,
                                       M3CG.Type.Struct, 0, TRUE, FALSE,
                                       M3CG.Never);
          e.jbuf := cg.declare_local (M3ID.NoID, Target.Address.bytes,
                                      Target.Address.bytes, Addr, 0, TRUE,
                                      FALSE, M3CG.Never);
        END;
      END;
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Finally AND OneOutcome (e) = None THEN
        e.sel := cg.declare_local (M3ID.NoID, Target.Integer.bytes,
                                   Target.Integer.bytes, Int, 0, TRUE,
                                   FALSE, M3CG.Never);
      END;
    END;
    FOR k := 0 TO n - 1 DO returns := returns OR eh[k].x.returns END;
    IF returns AND rt # NIL AND MSIR.Kind (rt) # TypeKind.Void
       AND NOT IsAgg (rt) THEN
      retSlot := TempFor (rt);
    END;
    placedBlk := NEW (REF ARRAY OF BOOLEAN, MSIR.ProcBlockCount (p));
    FOR k := 0 TO LAST (placedBlk^) DO placedBlk[k] := FALSE END;
    RETURN TRUE;
  END SetupScopes;

(* If only one outcome can enter Finally scope e's FINALLY code, which then
   needs no selector, its code; else None.  (An exception does not enter it
   if the scope has no pad.) *)
CONST None = -1;
PROCEDURE OneOutcome (e: EHScope): INTEGER =
  BEGIN
    IF NOT exFrame OR HasPad (e.s) THEN RETURN None END;
    IF e.x.returns THEN
      IF e.x.targets.size () = 0 THEN RETURN Sel_Return END;
    ELSIF e.x.targets.size () = 1 THEN
      RETURN FirstTarget;
    END;
    RETURN None;
  END OneOutcome;

(* Emit the blocks of scope s in their original order, each child scope's
   blocks together where its first block falls. *)
PROCEDURE PlaceScope (p: MSIR.Proc;  s: MSIR.Scope) =
  VAR b: MSIR.Block;  bs, c: MSIR.Scope;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      IF NOT placedBlk[bi] THEN
        b := MSIR.ProcBlock (p, bi);
        bs := MSIR.BlockScope (b);
        IF bs = s THEN
          PlaceBlock (p, bi);
        ELSIF MSIR.ScopeIsAncestor (s, bs) THEN
          c := bs;
          WHILE MSIR.ScopeParent (c) # s DO c := MSIR.ScopeParent (c) END;
          IF NOT EHOf (c).placed THEN PlaceChild (p, c) END;
        END;
      END;
    END;
  END PlaceScope;

PROCEDURE PlaceChild (p: MSIR.Proc;  c: MSIR.Scope) =
  VAR e := EHOf (c);  entry: MSIR.Block;
  BEGIN
    e.placed := TRUE;
    IF NOT IsProtected (c) THEN PlaceScope (p, c);  RETURN END;
    (* The try block is entered only by falling into it; branches to the
       entry go to a label before it. *)
    entry := MSIR.ScopeEntry (c);
    cg.set_label (LabelOf (entry), barrier := TRUE);
    IF exFrame THEN
      LinkFrame (e);
    ELSE
      cg.start_try ();
    END;
    PlaceBlock (p, BlockIndex (p, entry), label := FALSE);
    PlaceScope (p, c);
    IF NOT exFrame THEN cg.end_try () END;
    curScope := MSIR.ScopeParent (c);
    curPad := PadOf (curScope);
    IF e.pad = M3CG.No_label THEN RETURN END;
    cg.set_label (e.pad, barrier := TRUE);
    IF exFrame THEN
      (* reached by longjmp: the activation is the frame's info field *)
      cg.load_address (e.frame, B (M3RT.EF1_info));
      cg.store (e.act, 0, Addr, Addr);
      IF MSIR.ScopeKindOf (c) = MSIR.ScopeKind.Except
        THEN Dispatch (e);
        ELSE SetSel (e, Sel_Exc);
             cg.jump (LabelOf (MSIR.ScopeFinally (e.s)));
      END;
    ELSIF MSIR.ScopeKindOf (c) = MSIR.ScopeKind.Except THEN
      ExceptPad (e);
    ELSE
      FinallyPad (e);
    END;
  END PlaceChild;

PROCEDURE BlockIndex (p: MSIR.Proc;  b: MSIR.Block): INTEGER =
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      IF MSIR.ProcBlock (p, bi) = b THEN RETURN bi END;
    END;
    <* ASSERT FALSE *>
  END BlockIndex;

PROCEDURE PlaceBlock (p: MSIR.Proc;  bi: INTEGER;  label := TRUE) =
  VAR b := MSIR.ProcBlock (p, bi);
  BEGIN
    placedBlk[bi] := TRUE;
    IF label AND bi > 0 THEN cg.set_label (LabelOf (b)) END;
    curScope := MSIR.BlockScope (b);
    nextBlk := NextInScope (p, curScope, bi, inOrder := label);
    curPad := PadOf (curScope);
    FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
      GenInsn (MSIR.BlockInsn (b, ii));  FreeTemps (bi, ii, MSIR.BlockInsn (b, ii));
    END;
    nextBlk := NIL;
    <* ASSERT inRun[bi + 1] OR slotsOut = 0 *>  (* every run's value dead *)
  END PlaceBlock;

(* The block of s that PlaceScope will place right after block bi, or NIL if
   it places a nested scope then, or nothing.  A protected scope's entry is
   placed out of its turn (PlaceChild): inOrder is FALSE for it. *)
PROCEDURE NextInScope (p: MSIR.Proc;  s: MSIR.Scope;  bi: INTEGER;
                       inOrder: BOOLEAN): MSIR.Block =
  VAR j := 0;  bs: MSIR.Scope;
  BEGIN
    IF inOrder THEN j := bi + 1 END;
    WHILE j < MSIR.ProcBlockCount (p) DO
      IF NOT placedBlk[j] THEN
        bs := MSIR.BlockScope (MSIR.ProcBlock (p, j));
        IF bs = s THEN RETURN MSIR.ProcBlock (p, j) END;
        IF MSIR.ScopeIsAncestor (s, bs) THEN RETURN NIL END;
      END;
      INC (j);
    END;
    RETURN NIL;
  END NextInScope;

(*----- ex_frame *)

(* The imports the ex_frame scheme calls: the C library's alloca, setjmp
   (Target.Setjmp, with a save_mask if Target.Sigsetjmp), and the global
   m3_jmpbuf_size, a jmp_buf's size. *)
PROCEDURE DeclareFrameImports () =
  BEGIN
    IF setjmpProc # NIL THEN RETURN END;
    DeclareAllocaImport ();
    setjmpProc := cg.import_procedure (ID (Target.Setjmp),
                                       1 + ORD (Target.Sigsetjmp), Int,
                                       Target.DefaultCall);
    EVAL cg.declare_param (ID ("jmpbuf"), Target.Address.bytes,
                           Target.Address.bytes, Addr, 0, FALSE, FALSE,
                           M3CG.Always);
    IF Target.Sigsetjmp THEN
      EVAL cg.declare_param (ID ("save_mask"), 4, 4, M3CG.Type.Int32, 0,
                             FALSE, FALSE, M3CG.Always);
    END;
    jmpbufSize := cg.import_global (ID ("m3_jmpbuf_size"), Target.Word.bytes,
                                    Target.Word.bytes, Wrd, 0,
                                    ID ("const_INTEGER"));
  END DeclareFrameImports;

(* The C library's alloca, for ex_frame's jmp_bufs and for alloca.dyn. *)
PROCEDURE DeclareAllocaImport () =
  BEGIN
    IF allocaProc # NIL THEN RETURN END;
    allocaProc := cg.import_procedure (ID ("alloca"), 1, Addr,
                                       Target.DefaultCall);
    EVAL cg.declare_param (M3ID.NoID, Target.Word.bytes, Target.Word.bytes,
                           Wrd, 0, FALSE, FALSE, M3CG.Always);
  END DeclareAllocaImport;

(* TRUE if some procedure of m allocates on the stack a byte count known
   only at run time (open array temporaries, D13). *)
PROCEDURE UsesAllocaDyn (m: MSIR.Module): BOOLEAN =
  VAR p: MSIR.Proc;  b: MSIR.Block;
  BEGIN
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          IF MSIR.InsnOp (MSIR.BlockInsn (b, ii)) = Op.AllocaDyn THEN
            RETURN TRUE;
          END;
        END;
      END;
    END;
    RETURN FALSE;
  END UsesAllocaDyn;

(* At the procedure's entry: a jmp_buf for each protected scope. *)
PROCEDURE AllocJmpbufs () =
  BEGIN
    FOR k := 0 TO LAST (eh^) DO
      IF eh[k].jbuf # NIL THEN
        cg.start_call_direct (allocaProc, 0, Addr);
        cg.load (jmpbufSize, 0, Wrd, Wrd);
        cg.pop_param (Wrd);
        cg.call_direct (allocaProc, Addr);
        cg.store (eh[k].jbuf, 0, Addr, Addr);
      END;
    END;
  END AllocJmpbufs;

(* Entering protected scope e: link its frame and capture the machine state;
   a raise comes back from setjmp to e's pad, if it has one. *)
PROCEDURE LinkFrame (e: EHScope) =
  VAR class: M3RT.HandlerClass;
      q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PushEFrame));
  BEGIN
    class := MSIREHPlan.FrameClass (e.s);
    CASE class OF
    | M3RT.HandlerClass.Finally =>
        cg.load_nil ();
        cg.store (e.frame, B (M3RT.EF1_info) + B (M3RT.EA_exception), Addr, Addr);
    | M3RT.HandlerClass.Except =>
        cg.load_address (SegVar (lay.cseg), MSIRLayout.HandlesOff (lay, e.s));
        cg.store (e.frame, B (M3RT.EF1_handles), Addr, Addr);
    | M3RT.HandlerClass.Cleanup =>
        Push (MSIR.ConstProcRef (MSIR.ScopeCleanup (e.s)));
        cg.store (e.frame, B (M3RT.EF2_handler), Addr, Addr);
        Push (MSIR.ScopeCleanupEnv (e.s));
        cg.store (e.frame, B (M3RT.EF2_frame), Addr, Addr);
    | M3RT.HandlerClass.Lock =>
        Push (MSIR.ScopeMutex (e.s));
        cg.store (e.frame, B (M3RT.EF4_mutex), Addr, Addr);
    ELSE
    END;
    PushInt (ORD (class));
    cg.store (e.frame, B (M3RT.EF_class), Int, Int);
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load_address (e.frame, 0);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
    IF e.jbuf = NIL THEN RETURN END;  (* no pad *)
    cg.load (e.jbuf, 0, Addr, Addr);
    cg.store (e.frame, B (M3RT.EF1_jmpbuf), Addr, Addr);
    cg.start_call_direct (setjmpProc, 0, Int);
    VAR jbuf := Arg {kind := ArgKind.Load, var := e.jbuf, t := Addr};
    BEGIN
      IF Target.Sigsetjmp THEN
        PassArgList (ARRAY OF Arg {jbuf,
                       Arg {kind := ArgKind.Int, n := 0, t := M3CG.Type.Int32}});
      ELSE
        PassArg (jbuf);
      END;
    END;
    cg.call_direct (setjmpProc, Int);
    IfNonZero (Int, e.pad, M3CG.Never);
  END LinkFrame;

(* Leaving scope 'from' for scope 'stop' (NIL: the procedure): unlink the
   frames of the protected scopes left, all at once, by restoring the
   handler stack to the outermost one's predecessor. *)
PROCEDURE PopFrames (from, stop: MSIR.Scope) =
  VAR x := from;  outer: EHScope := NIL;  q: M3CG.Proc;
  BEGIN
    WHILE x # NIL AND x # stop DO
      IF IsProtected (x) THEN outer := EHOf (x) END;
      x := MSIR.ScopeParent (x);
    END;
    IF outer = NIL THEN RETURN END;
    q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PopEFrame));
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load (outer.frame, B (M3RT.EF_next), Addr, Addr);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
  END PopFrames;

(* At p's entry: the frame that enforces its RAISES clause.  RAISES {}
   needs only the class; otherwise the frame points at the clause's uids.
   An exception that reaches the frame and is not in the list is reported
   as blocked by the runtime. *)
PROCEDURE PushRaisesFrame (p: MSIR.Proc) =
  VAR q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PushEFrame));
      class := M3RT.HandlerClass.Raises;  size := M3RT.EF3_SIZE;
  BEGIN
    IF MSIR.ProcRaisesCount (p) = 0 THEN
      class := M3RT.HandlerClass.RaisesNone;  size := M3RT.EF_SIZE;
    END;
    raisesFrame := cg.declare_local (M3ID.NoID, B (size), Target.Address.bytes,
                                     M3CG.Type.Struct, 0, TRUE, FALSE,
                                     M3CG.Never);
    IF class = M3RT.HandlerClass.Raises THEN
      cg.load_address (SegVar (lay.cseg), MSIRLayout.RaisesOff (lay, p));
      cg.store (raisesFrame, B (M3RT.EF3_raises), Addr, Addr);
    END;
    PushInt (ORD (class));
    cg.store (raisesFrame, B (M3RT.EF_class), Int, Int);
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load_address (raisesFrame, 0);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
  END PushRaisesFrame;

(* Before each return: unlink the RAISES frame, and so every frame the
   procedure pushed after it. *)
PROCEDURE PopRaisesFrame () =
  VAR q: M3CG.Proc;
  BEGIN
    IF raisesFrame = NIL THEN RETURN END;
    q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.PopEFrame));
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load (raisesFrame, B (M3RT.EF_next), Addr, Addr);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
  END PopRaisesFrame;

(* ex_stack: p's body is a try region whose landing pad checks an
   exception leaving p against its RAISES clause, as the front end's CG
   walk did (#1633).  Every call in the body not otherwise protected is an
   invoke naming the pad (PadOf), and so is a re-raise from a handler or
   FINALLY code that leaves the body.  CheckRaises returns if the clause
   lets the exception through, and it is then resumed; otherwise it
   invokes the backstop. *)
PROCEDURE StartRaises () =
  BEGIN
    raisesPad := cg.next_label ();
    raisesAct := cg.declare_local (M3ID.NoID, Target.Address.bytes,
                                   Target.Address.bytes, Addr, 0, TRUE,
                                   FALSE, M3CG.Never);
    raisesArg := cg.declare_local (M3ID.NoID, Target.Address.bytes,
                                   Target.Address.bytes, Addr, 0, TRUE,
                                   FALSE, M3CG.Never);
    cg.start_try ();
  END StartRaises;

PROCEDURE EndRaises (p: MSIR.Proc) =
  VAR catches := ARRAY [0..0] OF M3CG.TypeUID {0};
      q := ProcFor (MSIR.ModuleRtHook (mod, MSIR.RtHook.CheckRaises));
  BEGIN
    cg.end_try ();
    curPad := M3CG.No_label;
    cg.set_label (raisesPad, barrier := TRUE);
    cg.landing_pad (Addr, raisesPad, catches);
    cg.store (raisesAct, 0, Addr, Addr);
    KeepArg (raisesAct, raisesArg);
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load (raisesAct, 0, Addr, Addr);
    cg.pop_param (Addr);
    IF MSIR.ProcRaisesCount (p) = 0 THEN
      cg.load_nil ();
    ELSE
      cg.load_address (SegVar (lay.cseg), MSIRLayout.RaisesOff (lay, p));
    END;
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
    StoreArgBack (raisesAct, raisesArg);
    q := ProcFor (MSIR.ModuleRtHook (mod, MSIR.RtHook.ResumeRaiseEx));
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load (raisesAct, 0, Addr, Addr);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
  END EndRaises;

(* The landing pad of a Finally scope: save the activation, select Sel_Exc,
   run the FINALLY code. *)
PROCEDURE FinallyPad (e: EHScope) =
  VAR catches := ARRAY [0..0] OF M3CG.TypeUID {0};
  BEGIN
    cg.landing_pad (Addr, e.pad, catches);
    cg.store (e.act, 0, Addr, Addr);
    KeepArg (e.act, e.arg);
    SetSel (e, Sel_Exc);
    cg.jump (LabelOf (MSIR.ScopeFinally (e.s)));
  END FinallyPad;

(* The landing pad of an Except scope: find the handler by the exception's
   uid, or re-raise. *)
PROCEDURE ExceptPad (e: EHScope) =
  VAR n := MSIR.ScopeHandlerCount (e.s);  h: MSIR.Handler;
      catches := NEW (REF ARRAY OF M3CG.TypeUID, n);  nc := 0;
  BEGIN
    FOR k := 0 TO n - 1 DO
      h := MSIR.ScopeHandler (e.s, k);
      IF h.exc # NIL THEN catches[nc] := MSIR.ExcDescUID (h.exc);  INC (nc) END;
    END;
    cg.landing_pad (Addr, e.pad, SUBARRAY (catches^, 0, nc));
    cg.store (e.act, 0, Addr, Addr);
    Dispatch (e);
  END ExceptPad;

(* Find the handler of Except scope e by the uid of the exception in its
   activation, or re-raise. *)
PROCEDURE Dispatch (e: EHScope) =
  VAR n := MSIR.ScopeHandlerCount (e.s);  h: MSIR.Handler;  skip: M3CG.Label;
  BEGIN
    FOR k := 0 TO n - 1 DO
      h := MSIR.ScopeHandler (e.s, k);
      IF h.exc = NIL THEN ToHandler (e, h);  RETURN END;
      skip := cg.next_label ();
      cg.load (e.act, 0, Addr, Addr);
      cg.load_indirect (B (M3RT.EA_exception), Addr, Addr);
      cg.load_indirect (0, Int, Int);
      PushInt (MSIR.ExcDescUID (h.exc));
      cg.if_compare (Int, M3CG.CompareOp.NE, skip, M3CG.Maybe);
      ToHandler (e, h);
      cg.set_label (skip);
    END;
    Reraise (e);
  END Dispatch;

(* Go to handler h's code, passing the exception's argument, read from the
   activation's argument word (by value or by reference). *)
PROCEDURE ToHandler (e: EHScope;  READONLY h: MSIR.Handler) =
  VAR v: MSIR.Value;  t: MSIR.T;
  BEGIN
    IF MSIR.BlockParamCount (h.entry) = 1 THEN
      v := MSIR.BlockParamValue (h.entry, 0);
      t := MSIR.ValueType (v);
      IF IsAgg (t) THEN
        cg.load_address (Loc0 (v).var, 0);
        PushArgWord (e);
        CopyAgg (t);
      ELSE
        PushArgWord (e);
        IF MSIR.ExcDescArgByRef (h.exc) THEN
          cg.load_indirect (0, MType (t), ZType (t));
        ELSIF IsFloat (t) THEN
          AddrToFloat (t);
        ELSIF NOT IsPtr (t) THEN
          cg.loophole (Addr, ZType (t));
        END;
        IF IsInt (t) THEN Canon (t) END;
        Def (v);
      END;
    END;
    cg.jump (LabelOf (h.entry));
  END ToHandler;

PROCEDURE PushArgWord (e: EHScope) =
  BEGIN
    cg.load (e.act, 0, Addr, Addr);
    cg.load_indirect (B (M3RT.EA_arg), Addr, Addr);
  END PushArgWord;

(* Re-raise the activation of e through the runtime's hook; an invoke if
   the code is itself protected. *)
PROCEDURE Reraise (e: EHScope) =
  VAR q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.ResumeRaiseEx));
  BEGIN
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    cg.load (e.act, 0, Addr, Addr);
    cg.pop_param (Addr);
    CallDirect (q, M3CG.Type.Void);
    cg.abort (M3CG.RuntimeError.UnhandledException);
  END Reraise;

(* Keep the argument of the activation in act in arg (the pad), and store
   it back before the resume (the header comment above). *)
PROCEDURE KeepArg (act, arg: M3CG.Var) =
  BEGIN
    cg.load (act, 0, Addr, Addr);
    cg.load_indirect (B (M3RT.EA_arg), Addr, Addr);
    cg.store (arg, 0, Addr, Addr);
  END KeepArg;

PROCEDURE StoreArgBack (act, arg: M3CG.Var) =
  BEGIN
    cg.load (act, 0, Addr, Addr);
    cg.load (arg, 0, Addr, Addr);
    cg.store_indirect (B (M3RT.EA_arg), Addr, Addr);
  END StoreArgBack;

PROCEDURE SetSel (e: EHScope;  code: INTEGER) =
  BEGIN
    IF e.sel = NIL THEN <* ASSERT code = OneOutcome (e) *>  RETURN END;
    PushInt (code);
    cg.store (e.sel, 0, Int, Int);
  END SetSel;

(* Leave scopes from 'from': for a branch to target (with the arguments of
   unwind_to i), or a return of v (NIL: already in retSlot or the result
   area).  The first Finally scope left takes the outcome. *)
PROCEDURE Leave (from: MSIR.Scope;  target: MSIR.Block;  i: MSIR.Insn;
                 isReturn: BOOLEAN;  v: MSIR.Value) =
  VAR s := FirstFinally (from, target, isReturn);  f: EHScope;
  BEGIN
    IF exFrame THEN
      IF s # NIL THEN PopFrames (from, MSIR.ScopeParent (s))
      ELSIF isReturn THEN
        (* the return pops the RAISES frame, and every frame above it *)
        IF raisesFrame = NIL THEN PopFrames (from, NIL) END
      ELSE PopFrames (from, MSIR.BlockScope (target))
      END;
    END;
    IF s = NIL THEN
      IF isReturn THEN
        IF v # NIL THEN GenRet (v) ELSE RetFromSlot () END;
      ELSE
        IF i # NIL THEN PassArgs (i, 0, target) END;
        cg.jump (LabelOf (target));
      END;
      RETURN;
    END;
    f := EHOf (s);
    IF isReturn THEN
      IF v # NIL THEN SaveResult (v) END;
      SetSel (f, Sel_Return);
    ELSE
      <* ASSERT i = NIL OR MSIR.InsnBrArgCount (i, 0) = 0 *>
      SetSel (f, MSIREHPlan.TargetCode (f.x, target));
    END;
    cg.jump (LabelOf (MSIR.ScopeFinally (s)));
  END Leave;

(* Keep a RETURN's value while FINALLY code runs. *)
PROCEDURE SaveResult (v: MSIR.Value) =
  VAR t := MSIR.ValueType (v);
  BEGIN
    IF retSlot # NIL THEN
      Push (v);
      cg.store (retSlot, 0, ZType (t), ZType (t));
    END;
  END SaveResult;

PROCEDURE RetFromSlot () =
  BEGIN
    PopRaisesFrame ();
    IF retSlot = NIL THEN
      cg.exit_proc (M3CG.Type.Void);
    ELSE
      VAR t := MSIR.ProcResultType (curProc);
      BEGIN
        cg.load (retSlot, 0, ZType (t), ZType (t));
        cg.exit_proc (SigType (t));
      END;
    END;
  END RetFromSlot;

(* After FINALLY code: continue the outcome its selector records. *)
PROCEDURE EndFinally (code: MSIR.Scope) =
  VAR f := EHOf (MSIR.ScopeOwner (code));  out := MSIR.ScopeParent (f.s);
      next: M3CG.Label;
  BEGIN
    IF f.sel = NIL THEN
      IF f.x.returns THEN Leave (out, NIL, NIL, TRUE, NIL);
      ELSE Leave (out, f.x.targets.get (0), NIL, FALSE, NIL);
      END;
      RETURN;
    END;
    IF f.pad # M3CG.No_label THEN
      next := cg.next_label ();
      TestSel (f, Sel_Exc, next);
      IF f.arg # NIL THEN StoreArgBack (f.act, f.arg) END;
      Reraise (f);
      cg.set_label (next);
    END;
    FOR k := 0 TO f.x.targets.size () - 1 DO
      next := cg.next_label ();
      TestSel (f, FirstTarget + k, next);
      Leave (out, f.x.targets.get (k), NIL, FALSE, NIL);
      cg.set_label (next);
    END;
    IF f.x.returns
      THEN Leave (out, NIL, NIL, TRUE, NIL);
      ELSE cg.abort (M3CG.RuntimeError.UnhandledException);
    END;
  END EndFinally;

(* Go to 'skip' unless e's selector is code. *)
PROCEDURE TestSel (e: EHScope;  code: INTEGER;  skip: M3CG.Label) =
  BEGIN
    cg.load (e.sel, 0, Int, Int);
    PushInt (code);
    cg.if_compare (Int, M3CG.CompareOp.NE, skip, M3CG.Maybe);
  END TestSel;

(* A call: an invoke naming the landing pad if the code is protected. *)
PROCEDURE CallDirect (q: M3CG.Proc;  t: M3CG.Type) =
  BEGIN
    IF curPad = M3CG.No_label THEN
      cg.call_direct (q, t);
    ELSE
      VAR next := cg.next_label ();
      BEGIN
        cg.invoke_direct (q, t, next, curPad);
        cg.set_label (next);
      END;
    END;
  END CallDirect;

(* The M3CG calling convention for c (B58): __stdcall for WinAPI where the
   target has it (32-bit Windows), else the target's default. *)
PROCEDURE Conv (c: MSIR.CallingConvention): Target.CallingConvention =
  VAR t: Target.CallingConvention;
  BEGIN
    IF c = MSIR.CallingConvention.WinAPI THEN
      t := Target.FindConvention ("WINAPI");
      IF t # NIL THEN RETURN t END;
    END;
    RETURN Target.DefaultCall;
  END Conv;

PROCEDURE CallIndirect (t: M3CG.Type;  cc: Target.CallingConvention) =
  BEGIN
    IF curPad = M3CG.No_label THEN
      cg.call_indirect (t, cc);
    ELSE
      VAR next := cg.next_label ();
      BEGIN
        cg.invoke_indirect (t, cc, next, curPad);
        cg.set_label (next);
      END;
    END;
  END CallIndirect;

(*------------------------------------------------- expression trees (B59) *)

(* Giving every SSA value its own local made frames several times the CG
   walk's (Builder.GetLibraries.Recurse: 1.6 KB against 144 bytes), enough
   to overflow Windows' 1 MB stack, and the C 2.3 times as large.  So a
   value used once, later in its own block, by an operand its user's
   lowering pushes exactly once, is not given a local: its instruction is
   generated where the user pushes it, leaving the value on the M3CG
   stack, as the CG walk's expression trees do.  Moving the instruction is
   safe because it is pure (Deferrable) and nothing between its place and
   where it is now generated has a side effect (Pure). *)

CONST
  DeferrableOps = SET OF Op {
    Op.Load, Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.OpenArraySize,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IRotL, Op.IRotR,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound, Op.ICmp, Op.FCmp, Op.SetMember,
    Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc, Op.ZExt, Op.SExt, Op.INarrow,
    Op.Convert };
  (* no side effect: may lie between a deferred value and its user *)
  PureOps = DeferrableOps + SET OF Op {
    Op.Alloca, Op.OpenArrayElemAddr, Op.Select };
  (* users whose lowering pushes operands 0 and 1 once each *)
  BinaryUsers = SET OF Op {
    Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IRotL, Op.IRotR,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.ICmp, Op.FCmp, Op.SetMember };
  (* users whose lowering pushes operand 0 once *)
  UnaryUsers = SET OF Op {
    Op.PtrAdd, Op.FieldAddr, Op.OpenArraySize, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound, Op.SIToFP, Op.FPToSI,
    Op.FPExt, Op.FPTrunc, Op.ZExt, Op.SExt, Op.INarrow, Op.Convert,
    Op.CondBr, Op.Select };
  RoundOps = SET OF Op { Op.FPFloor, Op.FPCeil, Op.FPRound };

(* Is i's result one that can be built at its use? *)
PROCEDURE Deferrable (i: MSIR.Insn): BOOLEAN =
  VAR res := MSIR.InsnResult (i);  t: MSIR.T;
  BEGIN
    IF res = NIL OR NOT MSIR.InsnOp (i) IN DeferrableOps THEN RETURN FALSE END;
    t := MSIR.ValueType (res);
    (* Not a value wider than a word (LONGINT on a 32-bit target): the
       integrated back end keeps those in register pairs, and chains of them
       left on its stack leak a register (SimFP.Times on I386_NT, B61). *)
    IF IsInt (t) AND IntBits (t) > Target.Word.size THEN RETURN FALSE END;
    (* Not a comparison of sets wider than a word: the integrated back end
       makes set_compare a call (memcmp, set_lt, ...), which clobbers what
       its users have already left on the M3CG stack, as a second
       set_compare clobbered the first in (a + b = b) AND (a # b), a < b
       (p053 on I386_NT, B65).  The CG walk never leaves a value on the
       stack across a call; the other ops the integrated back end makes
       calls (set union and friends, copy_n, 64-bit multiply, divide and
       shifts on a 32-bit target) are aggregates or wider than a word, so
       never deferred anyway. *)
    IF MSIR.InsnOp (i) = Op.ICmp
       AND IsWideSet (MSIR.ValueType (MSIR.InsnOperand (i, 0))) THEN
      RETURN FALSE;
    END;
    RETURN NOT IsAgg (t) AND NOT IsOddInt (t);
  END Deferrable;

(* An aggregate's load is not otherwise deferred: its lowering copies the
   value into a local of its own, as the user's lowering expects.  But
   where its only use is as the value a Store in the same block stores,
   and only pure instructions lie between them, nothing can write the
   source in between, so the Store copies straight from the source: one
   copy, not two (s := F (x), whose result is loaded from the caller's
   temporary, and a record assignment a := b).  The CG walk copied so too,
   with overlap FALSE: two aggregates of one type overlap only if they are
   the same variable or through unsafe code. *)
PROCEDURE AggLoad (i: MSIR.Insn): BOOLEAN =
  VAR res := MSIR.InsnResult (i);
  BEGIN
    RETURN MSIR.InsnOp (i) = Op.Load AND res # NIL
       AND MSIR.ValueName (res) # NIL AND IsAgg (MSIR.ValueType (res));
  END AggLoad;

(* An atomic load of a scalar no wider than a word can be generated where its
   value is used, if no other load comes before that (LoadsBetween): they may
   not go ahead of it. *)
PROCEDURE ScalarAtomicLoad (i: MSIR.Insn): BOOLEAN =
  VAR res := MSIR.InsnResult (i);  t: MSIR.T;
  BEGIN
    IF MSIR.InsnOp (i) # Op.AtomicLoad OR MSIR.ValueName (res) = NIL THEN
      RETURN FALSE;
    END;
    t := MSIR.ValueType (res);
    IF IsInt (t) AND IntBits (t) > Target.Word.size THEN RETURN FALSE END;
    RETURN NOT IsAgg (t) AND NOT IsOddInt (t);
  END ScalarAtomicLoad;

(* Does one of b's instructions strictly between j and e load? *)
PROCEDURE LoadsBetween (b: MSIR.Block;  j, e: INTEGER): BOOLEAN =
  BEGIN
    FOR k := j + 1 TO e - 1 DO
      IF MSIR.InsnOp (MSIR.BlockInsn (b, k))
           IN SET OF Op {Op.Load, Op.OpenArraySize, Op.OpenArrayElemAddr} THEN
        RETURN TRUE;
      END;
    END;
    RETURN FALSE;
  END LoadsBetween;

(* Is u a Store, and operand k the value it stores? *)
PROCEDURE StoredBy (u: MSIR.Insn;  k: INTEGER): BOOLEAN =
  BEGIN
    RETURN MSIR.InsnOp (u) = Op.Store AND k = 0;
  END StoredBy;

(* Does u's lowering push its operand k exactly once? *)
PROCEDURE PushesOnce (u: MSIR.Insn;  k: INTEGER;  raises: BOOLEAN): BOOLEAN =
  VAR op := MSIR.InsnOp (u);  rt: MSIR.T := NIL;
  BEGIN
    IF MSIR.InsnResult (u) # NIL THEN rt := MSIR.ValueType (MSIR.InsnResult (u)) END;
    IF op IN BinaryUsers THEN RETURN k <= 1 END;
    IF op IN UnaryUsers THEN RETURN k = 0 END;
    CASE op OF
    | Op.Load => RETURN k = 0 AND NOT IsOddInt (rt);
    | Op.Store =>
        RETURN k <= 1
           AND NOT IsOddInt (MSIR.ValueType (MSIR.InsnOperand (u, 0)));
    | Op.GcStore =>
        (* as Store; operand 2, the object for the write barrier, may be
           pushed more than once *)
        RETURN k <= 1
           AND NOT IsOddInt (MSIR.ValueType (MSIR.InsnOperand (u, 0)));
    | Op.SubscriptCheck => RETURN k <= 1;  (* GenCheck *)
    | Op.NilCheck, Op.RangeCheck => RETURN k = 0;
    | Op.OpenArrayElemAddr => RETURN k >= 1;
    | Op.Ret => RETURN k = 0 AND NOT raises;  (* after PopRaisesFrame *)
    | Op.Call => RETURN MemOp (MSIR.InsnCallee (u)) = Mem.None;
    | Op.CallIndirect => RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END PushesOnce;

(* Calls.  A call is impure, so it is never moved; but where nothing is
   generated between it and the first push of its only user, which pushes
   its result first, generating the call there is the same as generating it
   in place, and its result is left on the M3CG stack instead of going
   through a temporary, as the CG walk leaves f () in f () + 1 or
   x := f ().  Only then: if the user pushed something else first, a call
   would clobber it in the integrated back end (B65), and the CG walk
   never leaves a value on the stack across a call. *)

(* The operand u's lowering pushes first, before it generates anything
   else, or -1.  Each case is checked against u's lowering in GenInsn. *)
PROCEDURE FirstPushed (u: MSIR.Insn;  raises: BOOLEAN): INTEGER =
  VAR op := MSIR.InsnOp (u);  t: MSIR.T;
  BEGIN
    CASE op OF
    | Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
      Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr,
      Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs, Op.ICmp,
      Op.PtrAddDyn, Op.ArrayElemAddr, Op.PtrAdd, Op.FieldAddr, Op.OpenArraySize,
      Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc, Op.ZExt, Op.SExt,
      Op.INarrow, Op.Convert, Op.CondBr, Op.Select =>
        RETURN 0;
    | Op.FCmp =>
        (* a < b and a <= b push b first *)
        IF MSIR.InsnFCmpPred (u) IN SET OF MSIR.FCmpPred {
             MSIR.FCmpPred.OLt, MSIR.FCmpPred.OLe} THEN RETURN 1 END;
        RETURN 0;
    | Op.Load =>
        t := MSIR.ValueType (MSIR.InsnResult (u));
        IF IsAgg (t) OR IsOddInt (t) THEN RETURN -1 END;
        RETURN 0;  (* the address; a local's is not an operand *)
    | Op.Store =>
        t := MSIR.ValueType (MSIR.InsnOperand (u, 0));
        IF IsOddInt (t) THEN RETURN -1 END;
        IF IsAgg (t) THEN
          IF MSIR.GetValueKind (MSIR.InsnOperand (u, 0)) IN SET OF ValueKind {
               ValueKind.ConstNil, ValueKind.ConstStruct,
               ValueKind.ConstAggArray } THEN RETURN -1 END;
          RETURN 1;
        END;
        (* into a local, or a part of one: its address is not pushed *)
        IF LocalAddrOperand (u) = 1 THEN RETURN 0 END;
        RETURN 1;
    | Op.Ret =>
        (* not after PopRaisesFrame, nor an aggregate's result address *)
        IF raises OR MSIR.InsnOperandCount (u) = 0 THEN RETURN -1 END;
        IF IsAgg (MSIR.ValueType (MSIR.InsnOperand (u, 0))) THEN RETURN -1 END;
        RETURN 0;
    ELSE RETURN -1;
    END;
  END FirstPushed;

(* Is i a call whose scalar result could be left on the stack? *)
PROCEDURE CallTree (i: MSIR.Insn): BOOLEAN =
  VAR res := MSIR.InsnResult (i);  t: MSIR.T;
  BEGIN
    IF res = NIL OR MSIR.ValueName (res) = NIL THEN RETURN FALSE END;
    CASE MSIR.InsnOp (i) OF
    | Op.Call =>
        IF MemOp (MSIR.InsnCallee (i)) # Mem.None
           OR HasAggResult (MSIR.InsnCallee (i)) THEN RETURN FALSE END;
    | Op.CallIndirect =>
    ELSE RETURN FALSE;
    END;
    t := MSIR.ValueType (res);
    (* as Deferrable: not wider than a word, nor an aggregate or odd size *)
    IF IsInt (t) AND IntBits (t) > Target.Word.size THEN RETURN FALSE END;
    RETURN NOT IsAgg (t) AND NOT IsOddInt (t);
  END CallTree;

(* Are b's calls made as invokes, with a label after each?  The label may
   not come between a value left on the stack and its user.  Under a RAISES
   check (StartRaises) every call is. *)
PROCEDURE Invokes (b: MSIR.Block): BOOLEAN =
  VAR s := MSIR.BlockScope (b);
  BEGIN
    IF exFrame THEN RETURN FALSE END;
    WHILE s # NIL DO
      IF IsProtected (s) THEN RETURN TRUE END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN MSIR.ProcChecksRaises (curProc);
  END Invokes;

TYPE Use = REF RECORD n := 0;  blk: MSIR.Block := NIL;  idx, k := -1 END;

(* An open array's size and its elements' address are read from its dope.  If
   the dope was loaded from where it never changes -- a parameter's dope, or
   the one that starts an open array on the heap -- take the dope's address
   instead, as the CG walk does.  A load left without uses is not generated
   (ChooseDeferred); otherwise it would copy the whole dope to a temporary
   at each use of the array.  A dope in the procedure's own frame is copied:
   the next turn of a loop may write it again before the value is used. *)
PROCEDURE ReadDopesInPlace (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i, d: MSIR.Insn;  v, a: MSIR.Value;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        IF MSIR.InsnOp (i) IN SET OF Op {Op.OpenArraySize, Op.OpenArrayElemAddr} THEN
          v := MSIR.InsnOperand (i, 0);  d := MSIR.ValueDefInsn (v);
          IF d # NIL AND MSIR.InsnOp (d) = Op.Load THEN
            a := MSIR.InsnOperand (d, 0);
            IF FixedDope (a) THEN MSIR.InsnSetUse (i, 0, a) END;
          END;
        END;
      END;
    END;
  END ReadDopesInPlace;

(* Is a the address of a dope that nothing writes while p can use a? *)
PROCEDURE FixedDope (a: MSIR.Value): BOOLEAN =
  VAR d := MSIR.ValueDefInsn (a);  t := MSIR.ValueType (a);
  BEGIN
    IF NOT IsPtr (t) OR MSIR.EltType (t) = NIL
       OR MSIR.Kind (MSIR.EltType (t)) # TypeKind.OpenArray THEN
      RETURN FALSE;
    END;
    IF d = NIL THEN RETURN MSIR.GetValueKind (a) = ValueKind.Param END;
    (* a reference, traced or not, in a variable *)
    RETURN MSIR.InsnOp (d) = Op.Load;
  END FixedDope;

(* Choose p's deferred values (into deferred). *)
PROCEDURE ChooseDeferred (p: MSIR.Proc) =
  VAR
    uses := NEW (TextRefTbl.Default).init ();
    defBlk := NEW (TextRefTbl.Default).init ();
    raises := exFrame AND MSIR.ProcChecksRaises (p);
    b: MSIR.Block;  i: MSIR.Insn;  r: REFANY;  u: Use;  local: INTEGER;

  PROCEDURE Note (v: MSIR.Value;  j, k: INTEGER) =
    (* a use of v by b's instruction j, operand k (-1: not an operand) *)
    BEGIN
      IF v = NIL OR MSIR.ValueDefInsn (v) = NIL THEN RETURN END;
      IF stats AND defBlk.get (MSIR.ValueName (v), r) AND r # b THEN
        EVAL crossBlk.put (MSIR.ValueName (v), r);
      END;
      IF uses.get (MSIR.ValueName (v), r) THEN u := r
      ELSE u := NEW (Use);  EVAL uses.put (MSIR.ValueName (v), u);
      END;
      INC (u.n);  u.blk := b;  u.idx := j;  u.k := k;
    END Note;

  BEGIN
    deferred := NEW (TextRefTbl.Default).init ();
    dead := NEW (TextRefTbl.Default).init ();
    unused := NEW (TextRefTbl.Default).init ();
    blockTemp := NIL;  freeAfter := NIL;
    FindRuns (p);
    IF noTrees THEN RETURN END;  (* @M3nomsirtrees: every value a local *)
    IF stats THEN
      crossBlk := NEW (TextRefTbl.Default).init ();
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          VAR res := MSIR.InsnResult (MSIR.BlockInsn (b, j));
          BEGIN
            IF res # NIL AND MSIR.ValueName (res) # NIL THEN
              EVAL defBlk.put (MSIR.ValueName (res), b);
            END;
          END;
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        local := LocalAddrOperand (i);
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          (* not the address of an access to a part of a local: unread *)
          IF k # local THEN Note (MSIR.InsnOperand (i, k), j, k) END;
        END;
        IF MSIR.InsnOp (i) IN SET OF Op {Op.Br, Op.CondBr, Op.UnwindTo} THEN
          FOR t := 0 TO ORD (MSIR.InsnOp (i) = Op.CondBr) DO
            FOR a := 0 TO MSIR.InsnBrArgCount (i, t) - 1 DO
              Note (MSIR.InsnBrArg (i, t, a), j, -1);
            END;
          END;
        END;
      END;
    END;
    (* A pure instruction whose result nothing uses is not generated, and
       its operands lose that use; to a fixed point.  A value that loses a
       use is not deferred (u.blk := NIL): the use Note recorded may be the
       one that has gone. *)
    VAR changed := NOT noDead;  res: MSIR.Value;
    BEGIN
      WHILE changed DO
        changed := FALSE;
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
            i := MSIR.BlockInsn (b, j);
            res := MSIR.InsnResult (i);
            IF res # NIL AND MSIR.ValueName (res) # NIL
               AND MSIR.InsnOp (i) IN PureOps AND MSIR.InsnOp (i) # Op.Alloca
               AND NOT dead.get (MSIR.ValueName (res), r)
               AND (NOT uses.get (MSIR.ValueName (res), r)
                    OR NARROW (r, Use).n = 0) THEN
              EVAL dead.put (MSIR.ValueName (res), i);
              changed := TRUE;
              local := LocalAddrOperand (i);
              FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
                VAR v := MSIR.InsnOperand (i, k);
                BEGIN
                  IF k # local AND v # NIL AND MSIR.ValueName (v) # NIL
                     AND uses.get (MSIR.ValueName (v), r) THEN
                    u := r;  DEC (u.n);  u.blk := NIL;
                  END;
                END;
              END;
            END;
          END;
        END;
      END;
      (* the results nothing uses of the instructions that are generated
         for their effect: Def pops them. *)
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, j);
          res := MSIR.InsnResult (i);
          IF NOT noDead AND res # NIL AND MSIR.ValueName (res) # NIL
             AND MSIR.InsnOp (i) # Op.Alloca
             AND NOT dead.get (MSIR.ValueName (res), r)
             AND (NOT uses.get (MSIR.ValueName (res), r)
                  OR NARROW (r, Use).n = 0) THEN
            EVAL unused.put (MSIR.ValueName (res), i);
          END;
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      VAR n := MSIR.BlockInsnCount (b);
          at := NEW (REF ARRAY OF INTEGER, n);   (* where each is generated *)
          impure := NEW (REF ARRAY OF INTEGER, n + 1);  (* impure ones before *)
          calls := NOT noCalls AND NOT Invokes (b);
      BEGIN
        impure[0] := 0;
        FOR j := 0 TO n - 1 DO
          at[j] := j;
          impure[j + 1] := impure[j]
            + ORD (NOT MSIR.InsnOp (MSIR.BlockInsn (b, j)) IN PureOps);
        END;
        FOR j := n - 1 TO 0 BY -1 DO
          i := MSIR.BlockInsn (b, j);
          IF (Deferrable (i) OR AggLoad (i) OR ScalarAtomicLoad (i))
             AND uses.get (MSIR.ValueName (MSIR.InsnResult (i)), r) THEN
            u := r;
            IF u.n = 1 AND u.blk = b AND u.idx > j AND u.k >= 0
               AND (NOT AggLoad (i) OR StoredBy (MSIR.BlockInsn (b, u.idx), u.k))
               AND (NOT MSIR.InsnOp (i) IN RoundOps
                    OR MSIR.InsnOp (MSIR.BlockInsn (b, u.idx)) = Op.FPToSI)
                   (* otherwise its code has a branch: GenRound *)
               AND PushesOnce (MSIR.BlockInsn (b, u.idx), u.k, raises) THEN
              VAR e := at[u.idx];  (* where i would now be generated *)
              BEGIN
                (* nothing impure strictly between j and e *)
                IF impure[e] - impure[j + 1] = 0
                   AND (NOT ScalarAtomicLoad (i) OR NOT LoadsBetween (b, j, e)) THEN
                  at[j] := e;
                  EVAL deferred.put (MSIR.ValueName (MSIR.InsnResult (i)), i);
                END;
              END;
            END;
          ELSIF calls AND CallTree (i)
             AND uses.get (MSIR.ValueName (MSIR.InsnResult (i)), r) THEN
            u := r;
            (* Its user is generated in place (at[u.idx] = u.idx) and pushes
               it first, and every instruction between them is generated
               after the user's first push or not at all.  at[j] stays j:
               the call's own operands are generated where it always was,
               before anything after it. *)
            IF u.n = 1 AND u.blk = b AND u.idx > j AND u.k >= 0
               AND at[u.idx] = u.idx
               AND FirstPushed (MSIR.BlockInsn (b, u.idx), raises) = u.k
               AND PushesOnce (MSIR.BlockInsn (b, u.idx), u.k, raises) THEN
              VAR ok := TRUE;  x: MSIR.Insn;
              BEGIN
                FOR m := j + 1 TO u.idx - 1 DO
                  x := MSIR.BlockInsn (b, m);
                  IF at[m] < u.idx AND MSIR.InsnOp (x) # Op.Alloca
                     AND NOT IsDead (MSIR.InsnResult (x)) THEN
                    ok := FALSE;
                  END;
                END;
                IF ok THEN
                  EVAL deferred.put (MSIR.ValueName (MSIR.InsnResult (i)), i);
                END;
              END;
            END;
          END;
        END;
      END;
    END;
    IF NOT noFree THEN PlanFrees (p, uses) END;
    IF stats THEN
      (* why each value that is neither deferred, dead nor unused is not
         left on the stack *)
      whyTemp := NEW (TextRefTbl.Default).init ();
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, j);
          VAR res := MSIR.InsnResult (i);  op: TEXT;  why: TEXT;
          BEGIN
            IF res # NIL AND MSIR.ValueName (res) # NIL
               AND MSIR.InsnOp (i) # Op.Alloca
               AND NOT deferred.get (MSIR.ValueName (res), r)
               AND NOT dead.get (MSIR.ValueName (res), r)
               AND NOT unused.get (MSIR.ValueName (res), r) THEN
              op := MSIRPrinter.OpText (MSIR.InsnOp (i));
              IF NOT MSIR.InsnOp (i) IN DeferrableOps THEN
                why := "op is not deferrable | " & op;
              ELSIF NOT Deferrable (i) THEN
                why := "type is not deferrable | " & op;
              ELSIF NOT uses.get (MSIR.ValueName (res), r) THEN
                why := "no recorded use | " & op;
              ELSE
                u := r;
                IF u.n = 2 THEN why := "two uses | " & op;
                ELSIF u.n > 2 THEN why := "three or more uses | " & op;
                ELSIF u.blk = NIL THEN why := "lost a use to a dead user | " & op;
                ELSIF u.blk # b THEN why := "one use, in another block | " & op;
                ELSIF u.k < 0 THEN why := "one use, as a branch argument | " & op;
                ELSIF NOT PushesOnce (MSIR.BlockInsn (b, u.idx), u.k, raises) THEN
                  why := "one use, by " & MSIRPrinter.OpText (MSIR.InsnOp (
                           MSIR.BlockInsn (b, u.idx))) & " (operand not pushed once) | " & op;
                ELSE why := "one use, past an impure instruction | " & op;
                END;
              END;
              EVAL whyTemp.put (MSIR.ValueName (res), why);
            END;
          END;
        END;
      END;
    END;
  END ChooseDeferred;

(* Temporaries that can be shared.  An SSA value whose every reader
   is in the block that defines it lives only while that block's code is
   generated, which is contiguous (each block is placed once), so its
   temporary is a shared slot, given back once the instruction that reads
   it last is generated (slot reuse, above).  "Last" is in the order of
   generation: a deferred instruction is generated inside its user's, so
   its reads count as its outermost user's.  At that point nothing generated from the
   value is left on the M3CG stack: a call left there for its user (a call
   tree) has been made, and its operands with it.  An aggregate's readers
   use its address only while they are generated: Store, Load, Ret and the
   set operations copy or combine it, and a call passes a VALUE aggregate's
   address to a callee that copies it on entry.  A value read in another
   block and a block parameter keep a local of their own. *)

TYPE DefAt = REF RECORD
       blk, def : INTEGER;             (* where it is defined *)
       lastBlk, last := -1;            (* and read last *)
       cross := FALSE;                 (* read outside its run *)
     END;

(* Find p's runs (into inRun).  A run is a sequence of blocks generated one
   after the other that is entered only at its first, and inside which every
   branch goes forward: a check or a read barrier in straight-line code makes
   one, and so does an IF.  Control passes through a run's blocks in the
   order they are generated, leaving some out, so what holds for the
   temporaries of a block's straight-line code holds for a run's. *)
PROCEDURE FindRuns (p: MSIR.Proc) =
  VAR
    n := MSIR.ProcBlockCount (p);
    index := NEW (TextIntTbl.Default).init (n);
    (* the first and last blocks that branch to each *)
    lo := NEW (REF ARRAY OF INTEGER, n);
    hi := NEW (REF ARRAY OF INTEGER, n);
    head := 0;  b: MSIR.Block;  s: MSIR.Scope;  to: REF ARRAY OF MSIR.Block;

  PROCEDURE Edge (from: INTEGER;  to: MSIR.Block) =
    VAR k: INTEGER;
    BEGIN
      IF to # NIL AND index.get (MSIR.BlockLabel (to), k) THEN
        lo[k] := MIN (lo[k], from);  hi[k] := MAX (hi[k], from);
      END;
    END Edge;

  PROCEDURE Follows (k: INTEGER;  s: MSIR.Scope): BOOLEAN =
    (* Is block k, of scope s as block k-1 is, generated right after it?
       Not if block k-1 is the entry of a protected scope, which PlaceChild
       generates first, and there are blocks of s before it. *)
    BEGIN
      IF MSIR.ScopeEntry (s) = MSIR.ProcBlock (p, k - 1) AND IsProtected (s) THEN
        FOR j := 0 TO k - 2 DO
          IF MSIR.ScopeIsAncestor (s, MSIR.BlockScope (MSIR.ProcBlock (p, j))) THEN
            RETURN FALSE;
          END;
        END;
      END;
      RETURN TRUE;
    END Follows;

  BEGIN
    inRun := NEW (REF ARRAY OF BOOLEAN, n + 1);
    FOR k := 0 TO n - 1 DO
      EVAL index.put (MSIR.BlockLabel (MSIR.ProcBlock (p, k)), k);
      inRun[k] := FALSE;  lo[k] := n;  hi[k] := -1;
    END;
    inRun[n] := FALSE;
    IF noRuns THEN RETURN END;  (* @M3nomsirruns *)
    FOR k := 0 TO n - 1 DO
      b := MSIR.ProcBlock (p, k);
      to := MSIR.BlockTargets (b);
      FOR t := 0 TO LAST (to^) DO Edge (k, to[t]) END;
    END;
    FOR k := 1 TO n - 1 DO
      b := MSIR.ProcBlock (p, k);  s := MSIR.BlockScope (b);
      (* of one scope with the block before, and generated right after it;
         and entered only from the run so far *)
      inRun[k] := lo[k] >= head AND lo[k] < k AND hi[k] < k
                  AND s = MSIR.BlockScope (MSIR.ProcBlock (p, k - 1))
                  AND (s = NIL OR MSIR.ScopeParent (s) = NIL
                       OR MSIR.ScopeEntry (s) # b AND Follows (k, s));
      IF NOT inRun[k] THEN head := k END;
    END;
  END FindRuns;

PROCEDURE PlanFrees (p: MSIR.Proc;  uses: TextRefTbl.T) =
  VAR
    defs := NEW (TextRefTbl.Default).init ();
    b: MSIR.Block;  i: MSIR.Insn;  r: REFANY;  res: MSIR.Value;
    genAt: REF ARRAY OF INTEGER;  local: INTEGER;
    run := NEW (REF ARRAY OF INTEGER, MSIR.ProcBlockCount (p));

  PROCEDURE Read (v: MSIR.Value;  bi, g: INTEGER) =
    VAR r: REFANY;  d: DefAt;
    BEGIN
      IF v = NIL OR MSIR.ValueDefInsn (v) = NIL OR MSIR.ValueName (v) = NIL
         OR NOT defs.get (MSIR.ValueName (v), r) THEN RETURN END;
      d := r;
      IF run[d.blk] # run[bi] OR bi < d.blk THEN d.cross := TRUE;
      ELSIF bi > d.lastBlk THEN d.lastBlk := bi;  d.last := g;
      ELSIF bi = d.lastBlk THEN d.last := MAX (d.last, g);
      END;
    END Read;

  BEGIN
    FOR k := 0 TO LAST (run^) DO  (* the index of its run's first block *)
      IF inRun[k] THEN run[k] := run[k - 1] ELSE run[k] := k END;
    END;
    blockTemp := NEW (TextRefTbl.Default).init ();
    freeAfter := NEW (REF ARRAY OF REF ARRAY OF FreeList,
                      MSIR.ProcBlockCount (p));
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      freeAfter[bi] := NEW (REF ARRAY OF FreeList, MSIR.BlockInsnCount (b));
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        freeAfter[bi][j] := NIL;
        i := MSIR.BlockInsn (b, j);
        res := MSIR.InsnResult (i);
        IF res # NIL AND MSIR.ValueName (res) # NIL
           AND MSIR.InsnOp (i) # Op.Alloca THEN
          EVAL defs.put (MSIR.ValueName (res), NEW (DefAt, blk := bi, def := j));
        END;
      END;
    END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      (* genAt[j]: the instruction inside whose generation j's is *)
      genAt := NEW (REF ARRAY OF INTEGER, MSIR.BlockInsnCount (b));
      FOR j := MSIR.BlockInsnCount (b) - 1 TO 0 BY -1 DO
        i := MSIR.BlockInsn (b, j);
        res := MSIR.InsnResult (i);
        genAt[j] := j;
        IF res # NIL AND MSIR.ValueName (res) # NIL
           AND deferred.get (MSIR.ValueName (res), r)
           AND uses.get (MSIR.ValueName (res), r) THEN
          WITH u = NARROW (r, Use) DO
            <* ASSERT u.idx > j *>  (* its one user, later in b *)
            genAt[j] := genAt[u.idx];
          END;
        END;
      END;
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        local := LocalAddrOperand (i);
        FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
          IF k # local THEN Read (MSIR.InsnOperand (i, k), bi, genAt[j]) END;
        END;
        IF MSIR.InsnOp (i) IN SET OF Op {Op.Br, Op.CondBr, Op.UnwindTo} THEN
          FOR t := 0 TO ORD (MSIR.InsnOp (i) = Op.CondBr) DO
            FOR a := 0 TO MSIR.InsnBrArgCount (i, t) - 1 DO
              Read (MSIR.InsnBrArg (i, t, a), bi, genAt[j]);
            END;
          END;
        END;
      END;
    END;
    VAR it := defs.iterate ();  name: TEXT;
    BEGIN
      WHILE it.next (name, r) DO
        WITH d = NARROW (r, DefAt) DO
          (* a value nothing reads lives only while its own instruction is
             generated *)
          IF NOT d.cross AND d.last < 0 THEN
            d.lastBlk := d.blk;  d.last := d.def;
          END;
          IF NOT d.cross THEN
            EVAL blockTemp.put (name, d);
            freeAfter[d.lastBlk][d.last] :=
              NEW (FreeList, name := name, next := freeAfter[d.lastBlk][d.last]);
          END;
        END;
      END;
    END;
  END PlanFrees;

(* The locals of the values that live across blocks, declared before any
   code, as the CG walk declares a block's locals at its start.  A local
   lives for the whole body (M3CG_Ops.declare_local), but the integrated
   back end gives one declared in the body the slot of any temp freed
   before it, as if nothing earlier could run again while the local is
   live.  That holds for the CG walk's structured code, not for blocks
   placed in any order: a block-local temp freed in a block placed earlier
   that runs while the local is live (a loop) overwrites it (QScanner.Init
   on I386_NT, CI 47252492340).  Declared first, no local shares a slot
   with a temp.  (MSIRToM3CG no longer frees a temp: its shared slots are
   locals too.)  These are the values Def gives a local: block parameters
   and named results that are not dead, deferred, unused, allocas or
   block-local. *)
PROCEDURE DeclareCrossBlock (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  r: REFANY;

  PROCEDURE Declare (v: MSIR.Value) =
    VAR name: TEXT;
    BEGIN
      IF v = NIL THEN RETURN END;
      name := MSIR.ValueName (v);
      IF name = NIL OR MSIR.ValueType (v) = NIL
         OR MSIR.Kind (MSIR.ValueType (v)) = TypeKind.Void
         OR IsDead (v) OR IsDeferred (v) OR blockTemp.get (name, r)
         OR (unused # NIL AND unused.get (name, r)) THEN
        RETURN;
      END;
      EVAL Loc0 (v);
    END Declare;

  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
        Declare (MSIR.BlockParamValue (b, k));
      END;
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        IF MSIR.InsnOp (i) # Op.Alloca THEN Declare (MSIR.InsnResult (i)) END;
      END;
    END;
  END DeclareCrossBlock;

(* b's instruction j, i, has been generated (or skipped).  Give back the
   slots of the values it was the last to read, and the scratch slots of
   the code generated since the last instruction generated in place.  Not
   after a deferred instruction (B59), nor a call left on the M3CG stack for
   its user: the code that reads its scratch is still on the stack, and a
   back end may not have emitted it yet (M3C keeps an expression as text
   until a statement takes it), so it goes back after the outermost user;
   nor after a dead one, generated not at all, between a call tree and its
   user. *)
PROCEDURE FreeTemps (bi, j: INTEGER;  i: MSIR.Insn) =
  VAR f: FreeList;  r: REFANY;  res := MSIR.InsnResult (i);
  BEGIN
    IF freeAfter # NIL THEN
      f := freeAfter[bi][j];
      WHILE f # NIL DO
        IF vals.get (f.name, r) THEN
          WITH l = NARROW (r, ValLoc) DO
            IF l.pool # NIL AND l.var # NIL THEN
              Give (l.pool, l.var);
              l.var := NIL;
            END;
          END;
        END;
        f := f.next;
      END;
    END;
    IF NOT IsDeferred (res) AND NOT IsDead (res) THEN
      WHILE insnTemps.size () > 0 DO
        WITH h = NARROW (insnTemps.remhi (), Held) DO Give (h.pool, h.v) END;
      END;
    END;
  END FreeTemps;

(* @M3msircgstats: a temporary has been made for v.  Count it under the
   reason ChooseDeferred recorded, or as a block parameter. *)
PROCEDURE CountTemp (v: MSIR.Value;  agg: BOOLEAN) =
  VAR r: REFANY;  why: TEXT;  n: REF INTEGER;
  BEGIN
    IF whyTemp # NIL AND whyTemp.get (MSIR.ValueName (v), r) THEN why := r;
    ELSIF MSIR.ValueDefInsn (v) = NIL THEN why := "block parameter";
    ELSE why := "other | " & MSIRPrinter.OpText (MSIR.InsnOp (MSIR.ValueDefInsn (v)));
    END;
    IF agg THEN why := "aggregate | " & why END;
    IF MSIR.ValueDefInsn (v) = NIL
       OR crossBlk # NIL AND crossBlk.get (MSIR.ValueName (v), r) THEN
      why := "cross-block | " & why;
    ELSE
      why := "block-local | " & why;
    END;
    IF statTbl.get (why, r) THEN n := r ELSE n := NEW (REF INTEGER);  n^ := 0;  EVAL statTbl.put (why, n) END;
    INC (n^);
  END CountTemp;

(* The counts so far, most frequent first, to the file @M3msircgstats names
   (msircg-stats.txt in the build directory if it names none). *)
PROCEDURE DumpStats () =
  VAR path := RTParams.Value ("msircgstats");  wr: Wr.T;
      it := statTbl.iterate ();  k: TEXT;  r: REFANY;
      lines := NEW (TextSeq.T).init ();  a: REF ARRAY OF TEXT;  total := 0;
  BEGIN
    IF path = NIL OR Text.Length (path) = 0 THEN path := "msircg-stats.txt" END;
    WHILE it.next (k, r) DO
      lines.addhi (Fmt.Pad (Fmt.Int (NARROW (r, REF INTEGER)^), 8) & "  " & k);
      INC (total, NARROW (r, REF INTEGER)^);
    END;
    a := NEW (REF ARRAY OF TEXT, lines.size ());
    FOR i := 0 TO LAST (a^) DO a[i] := lines.get (i) END;
    TextArraySort.Sort (a^);
    TRY
      wr := FileWr.Open (path);
      Wr.PutText (wr, Fmt.Pad (Fmt.Int (total), 8) & "  TOTAL temporaries\n");
      FOR i := LAST (a^) TO 0 BY -1 DO Wr.PutText (wr, a[i] & "\n") END;
      Wr.Close (wr);
    EXCEPT OSError.E, Wr.Failure, Thread.Alerted => (* statistics only *)
    END;
  END DumpStats;

(* Is v the result of a pure instruction that nothing uses, which is
   therefore not generated? *)
PROCEDURE IsDead (v: MSIR.Value): BOOLEAN =
  VAR r: REFANY;
  BEGIN
    RETURN dead # NIL AND v # NIL AND MSIR.ValueName (v) # NIL
       AND dead.get (MSIR.ValueName (v), r);
  END IsDead;

PROCEDURE IsDeferred (v: MSIR.Value): BOOLEAN =
  VAR r: REFANY;
  BEGIN
    RETURN deferred # NIL AND v # NIL AND MSIR.ValueName (v) # NIL
       AND deferred.get (MSIR.ValueName (v), r);
  END IsDeferred;

(* Is v the deferred value being built?  By name: an operand may be a
   retyped copy of the instruction's result (MSIR.RetypeValue). *)
PROCEDURE Inlining (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL AND inlineVal # NIL
       AND Text.Equal (MSIR.ValueName (v), MSIR.ValueName (inlineVal));
  END Inlining;

(*------------------------------------------------ type declarations (B52) *)

(* M3CG's type declarations (declare_record, declare_enum, ...), which M3C
   turns into C types and debug information, rebuilt from MSIR's debug
   types: those of every local and parameter, and the types they reach.  A
   type is declared only if it can be described completely, so that M3C
   never meets a typeid it does not know: a record whose fields all can, an
   array whose element can, a named type whose base can; a REF always, but
   as a pointer to ADDRESS if its target cannot.  A variable gets its
   type's UID only if the type's size is the variable's. *)

TYPE TInfo = REF RECORD
  d: MSIR.DbgT;
  uid := 0;                 (* the declared typeid; 0: none *)
  ok := TRUE;               (* can be declared *)
  emitted := FALSE;         (* EmitType has started on it *)
  done := FALSE;            (* ... and finished: its typeid is declared *)
  names: Pending := NIL;    (* names for its typeid, until done *)
  same: TInfo := NIL;       (* the TInfo that declares its typeid, if
                               another does (an alias, or a second debug
                               type for one UID) *)
END;

(* A name for a typeid that is not declared yet (NameOf). *)
TYPE Pending = REF RECORD uid: INTEGER;  name: TEXT;  next: Pending END;

VAR
  tinfos: TextRefTbl.T := NIL;   (* Fmt.Int (DbgSeq) -> TInfo, per unit *)
  tlist: RefSeq.T := NIL;
  declared: TextRefTbl.T := NIL;  (* Fmt.Int (UID) -> TInfo: declared once *)
  synthUID := 0;

CONST
  (* the builtin types M3C knows without declarations (M3C.UID_...) *)
  (* as signed 32-bit TypeUIDs, so that they compile on a 32-bit host:
     16_195C2A74 INTEGER, 16_05562176 LONGINT, 16_97E237E2 CARDINAL,
     16_48E16572 REAL, 16_94FE32F6 LONGREAL, 16_9EE024E3 EXTENDED,
     16_1E59237D BOOLEAN, 16_56E16863 CHAR, 16_88F439FC WIDECHAR,
     16_1541F475 MUTEX, 16_50F86574 TEXT, 16_898EA789 UNTRACED ROOT,
     16_9D8FB489 ROOT, 16_1C1C45E6 REFANY, 16_08402063 ADDRESS,
     16_48EC756E NULL *)
  BuiltinUIDs = ARRAY OF INTEGER {
    425470580, 89530742, -1746782238, 1222731122, -1795280138,
    -1629477661, 509158269, 1457612899, -1997260292, 356643957,
    1358456180, -1987139703, -1651526519, 471614950, 138420323,
    1223456110 };
  UID_INTEGER = 16_195C2A74;
  MaxArrayElts = 16_10000000;
  MaxArrayBytes = 16_40000000;
  UID_ADDR = 16_08402063;

(* A 32-bit UID as the signed TypeUID the front end uses. *)
PROCEDURE Sign32 (x: INTEGER): INTEGER =
  BEGIN
    IF BITSIZE (INTEGER) <= 32 THEN RETURN x END;
    (* no literal >= 2^31, which a 32-bit host cannot compile *)
    x := Word.And (x, Word.Minus (Word.LeftShift (1, 32), 1));
    IF x >= Word.LeftShift (1, 31) THEN x := x - Word.LeftShift (1, 32) END;
    RETURN x;
  END Sign32;

PROCEDURE IsBuiltin (uid: INTEGER): BOOLEAN =
  BEGIN
    IF uid = 0 THEN RETURN FALSE END;
    FOR k := FIRST (BuiltinUIDs) TO LAST (BuiltinUIDs) DO
      IF Sign32 (BuiltinUIDs[k]) = Sign32 (uid) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsBuiltin;

PROCEDURE Synth (): INTEGER =
  (* a UID for a type MSIR gives none (an array, an array's index) *)
  BEGIN
    INC (synthUID);
    RETURN Sign32 (16_6D530000 + synthUID);
  END Synth;

PROCEDURE InfoOf (d: MSIR.DbgT): TInfo =
  VAR r: REFANY;
  BEGIN
    IF d = NIL OR tinfos = NIL THEN RETURN NIL END;
    IF tinfos.get (Fmt.Int (MSIR.DbgSeq (d)), r) THEN RETURN r END;
    RETURN NIL;
  END InfoOf;

(* Record d and the types it reaches, each with whether it might be
   declarable on its own. *)
PROCEDURE Gather (d: MSIR.DbgT) =
  VAR ti: TInfo;  uid: INTEGER;  lo, hi: Target.Int;  dom: INTEGER;
      traced: BOOLEAN;  brand: TEXT;
  BEGIN
    IF d = NIL OR InfoOf (d) # NIL THEN RETURN END;
    ti := NEW (TInfo, d := d);
    EVAL tinfos.put (Fmt.Int (MSIR.DbgSeq (d)), ti);
    tlist.addhi (ti);
    uid := MSIR.DbgUID (d);
    IF IsBuiltin (uid) THEN
      ti.uid := Sign32 (uid);
      (* TEXT, REFANY: an alias of a builtin; its base gives its size *)
      IF MSIR.DbgKindOf (d) = MSIR.DbgKind.Alias THEN Gather (MSIR.DbgBase (d)) END;
      RETURN;
    END;
    IF IsOpaque (uid) THEN ti.uid := Sign32 (uid);  RETURN END;
    IF MSIR.DbgOpenOf (d) # NIL THEN
      (* an open array: declare_open_array of its element *)
      ti.ok := uid # 0;
      Gather (MSIR.DbgOpenOf (d));
      RETURN;
    END;
    IF MSIR.DbgSetOf (d) # NIL THEN
      (* a set: declare_set over its domain *)
      ti.ok := uid # 0;
      Gather (MSIR.DbgSetOf (d));
      RETURN;
    END;
    WITH o = MSIR.DbgObject (d) DO
      IF o # NIL THEN
        (* an object type (B73): its supertype and own fields *)
        ti.ok := uid # 0 AND o.fields # NIL;
        IF o.super # NIL THEN Gather (o.super) END;
        IF o.fields # NIL THEN
          FOR k := 0 TO LAST (o.fields^) DO Gather (o.fields[k].type) END;
        END;
        IF debugDecls AND o.methods # NIL THEN
          FOR k := 0 TO LAST (o.methods^) DO Gather (o.methods[k].sig) END;
        END;
        RETURN;
      END;
    END;
    CASE MSIR.DbgKindOf (d) OF
    | MSIR.DbgKind.Basic =>
        ti.ok := uid # 0 AND MSIR.DbgSubrange (d, lo, hi, dom)
                 AND IsBuiltin (dom);
    | MSIR.DbgKind.Enum =>
        ti.ok := uid # 0 AND MSIR.DbgLabelCount (d) > 0
                 AND MSIR.DbgBits (d) IN SET OF [0..32] {8, 16, 32};
    | MSIR.DbgKind.Alias =>
        ti.ok := MSIR.DbgBase (d) # NIL
                 AND (uid # 0 OR NOT MSIR.DbgSubrange (d, lo, hi, dom));
        Gather (MSIR.DbgBase (d));
    | MSIR.DbgKind.Pointer =>
        IF MSIR.DbgRef (d, traced, brand) AND uid # 0 THEN
          Gather (MSIR.DbgBase (d));
        ELSE
          ti.uid := Sign32 (UID_ADDR);  (* an object, an opaque type, ... *)
        END;
    | MSIR.DbgKind.Struct =>
        ti.ok := uid # 0;
        FOR k := 0 TO MSIR.DbgFieldCount (d) - 1 DO
          Gather (MSIR.DbgFieldAt (d, k).type);
        END;
    | MSIR.DbgKind.Array =>
        (* not an array of 2^28 or more elements, such as the
           ARRAY [0..LAST (INTEGER)] behind an UNTRACED REF: C compilers
           reject an object over 2^31 bytes *)
        ti.ok := MSIR.DbgBase (d) # NIL AND MSIR.DbgArrayCount (d) > 0
                 AND MSIR.DbgArrayCount (d) < MaxArrayElts;
        Gather (MSIR.DbgBase (d));
    | MSIR.DbgKind.Proc =>
        WITH sig = MSIR.DbgProcSigOf (d) DO
          IF sig = NIL OR uid = 0 THEN
            (* an address: so declared, a record or array with a
               procedure field can still be declared *)
            ti.uid := Sign32 (UID_ADDR);
          ELSE
            IF sig.result # NIL THEN Gather (sig.result) END;
            FOR k := 0 TO LAST (sig.formals^) DO Gather (sig.formals[k].type) END;
          END;
        END;
    ELSE
        ti.ok := FALSE;  (* MSIR-only types *)
    END;
  END Gather;

(* The size in bits of a value of the type ti describes, 0 if unknown. *)
PROCEDURE BitsOf (ti: TInfo): INTEGER =
  VAR d := ti.d;  e: TInfo;
  BEGIN
    IF MSIR.DbgOpenOf (d) # NIL THEN
      (* the dope: the elements' address, then a count per open dimension *)
      VAR depth := 0;  x := d;
      BEGIN
        WHILE x # NIL AND MSIR.DbgOpenOf (x) # NIL DO
          INC (depth);  x := MSIR.DbgOpenOf (x);
        END;
        RETURN Target.Address.size + depth * Target.Integer.size;
      END;
    END;
    IF MSIR.DbgSetOf (d) # NIL THEN
      (* a word or less, or an array of bytes, perhaps under a name *)
      WHILE MSIR.DbgKindOf (d) = MSIR.DbgKind.Alias DO d := MSIR.DbgBase (d) END;
      IF MSIR.DbgKindOf (d) = MSIR.DbgKind.Array THEN
        RETURN MSIR.DbgArrayCount (d) * Target.Byte;
      END;
      RETURN MSIR.DbgBits (d);
    END;
    IF ti.uid = Sign32 (UID_ADDR) OR IsOpaque (ti.uid)
       OR MSIR.DbgKindOf (d) = MSIR.DbgKind.Pointer
       OR MSIR.DbgKindOf (d) = MSIR.DbgKind.Proc
       OR MSIR.DbgObject (d) # NIL THEN
      RETURN Target.Address.size;
    END;
    CASE MSIR.DbgKindOf (d) OF
    | MSIR.DbgKind.Alias =>
        e := InfoOf (MSIR.DbgBase (d));
        IF e = NIL THEN RETURN 0 END;
        RETURN BitsOf (e);
    | MSIR.DbgKind.Array =>
        IF MSIR.DbgArrayStride (d) > 0 THEN
          RETURN MSIR.DbgArrayStride (d) * MSIR.DbgArrayCount (d);
        END;
        e := InfoOf (MSIR.DbgBase (d));
        IF e = NIL THEN RETURN 0 END;
        RETURN BitsOf (e) * MSIR.DbgArrayCount (d);
    ELSE
        RETURN MSIR.DbgBits (d);
    END;
  END BitsOf;

(* Clear ok wherever a component cannot be declared, to a fixpoint. *)
PROCEDURE Settle () =
  VAR changed := TRUE;  ti, e: TInfo;  d: MSIR.DbgT;
  BEGIN
    WHILE changed DO
      changed := FALSE;
      FOR k := 0 TO tlist.size () - 1 DO
        ti := tlist.get (k);  d := ti.d;
        IF ti.ok AND ti.uid = 0 AND MSIR.DbgObject (d) # NIL THEN
          WITH o = MSIR.DbgObject (d) DO
            IF NOT IsBuiltin (o.superUID) THEN
              (* the supertype: declarable, and the type its UID names *)
              e := InfoOf (o.super);
              IF e = NIL OR NOT e.ok OR MSIR.DbgObject (e.d) = NIL
                 OR Sign32 (MSIR.DbgUID (e.d)) # Sign32 (o.superUID) THEN
                ti.ok := FALSE;  changed := TRUE;
              END;
            END;
            IF ti.ok THEN
              FOR f := 0 TO LAST (o.fields^) DO
                e := InfoOf (o.fields[f].type);
                IF e = NIL OR NOT e.ok THEN ti.ok := FALSE;  changed := TRUE;  EXIT END;
              END;
            END;
          END;
        ELSIF ti.ok AND ti.uid = 0 AND MSIR.DbgKindOf (d) = MSIR.DbgKind.Proc THEN
          WITH sig = MSIR.DbgProcSigOf (d) DO
            VAR bad := FALSE;
            BEGIN
              IF sig.result # NIL THEN
                e := InfoOf (sig.result);  bad := e = NIL OR NOT e.ok;
              END;
              FOR k := 0 TO LAST (sig.formals^) DO
                e := InfoOf (sig.formals[k].type);
                IF e = NIL OR NOT e.ok THEN bad := TRUE END;
              END;
              IF bad THEN ti.uid := Sign32 (UID_ADDR);  changed := TRUE END;
            END;
          END;
        ELSIF ti.ok AND ti.uid = 0 AND MSIR.DbgOpenOf (d) # NIL THEN
          e := InfoOf (MSIR.DbgOpenOf (d));
          IF e = NIL OR NOT e.ok THEN ti.ok := FALSE;  changed := TRUE END;
        ELSIF ti.ok AND ti.uid = 0 AND MSIR.DbgSetOf (d) # NIL THEN
          e := InfoOf (MSIR.DbgSetOf (d));
          IF e = NIL OR NOT e.ok THEN ti.ok := FALSE;  changed := TRUE END;
        ELSIF ti.ok AND ti.uid = 0 THEN
          CASE MSIR.DbgKindOf (d) OF
          | MSIR.DbgKind.Struct =>
              FOR f := 0 TO MSIR.DbgFieldCount (d) - 1 DO
                e := InfoOf (MSIR.DbgFieldAt (d, f).type);
                IF e = NIL OR NOT e.ok THEN ti.ok := FALSE;  changed := TRUE;  EXIT END;
              END;
          | MSIR.DbgKind.Alias, MSIR.DbgKind.Array =>
              e := InfoOf (MSIR.DbgBase (d));
              IF e = NIL OR NOT e.ok OR BitsOf (e) <= 0
                 OR MSIR.DbgKindOf (d) = MSIR.DbgKind.Array
                    AND MSIR.DbgArrayStride (d) = 0
                    AND (BitsOf (e) MOD Target.Byte # 0
                         OR MSIR.DbgArrayCount (d)
                              >= MaxArrayBytes DIV (BitsOf (e) DIV Target.Byte)) THEN
                ti.ok := FALSE;  changed := TRUE;
              END;
          ELSE
          END;
        END;
      END;
    END;
  END Settle;

(* Name the type uid once, as the CG walk names a named type: Type if
   this unit declares it, Module__Type if it is imported.  name is the
   source's qualified name, Module.Type; other names (a subrange's
   [lo..hi], ...) are not declared. *)
PROCEDURE DeclareName (uid: INTEGER;  name: TEXT) =
  VAR r: REFANY;  dot: INTEGER;  mod, id: TEXT;
  BEGIN
    (* Every name a type is declared with, a builtin's too (Text.T =
       TEXT), as the CG walk's Tipe.Compile declares each: m3gdb finds
       TEXT's representation by the names Text.T, Text8.T, ... *)
    IF uid = 0 OR name = NIL THEN RETURN END;
    dot := Text.FindChar (name, '.');
    IF dot <= 0 THEN RETURN END;
    mod := Text.Sub (name, 0, dot);
    id := Text.Sub (name, dot + 1);
    IF NOT IsIdent (mod) OR NOT IsIdent (id) THEN RETURN END;
    IF declared.get ("n" & Fmt.Int (uid) & " " & name, r) THEN RETURN END;
    EVAL declared.put ("n" & Fmt.Int (uid) & " " & name, NIL);
    IF NOT Text.Equal (mod, modName) THEN id := mod & "__" & id END;
    cg.declare_typename (uid, ID (id));
  END DeclareName;

(* The C name M3C gives a variable or field of the type d describes,
   Module__Type, as the CG walk passes it; NoID if d is unnamed, or not
   declared. *)
PROCEDURE TypenameOf (d: MSIR.DbgT): M3ID.T =
  VAR ti := InfoOf (d);  name: TEXT;  dot: INTEGER;  mod, id: TEXT;
  BEGIN
    IF ti = NIL OR NOT ti.ok OR ti.uid = 0 OR IsBuiltin (ti.uid) THEN
      RETURN M3ID.NoID;
    END;
    name := MSIR.DbgName (d);
    IF MSIR.DbgObject (d) # NIL AND MSIR.DbgObject (d).name # NIL THEN
      name := MSIR.DbgObject (d).name;
    END;
    IF name = NIL THEN RETURN M3ID.NoID END;
    dot := Text.FindChar (name, '.');
    IF dot <= 0 THEN RETURN M3ID.NoID END;
    mod := Text.Sub (name, 0, dot);
    id := Text.Sub (name, dot + 1);
    IF NOT IsIdent (mod) OR NOT IsIdent (id) THEN RETURN M3ID.NoID END;
    RETURN ID (mod & "__" & id);
  END TypenameOf;

(* The alignment of a scalar of so many bits that is not packed. *)
PROCEDURE ScalarAlign (bits: INTEGER): INTEGER =
  BEGIN
    IF bits > Target.Longreal.size THEN RETURN Target.Extended.align END;
    IF bits > Target.Integer.size THEN
      RETURN MIN (Target.Longreal.align, Target.Longint.align);
    END;
    RETURN MAX (bits, Target.Byte);
  END ScalarAlign;

PROCEDURE IsScalarDbg (d: MSIR.DbgT): BOOLEAN =
  BEGIN
    WHILE d # NIL AND MSIR.DbgKindOf (d) = MSIR.DbgKind.Alias DO
      d := MSIR.DbgBase (d);
    END;
    RETURN d # NIL AND (MSIR.DbgKindOf (d) IN SET OF MSIR.DbgKind
             {MSIR.DbgKind.Basic, MSIR.DbgKind.Enum, MSIR.DbgKind.Pointer,
              MSIR.DbgKind.Proc}
             OR MSIR.DbgObject (d) # NIL);
  END IsScalarDbg;

(* The typeid of the alloca i's variable, of bytes bytes: an indirect
   type to its debug type if it holds the variable's address. *)
PROCEDURE SlotTypeid (i: MSIR.Insn;  bytes: INTEGER): INTEGER =
  VAR ti: TInfo;
  BEGIN
    IF MSIR.AllocaDbgIndirect (i) THEN
      ti := InfoOf (MSIR.AllocaDbgType (i));
      IF ti # NIL AND ti.ok AND ti.uid # 0 AND bytes = Target.Address.bytes THEN
        RETURN IndirectTo (ti);
      END;
      RETURN 0;
    END;
    RETURN TypeidFor (MSIR.AllocaDbgType (i), bytes);
  END SlotTypeid;

PROCEDURE SlotTypename (i: MSIR.Insn;  bytes: INTEGER): M3ID.T =
  BEGIN
    IF MSIR.AllocaDbgIndirect (i) THEN RETURN M3ID.NoID END;
    RETURN LocalTypename (MSIR.AllocaDbgType (i), bytes);
  END SlotTypename;

PROCEDURE LocalTypename (d: MSIR.DbgT;  bytes: INTEGER): M3ID.T =
  BEGIN
    IF TypeidFor (d, bytes) = 0 THEN RETURN M3ID.NoID END;
    RETURN TypenameOf (d);
  END LocalTypename;

PROCEDURE IsIdent (t: TEXT): BOOLEAN =
  VAR c: CHAR;
  BEGIN
    IF Text.Length (t) = 0 THEN RETURN FALSE END;
    FOR k := 0 TO Text.Length (t) - 1 DO
      c := Text.GetChar (t, k);
      IF NOT (c IN SET OF CHAR {'A'..'Z', 'a'..'z', '_'}
              OR k > 0 AND c IN SET OF CHAR {'0'..'9'}) THEN
        RETURN FALSE;
      END;
    END;
    RETURN TRUE;
  END IsIdent;

(* Declare the object type ti describes, as the CG walk's
   ObjectType.Compiler does: M3C makes the object a pointer to a struct of
   its own fields (B73).  Its own methods, first, as ObjectType.Compiler
   declared them, only for a back end that reads them (debugDecls): the gcc
   back end names them in the object's stabs. *)
PROCEDURE EmitObject (ti: TInfo) =
  VAR o := MSIR.DbgObject (ti.d);  e: TInfo;  n := NUMBER (o.fields^);
      ftid := NEW (REF ARRAY OF INTEGER, n);  nm := 0;
      mtid: REF ARRAY OF INTEGER := NIL;
  BEGIN
    ti.uid := Sign32 (MSIR.DbgUID (ti.d));   (* before the fields: cycles *)
    IF NOT IsBuiltin (o.superUID) THEN EmitType (InfoOf (o.super)) END;
    IF debugDecls AND o.methods # NIL THEN
      nm := NUMBER (o.methods^);
      mtid := NEW (REF ARRAY OF INTEGER, nm);
      FOR k := 0 TO nm - 1 DO
        e := InfoOf (o.methods[k].sig);
        IF e # NIL THEN EmitType (e);  mtid[k] := e.uid;
        ELSE mtid[k] := Sign32 (UID_ADDR);
        END;
      END;
    END;
    FOR f := 0 TO n - 1 DO
      e := InfoOf (o.fields[f].type);
      EmitType (e);
      ftid[f] := e.uid;
      IF o.fields[f].bitSize # BitsOf (e) OR o.fields[f].bitSize MOD Target.Byte # 0 THEN
        ftid[f] := Synth ();
        cg.declare_packed (ftid[f], o.fields[f].bitSize, e.uid);
      END;
    END;
    cg.declare_object (ti.uid, Sign32 (o.superUID), o.brand, o.traced, n, nm,
                       o.fieldSize, o.fieldOffset, o.methodOffset);
    FOR k := 0 TO nm - 1 DO
      cg.declare_method (ID (o.methods[k].name), mtid[k]);
    END;
    FOR f := 0 TO n - 1 DO
      cg.declare_field (ID (o.fields[f].name), o.fields[f].bitOffset,
                        o.fields[f].bitSize, ftid[f],
                        TypenameOf (o.fields[f].type));
    END;
    DeclareName (ti.uid, o.name);
  END EmitObject;

(* Declare the procedure type ti describes, as ProcType.Compiler does: its
   result's and formals' types first, a formal passed by reference as an
   indirect type, then declare_proctype, the formals and the raises. *)
PROCEDURE EmitProcType (ti: TInfo) =
  VAR sig := MSIR.DbgProcSigOf (ti.d);  e: TInfo;  res := 0;  nr := -1;
      ftid := NEW (REF ARRAY OF INTEGER, NUMBER (sig.formals^));
  BEGIN
    ti.uid := Sign32 (MSIR.DbgUID (ti.d));  (* before the parts: cycles *)
    IF sig.result # NIL THEN
      e := InfoOf (sig.result);  EmitType (e);  res := e.uid;
    END;
    FOR k := 0 TO LAST (sig.formals^) DO
      e := InfoOf (sig.formals[k].type);  EmitType (e);
      ftid[k] := e.uid;
      IF sig.formals[k].byRef THEN ftid[k] := IndirectTo (e) END;
    END;
    IF NOT sig.raisesAny THEN nr := NUMBER (sig.raises^) END;
    cg.declare_proctype (ti.uid, NUMBER (sig.formals^), res, nr,
                         Target.ConventionFromID (sig.callConv));
    FOR k := 0 TO LAST (sig.formals^) DO
      IF sig.formals[k].byRef THEN  (* as Formal.EmitDeclaration *)
        cg.declare_formal (ID (sig.formals[k].name), ftid[k]);
      ELSE
        cg.declare_formal (ID (sig.formals[k].name), ftid[k],
                           TypenameOf (sig.formals[k].type));
      END;
    END;
    IF NOT sig.raisesAny THEN
      FOR k := 0 TO LAST (sig.raises^) DO cg.declare_raises (ID (sig.raises[k])) END;
    END;
  END EmitProcType;

(* The indirect type to the type e describes (CG.Declare_indirect),
   declared once per unit. *)
PROCEDURE IndirectTo (e: TInfo): INTEGER =
  VAR key := Fmt.Int (e.uid);  r: REFANY;  u: REF INTEGER;
  BEGIN
    IF refPtrs = NIL THEN refPtrs := NEW (TextRefTbl.Default).init () END;
    IF refPtrs.get (key, r) THEN RETURN NARROW (r, REF INTEGER)^ END;
    u := NEW (REF INTEGER);  u^ := -e.uid - 1;  (* Word.Not *)
    cg.declare_indirect (u^, e.uid, TypenameOf (e.d));
    EVAL refPtrs.put (key, u);
    RETURN u^;
  END IndirectTo;

(* Declare the type ti describes, and those it needs, once. *)
PROCEDURE EmitType (ti: TInfo) =
  VAR p: Pending;
  BEGIN
    IF ti.emitted OR NOT ti.ok THEN RETURN END;
    EmitType1 (ti);
    ti.done := TRUE;
    p := ti.names;  ti.names := NIL;
    WHILE p # NIL DO DeclareName (p.uid, p.name);  p := p.next END;
  END EmitType;

(* Name uid, the typeid of owner, now if owner is declared, or once it is.
   A type declared in a cycle (RT0.ModulePtr, through ModuleInfo's fields
   and the binder's result) is reached again while it is being declared,
   under another debug type with the same UID; the CG walk names a type
   after declaring it, and the llvm back end (M3CG_LLVM) requires that. *)
PROCEDURE NameOf (owner: TInfo;  uid: INTEGER;  name: TEXT) =
  BEGIN
    WHILE owner # NIL AND owner.same # NIL DO owner := owner.same END;
    IF owner = NIL OR owner.done OR NOT owner.ok THEN
      DeclareName (uid, name);
    ELSE
      owner.names := NEW (Pending, uid := uid, name := name,
                          next := owner.names);
    END;
  END NameOf;

PROCEDURE EmitType1 (ti: TInfo) =
  VAR d := ti.d;  e: TInfo;  lo, hi: Target.Int;  dom: INTEGER;
      traced: BOOLEAN;  brand: TEXT;  n: INTEGER;
  BEGIN
    ti.emitted := TRUE;
    IF ti.uid # 0 THEN  (* a builtin, ADDRESS, or an opaque type *)
      IF IsOpaque (ti.uid) THEN DeclareName (ti.uid, MSIR.DbgName (d)) END;
      RETURN;
    END;
    (* Two debug types may stand for one source type; declare it once. *)
    VAR u := Sign32 (MSIR.DbgUID (d));  r: REFANY;
    BEGIN
      IF u # 0 AND MSIR.DbgKindOf (d) # MSIR.DbgKind.Alias THEN
        IF declared.get (Fmt.Int (u), r) THEN
          ti.uid := u;
          ti.same := NARROW (r, TInfo);
          NameOf (ti, u, MSIR.DbgName (d));
          RETURN;
        END;
        EVAL declared.put (Fmt.Int (u), ti);
      END;
    END;
    IF MSIR.DbgObject (d) # NIL THEN EmitObject (ti);  RETURN END;
    IF MSIR.DbgOpenOf (d) # NIL THEN
      e := InfoOf (MSIR.DbgOpenOf (d));
      EmitType (e);
      ti.uid := Sign32 (MSIR.DbgUID (d));
      VAR r: REFANY;
      BEGIN
        IF NOT declared.get ("o" & Fmt.Int (ti.uid), r) THEN
          EVAL declared.put ("o" & Fmt.Int (ti.uid), ti);
          cg.declare_open_array (ti.uid, e.uid, BitsOf (ti), TypenameOf (e.d));
        END;
      END;
      DeclareName (ti.uid, MSIR.DbgName (d));
      RETURN;
    END;
    IF MSIR.DbgSetOf (d) # NIL THEN
      e := InfoOf (MSIR.DbgSetOf (d));
      EmitType (e);
      ti.uid := Sign32 (MSIR.DbgUID (d));
      VAR r: REFANY;
      BEGIN
        (* a named set is an alias, which the check above passes over *)
        IF NOT declared.get ("s" & Fmt.Int (ti.uid), r) THEN
          EVAL declared.put ("s" & Fmt.Int (ti.uid), ti);
          cg.declare_set (ti.uid, e.uid, BitsOf (ti));
        END;
      END;
      DeclareName (ti.uid, MSIR.DbgName (d));
      RETURN;
    END;
    CASE MSIR.DbgKindOf (d) OF
    | MSIR.DbgKind.Proc =>
        EmitProcType (ti);
    | MSIR.DbgKind.Basic =>
        ti.uid := Sign32 (MSIR.DbgUID (d));
        EVAL MSIR.DbgSubrange (d, lo, hi, dom);
        cg.declare_subrange (ti.uid, Sign32 (dom), lo, hi, MSIR.DbgBits (d));
    | MSIR.DbgKind.Enum =>
        ti.uid := Sign32 (MSIR.DbgUID (d));
        n := MSIR.DbgLabelCount (d);
        cg.declare_enum (ti.uid, n, MSIR.DbgBits (d));
        FOR k := 0 TO n - 1 DO cg.declare_enum_elt (ID (MSIR.DbgLabel (d, k))) END;
    | MSIR.DbgKind.Alias =>
        e := InfoOf (MSIR.DbgBase (d));
        EmitType (e);
        IF MSIR.DbgSubrange (d, lo, hi, dom) THEN  (* of an enumeration *)
          ti.uid := Sign32 (MSIR.DbgUID (d));
          VAR r: REFANY;
          BEGIN
            IF NOT declared.get (Fmt.Int (ti.uid), r) THEN
              EVAL declared.put (Fmt.Int (ti.uid), ti);
              cg.declare_subrange (ti.uid, e.uid, lo, hi, BitsOf (e));
            END;
          END;
        ELSE
          ti.uid := e.uid;
          ti.same := e;
          NameOf (ti, ti.uid, MSIR.DbgName (d));
        END;
    | MSIR.DbgKind.Pointer =>
        ti.uid := Sign32 (MSIR.DbgUID (d));
        EVAL MSIR.DbgRef (d, traced, brand);
        e := InfoOf (MSIR.DbgBase (d));
        IF e # NIL AND e.ok THEN
          EmitType (e);
          cg.declare_pointer (ti.uid, e.uid, brand, traced);
        ELSE
          cg.declare_pointer (ti.uid, Sign32 (UID_ADDR), brand, traced);
        END;
    | MSIR.DbgKind.Struct =>
        ti.uid := Sign32 (MSIR.DbgUID (d));   (* before the fields: cycles *)
        n := MSIR.DbgFieldCount (d);
        VAR ftid := NEW (REF ARRAY OF INTEGER, n);  fd: MSIR.DbgField;
        BEGIN
          FOR f := 0 TO n - 1 DO
            fd := MSIR.DbgFieldAt (d, f);
            e := InfoOf (fd.type);
            EmitType (e);
            ftid[f] := e.uid;
            IF fd.bitSize # BitsOf (e) OR fd.bitSize MOD Target.Byte # 0
              OR fd.bitOffset MOD Target.Byte # 0
              OR IsScalarDbg (fd.type)
                 AND (fd.bitOffset MOD ScalarAlign (fd.bitSize) # 0
                      OR MSIR.DbgBits (d) MOD ScalarAlign (fd.bitSize) # 0) THEN
              (* BITS n FOR T: M3C lays out a bit field from a packed type,
                 and one that is not aligned as a T, or whose record is not,
                 as its bytes *)
              ftid[f] := Synth ();
              cg.declare_packed (ftid[f], fd.bitSize, e.uid);
            END;
          END;
          cg.declare_record (ti.uid, MSIR.DbgBits (d), n);
          FOR f := 0 TO n - 1 DO
            fd := MSIR.DbgFieldAt (d, f);
            cg.declare_field (ID (fd.name), fd.bitOffset, fd.bitSize, ftid[f],
                              TypenameOf (fd.type));
          END;
        END;
    | MSIR.DbgKind.Array =>
        e := InfoOf (MSIR.DbgBase (d));
        EmitType (e);
        ti.uid := Sign32 (MSIR.DbgUID (d));
        IF ti.uid = 0 THEN ti.uid := Synth () END;
        VAR idx := Synth ();  lo, hi: Target.Int;  ok: BOOLEAN;
        BEGIN
          ok := TInt.FromInt (MSIR.DbgArrayLo (d), lo)
            AND TInt.FromInt (MSIR.DbgArrayLo (d) + MSIR.DbgArrayCount (d) - 1, hi);
          <* ASSERT ok *>
          cg.declare_subrange (idx, Sign32 (UID_INTEGER), lo, hi,
                               Target.Integer.size);
          VAR elt := e.uid;  stride := MSIR.DbgArrayStride (d);
          BEGIN
            IF stride > 0 AND stride # BitsOf (e) THEN
              (* BITS stride FOR T, as Type.Compile declares the packed
                 element type *)
              elt := Synth ();
              cg.declare_packed (elt, stride, e.uid);
            END;
            cg.declare_array (ti.uid, idx, elt, BitsOf (ti));
          END;
        END;
    ELSE
    END;
    IF MSIR.DbgKindOf (d) # MSIR.DbgKind.Alias THEN
      DeclareName (ti.uid, MSIR.DbgName (d));
    END;
  END EmitType1;

(* Declare the types of p's locals and parameters, for every p. *)
PROCEDURE DeclareTypes (m: MSIR.Module) =
  VAR p: MSIR.Proc;  b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    tinfos := NEW (TextRefTbl.Default).init ();
    tlist := NEW (RefSeq.T).init ();
    indirectSlots := NEW (RefSeq.T).init ();
    declared := NEW (TextRefTbl.Default).init ();
    synthUID := 0;
    (* opaque types first, each under its own UID (M3C: an address type),
       as Type.Compile declares them: a type that names one is that UID,
       not ADDRESS, so its names (TextLiteral.T) reach the revelation *)
    opaques := NEW (TextRefTbl.Default).init ();
    FOR k := 0 TO MSIR.ModuleTypeRelCount (m) - 1 DO
      VAR isReveal: BOOLEAN;  a, b: INTEGER;  r: REFANY;
      BEGIN
        MSIR.ModuleTypeRel (m, k, isReveal, a, b);
        IF NOT isReveal AND NOT opaques.get (Fmt.Int (Sign32 (a)), r) THEN
          EVAL opaques.put (Fmt.Int (Sign32 (a)), NIL);
          cg.declare_opaque (a, b);
        END;
      END;
    END;
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      IF MSIR.ProcBlockCount (p) > 0 THEN
        FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
          Gather (ParamDbg (p, k));
          Gather (MSIR.ParamDbgType (p, k));  (* a VAR/READONLY referent *)
        END;
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
            i := MSIR.BlockInsn (b, j);
            IF MSIR.InsnOp (i) = Op.Alloca THEN Gather (MSIR.AllocaDbgType (i)) END;
            IF MSIR.InsnOp (i) = Op.Call AND MSIR.InsnCallee (i) # NIL
              AND MSIR.ProcIsExternal (MSIR.InsnCallee (i)) THEN
              (* a C function's records, which its stub declares *)
              VAR c := MSIR.InsnCallee (i);
              BEGIN
                FOR k := 0 TO MSIR.ProcParamCount (c) - 1 DO
                  Gather (MSIR.ParamDbgType (c, k));
                END;
                Gather (MSIR.ProcResultDbg (c));
              END;
            END;
            IF MSIR.InsnOp (i) = Op.Alloca AND MSIR.AllocaDbgIndirect (i) THEN
              indirectSlots.addhi (i);
            END;
          END;
        END;
      END;
    END;
    FOR k := 0 TO MSIR.ModuleDbgGlobalCount (m) - 1 DO
      VAR name, sym: TEXT;  d: MSIR.DbgT;  line, off: INTEGER;
      BEGIN
        MSIR.ModuleDbgGlobal (m, k, name, d, line, sym, off);
        Gather (d);
      END;
    END;
    (* every type the unit declares (Tipe.Compile), as the CG walk's
       Type.Compile declares them *)
    FOR k := 0 TO MSIR.ModuleRetainedDbgTypeCount (m) - 1 DO
      Gather (MSIR.ModuleRetainedDbgType (m, k));
    END;
    Settle ();
    FOR k := 0 TO tlist.size () - 1 DO EmitType (tlist.get (k)) END;
    (* opaque types and full revelations, as Type.Compile and
       Revelation.Compile declare them.  Revelation.Compile declares the
       concrete type first; a revelation whose concrete type this unit has
       not declared (an object type with an opaque supertype, whose debug
       type has no fields: RdClass's REVEAL Rd.T = Private BRANDED OBJECT)
       is left out, as the llvm back end requires both types known. *)
    FOR k := 0 TO MSIR.ModuleTypeRelCount (m) - 1 DO
      VAR isReveal: BOOLEAN;  a, b: INTEGER;  r: REFANY;
      BEGIN
        MSIR.ModuleTypeRel (m, k, isReveal, a, b);
        IF isReveal AND (IsBuiltin (b) OR IsOpaque (b)
                         OR declared.get (Fmt.Int (Sign32 (b)), r)) THEN
          cg.reveal_opaque (a, b);
        END;
      END;
    END;
    (* an indirect type to each VAR/READONLY formal's (or by-address
       capture's) referent, as the CG walk's Variable.Declare declares those
       formals (CG.Declare_indirect, typeid NOT referent): a debugger shows
       the variable, not its address (m3gdb), and M3C a typed pointer *)
    FOR k := 0 TO indirectSlots.size () - 1 DO
      VAR ti := InfoOf (MSIR.AllocaDbgType (indirectSlots.get (k)));
      BEGIN
        IF ti # NIL AND ti.ok AND ti.uid # 0 THEN EVAL IndirectTo (ti) END;
      END;
    END;
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
        VAR ti := InfoOf (MSIR.ParamDbgType (p, k));
        BEGIN
          (* one per referent UID: two debug types may stand for one type *)
          IF ti # NIL AND ti.ok AND ti.uid # 0 THEN EVAL IndirectTo (ti) END;
        END;
      END;
    END;
  END DeclareTypes;

VAR indirectSlots: RefSeq.T := NIL;  (* allocas holding a variable's address *)
VAR opaques: TextRefTbl.T := NIL;  (* Fmt.Int (UID) of the unit's opaque types *)

PROCEDURE IsOpaque (uid: INTEGER): BOOLEAN =
  VAR r: REFANY;
  BEGIN
    RETURN uid # 0 AND opaques # NIL AND opaques.get (Fmt.Int (Sign32 (uid)), r);
  END IsOpaque;

VAR refPtrs: TextRefTbl.T := NIL;  (* Fmt.Int (referent UID) -> REF INTEGER, per unit *)

(* The typeid of a pointer to the referent d of a VAR or READONLY formal;
   0 if none was declared. *)
PROCEDURE RefPtrFor (d: MSIR.DbgT): INTEGER =
  VAR r: REFANY;
  BEGIN
    IF d = NIL OR refPtrs = NIL OR InfoOf (d) = NIL THEN RETURN 0 END;
    IF refPtrs.get (Fmt.Int (InfoOf (d).uid), r) THEN
      RETURN NARROW (r, REF INTEGER)^;
    END;
    RETURN 0;
  END RefPtrFor;

(* k if the alloca i is the slot of p's scalar VALUE formal k, and the
   formal's value is used only to fill it; -1 otherwise.  Such a slot is
   the formal's own variable, as the CG walk has it: one name in the
   debugger, not the parameter and its copy. *)
PROCEDURE SpillOf (p: MSIR.Proc;  i: MSIR.Insn): INTEGER =
  VAR k := MSIR.AllocaDbgArg (i) - 1;  pn, slot: TEXT;  b: MSIR.Block;
      u: MSIR.Insn;  v: MSIR.Value;
  BEGIN
    IF k < 0 OR k >= MSIR.ProcParamCount (p) THEN RETURN -1 END;
    IF IsAgg (MSIR.ValueType (MSIR.ProcParam (p, k))) THEN RETURN -1 END;
    pn := MSIR.ValueName (MSIR.ProcParam (p, k));
    slot := MSIR.ValueName (MSIR.InsnResult (i));
    IF pn = NIL OR slot = NIL THEN RETURN -1 END;
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        u := MSIR.BlockInsn (b, j);
        FOR o := 0 TO MSIR.InsnOperandCount (u) - 1 DO
          v := MSIR.InsnOperand (u, o);
          IF v # NIL AND MSIR.ValueName (v) # NIL
             AND Text.Equal (MSIR.ValueName (v), pn) THEN
            IF NOT (MSIR.InsnOp (u) = Op.Store AND o = 0
                    AND MSIR.InsnOperandCount (u) = 2
                    AND MSIR.ValueName (MSIR.InsnOperand (u, 1)) # NIL
                    AND Text.Equal (MSIR.ValueName (MSIR.InsnOperand (u, 1)),
                                    slot)) THEN
              RETURN -1;
            END;
          END;
        END;
      END;
    END;
    RETURN k;
  END SpillOf;

(* The globals records, as the CG walk's Module.GenLinkerInfo declares
   them before it binds the segments: a record of typeid -1 for the
   constant segment, then one for the data segment with a field for each
   global variable that lives in it.  The gcc back end turns them into the
   MR_zzzzzz stabs type m3gdb reads a unit's globals from; without it
   m3gdb rejects the unit's debug information. *)
PROCEDURE DeclareGlobalRecords () =
  VAR info := MSIR.ModuleInfoName (mod);  n := 0;  ti: TInfo;
      name, sym: TEXT;  d: MSIR.DbgT;  line, off: INTEGER;
      fs := NEW (REF ARRAY OF RECORD
                   name: TEXT;  d: MSIR.DbgT;  off, bits, uid: INTEGER
                 END, MSIR.ModuleDbgGlobalCount (mod));
  BEGIN
    IF NOT noTypes THEN
      FOR k := 0 TO MSIR.ModuleDbgGlobalCount (mod) - 1 DO
        MSIR.ModuleDbgGlobal (mod, k, name, d, line, sym, off);
        ti := InfoOf (d);
        IF sym # NIL AND Text.Equal (sym, info) AND ti # NIL AND ti.ok
           AND ti.uid # 0 AND BitsOf (ti) > 0 THEN
          (* in offset order, as the CG walk sorts them *)
          VAR j := n;
          BEGIN
            WHILE j > 0 AND fs[j-1].off > off * Target.Byte DO
              fs[j] := fs[j-1];  DEC (j);
            END;
            fs[j].name := name;  fs[j].d := d;  fs[j].off := off * Target.Byte;
            fs[j].bits := BitsOf (ti);  fs[j].uid := ti.uid;
          END;
          INC (n);
        END;
      END;
    END;
    cg.declare_record (-1, RoundUp (MAX (lay.cseg.size, 1), 16) * Target.Byte, 0);
    cg.declare_record (-1, RoundUp (MAX (lay.dseg.size, 1), 16) * Target.Byte, n);
    FOR k := 0 TO n - 1 DO
      cg.declare_field (ID (fs[k].name), fs[k].off, fs[k].bits, fs[k].uid,
                        TypenameOf (fs[k].d));
    END;
  END DeclareGlobalRecords;

(* The debug type of p's k'th parameter if it is passed by value, from
   the alloca it is spilled to; NIL otherwise.  (A VAR or READONLY
   formal's debug type, MSIR.ParamDbgType, is its referent's.) *)
PROCEDURE ParamDbg (p: MSIR.Proc;  k: INTEGER): MSIR.DbgT =
  VAR b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    IF MSIR.ParamDbgType (p, k) # NIL OR MSIR.ProcBlockCount (p) = 0 THEN
      RETURN NIL;
    END;
    b := MSIR.ProcBlock (p, 0);
    FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
      i := MSIR.BlockInsn (b, j);
      IF MSIR.InsnOp (i) = Op.Alloca AND MSIR.AllocaDbgArg (i) = k + 1 THEN
        RETURN MSIR.AllocaDbgType (i);
      END;
    END;
    RETURN NIL;
  END ParamDbg;

(* The typeid for a variable of bytes bytes whose type d describes; 0 if
   it has none, or its size is not the variable's. *)
PROCEDURE TypeidFor (d: MSIR.DbgT;  bytes: INTEGER): INTEGER =
  VAR ti := InfoOf (d);
  BEGIN
    IF ti = NIL OR NOT ti.ok OR ti.uid = 0 THEN RETURN 0 END;
    IF BitsOf (ti) # bytes * Target.Byte THEN RETURN 0 END;
    RETURN ti.uid;
  END TypeidFor;

PROCEDURE GenProc (p: MSIR.Proc) =
  VAR sym := CSymbol (p);  r: REFANY;  pv: REF ARRAY OF M3CG.Var;
      q := ProcFor (p);  b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    vals := NEW (TextRefTbl.Default).init ();
    blocks := NEW (TextRefTbl.Default).init ();
    FOR z := FIRST (discard) TO LAST (discard) DO discard[z] := NIL END;
    curProc := p;
    IF trace THEN
      TRY Wr.PutText (Stdio.stderr, "msircg proc " & sym & "\n");  Wr.Flush (Stdio.stderr);
      EXCEPT Wr.Failure, Thread.Alerted => END;
    END;
    ResetPools ();
    IF NOT noTrees THEN ReadDopesInPlace (p) END;
    ChooseDeferred (p);
    EVAL paramVars.get (sym, r);
    pv := r;
    StartLine (MSIR.ProcSrcLine (p));
    cg.begin_procedure (q);
    (* a procedure defined here is no C function: a large value among its
       parameters is passed by address (MSIR.ParamMode.Copied), and copied
       by its own code *)
    FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
      VAR v := MSIR.ProcParam (p, k);  t := MSIR.ValueType (v);
      BEGIN
        <* ASSERT NOT IsAgg (t) *>
        EVAL vals.put (MSIR.ValueName (v),
                       NEW (ValLoc, kind := ValKind.Param, var := pv[k], t := t));
      END;
    END;
    (* Allocas become in-memory locals, wherever they occur. *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        IF MSIR.InsnOp (i) = Op.Alloca THEN
          VAR a: INTEGER;
              sz := Size (MSIR.InsnTargetType (i), a)
                      * MAX (1, MSIR.InsnExtractIdx (i));
              res := MSIR.InsnResult (i);
              k := SpillOf (p, i);
          BEGIN
            IF k >= 0 THEN
              EVAL vals.put (MSIR.ValueName (res), NEW (ValLoc,
                     kind := ValKind.AddrOf, t := MSIR.ValueType (res),
                     var := pv[k]));
            ELSE
            EVAL vals.put (MSIR.ValueName (res), NEW (ValLoc,
                   kind := ValKind.AddrOf, t := MSIR.ValueType (res),
                   var := cg.declare_local (ID (LocalName (res)),
                            RoundUp (MAX (sz, 1), a), a, M3CG.Type.Struct,
                            SlotTypeid (i, RoundUp (MAX (sz, 1), a)),
                            TRUE, FALSE, M3CG.Maybe,
                            SlotTypename (i, RoundUp (MAX (sz, 1), a)))));
            END;
          END;
        END;
      END;
    END;
    IF freeAfter # NIL THEN DeclareCrossBlock (p) END;
    IF MSIR.ProcChecksRaises (p) THEN
      IF exFrame THEN PushRaisesFrame (p) ELSE StartRaises () END;
    END;
    IF SetupScopes (p) THEN
      <* ASSERT MSIR.BlockScope (MSIR.ProcBlock (p, 0)) = MSIR.ProcScope (p) *>
      IF exFrame THEN AllocJmpbufs () END;
      PlaceScope (p, MSIR.ProcScope (p));
    ELSE
      FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, bi);
        IF bi > 0 THEN cg.set_label (LabelOf (b)) END;
        nextBlk := NIL;
        IF bi < MSIR.ProcBlockCount (p) - 1 THEN
          nextBlk := MSIR.ProcBlock (p, bi + 1);
        END;
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          GenInsn (MSIR.BlockInsn (b, ii));  FreeTemps (bi, ii, MSIR.BlockInsn (b, ii));
        END;
        <* ASSERT inRun[bi + 1] OR slotsOut = 0 *>  (* every run's value dead *)
      END;
      nextBlk := NIL;
    END;
    IF raisesPad # M3CG.No_label THEN EndRaises (p) END;
    cg.end_procedure (q);
    <* ASSERT slotsOut = 0 AND insnTemps.size () = 0 *>
    ResetPools ();
    vals := NIL;  blockTemp := NIL;  freeAfter := NIL;
    deferred := NIL;
    blocks := NIL;
    eh := NIL;  placedBlk := NIL;  retSlot := NIL;  raisesFrame := NIL;
    raisesPad := M3CG.No_label;  raisesAct := NIL;  raisesArg := NIL;
    curScope := NIL;  curPad := M3CG.No_label;  curProc := NIL;
  END GenProc;

(* "%x.slot" -> "x". *)
PROCEDURE LocalName (v: MSIR.Value): TEXT =
  VAR n := MSIR.ValueName (v);  len: INTEGER;
  BEGIN
    IF n = NIL THEN RETURN "_t" END;
    IF HasPrefix (n, "%") THEN n := Text.Sub (n, 1) END;
    len := Text.Length (n);
    IF len > 5 AND Text.Equal (Text.Sub (n, len - 5), ".slot") THEN
      n := Text.Sub (n, 0, len - 5);
    ELSIF len > 6 AND Text.Equal (Text.Sub (n, len - 6), ".alias") THEN
      n := Text.Sub (n, 0, len - 6);  (* a WITH alias's slot *)
    END;
    IF Text.FindChar (n, '.') >= 0 OR Text.Equal (n, "") THEN
      RETURN "_" & DotsToUnderscore (n);
    END;
    RETURN n;
  END LocalName;

(* Push the operands of i, an icmp of values no wider than a register or a
   pair of them, and return the type to compare them at. *)
PROCEDURE PushCompared (i: MSIR.Insn): M3CG.ZType =
  VAR t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
  BEGIN
    IF IsPtr (t) THEN
      Binop (i);
      RETURN Addr;
    ELSIF MSIR.InsnCmpPred (i) IN SET OF MSIR.CmpPred {
            MSIR.CmpPred.Ult, MSIR.CmpPred.Ule,
            MSIR.CmpPred.Ugt, MSIR.CmpPred.Uge } THEN
      Push (MSIR.InsnOperand (i, 0));  Mask (t);
      Push (MSIR.InsnOperand (i, 1));  Mask (t);
      RETURN StackW (t);
    ELSE
      Binop (i);
      RETURN StackZ (t);
    END;
  END PushCompared;

(* Branch to l if cond_br i's operand is sense: on the comparison itself
   where it is one that is generated here. *)
PROCEDURE BranchIf (i: MSIR.Insn;  sense: BOOLEAN;  l: M3CG.Label) =
  CONST Not = ARRAY M3CG.CompareOp OF M3CG.CompareOp {
    M3CG.CompareOp.NE, M3CG.CompareOp.EQ, M3CG.CompareOp.LE,
    M3CG.CompareOp.LT, M3CG.CompareOp.GE, M3CG.CompareOp.GT };
  VAR v := MSIR.InsnOperand (i, 0);  d := MSIR.ValueDefInsn (v);
      z: M3CG.ZType;  op: M3CG.CompareOp;  freq := M3CG.Maybe;
  BEGIN
    IF MSIR.InsnUsual (i) # MSIR.Usual.Unknown THEN
      IF (MSIR.InsnUsual (i) = MSIR.Usual.True) = sense
        THEN freq := M3CG.Always
        ELSE freq := M3CG.Never
      END;
    END;
    IF d # NIL AND MSIR.InsnOp (d) = Op.ICmp AND IsDeferred (v)
       AND NOT IsWideSet (MSIR.ValueType (MSIR.InsnOperand (d, 0))) THEN
      z := PushCompared (d);
      op := CmpOp (MSIR.InsnCmpPred (d));
      IF NOT sense THEN op := Not[op] END;
      cg.if_compare (z, op, l, freq);
    ELSE
      Push (v);
      IF sense
        THEN cg.if_true (StackZ (MSIR.ValueType (v)), l, freq);
        ELSE cg.if_false (StackZ (MSIR.ValueType (v)), l, freq);
      END;
    END;
  END BranchIf;

(* Go to branch i's k-th target, by falling into it if it comes next. *)
PROCEDURE GoTo (i: MSIR.Insn;  k: INTEGER) =
  VAR target := MSIR.InsnBrTarget (i, k);
  BEGIN
    PassArgs (i, k, target);
    IF target # nextBlk THEN cg.jump (LabelOf (target)) END;
  END GoTo;

(* Copy branch arguments to the target block's parameters. *)
PROCEDURE PassArgs (i: MSIR.Insn;  k: INTEGER;  target: MSIR.Block) =
  VAR n := MSIR.InsnBrArgCount (i, k);
  BEGIN
    FOR j := 0 TO n - 1 DO Push (MSIR.InsnBrArg (i, k, j)) END;
    FOR j := n - 1 TO 0 BY -1 DO Def (MSIR.BlockParamValue (target, j)) END;
  END PassArgs;

(* -OverflowChk: push, at Int, 1 if the signed operation of i (IAddOverflows,
   ISubOverflows or IMulOverflows) on its operands overflows, else 0.  As
   the front end's OverflowChk does, with no jumps: the operations wrap
   around in every backend, so the result is computed and tested.  Operands
   are pushed again where needed, as everywhere here. *)
PROCEDURE OverflowFlag (i: MSIR.Insn) =
  VAR
    a := MSIR.InsnOperand (i, 0);
    b := MSIR.InsnOperand (i, 1);
    t := MSIR.ValueType (a);
    z := StackZ (t);
    first: Target.Int;

  PROCEDURE PushEq (v: MSIR.Value;  READONLY c: Target.Int) =
    (* (v = c), at Int *)
    BEGIN
      Push (v);  PushIntT (c, z);  cg.compare (z, Int, M3CG.CompareOp.EQ);
    END PushEq;

  PROCEDURE PushProduct () =
    BEGIN
      Push (a);  Push (b);  cg.multiply (z);
    END PushProduct;

  PROCEDURE PushTrivial () =
    (* (a = 0) OR (a = -1), at Int: the multiplier whose test is skipped *)
    BEGIN
      PushEq (a, TInt.Zero);  PushEq (a, TInt.MOne);  cg.or (Int);
    END PushTrivial;

  PROCEDURE Widen () =
    (* the Int flag on the stack, at z *)
    BEGIN
      IF z # Int THEN cg.loophole (Int, z) END;
    END Widen;

  PROCEDURE Save (u: M3CG.Type): M3CG.Var =
    (* pop the stack into a new temp of type u, a scratch slot: what the
       instruction leaves on the stack reads it *)
    VAR v := Scratch (ScalarPool (u));
    BEGIN
      cg.store (v, 0, u, u);
      RETURN v;
    END Save;

  PROCEDURE Get (v: M3CG.Var;  u: M3CG.Type) =
    BEGIN
      cg.load (v, 0, u, u);
    END Get;

  PROCEDURE Wide () =
    (* As below, but values wider than a word (LONGINT on a 32-bit target)
       go through temps, so that at most two are on the stack at once: the
       integrated back end keeps each in a register pair, and the deep
       chains below exhaust its registers and break its bookkeeping
       (p338 on I386_NT, B68).  The CG walk keeps them in temps too. *)
    VAR r, x, d, p, tr: M3CG.Var;
    BEGIN
      CASE MSIR.InsnOp (i) OF
      | Op.IAddOverflows =>
          Push (a);  Push (b);  cg.add (z);  r := Save (z);
          Push (a);  Get (r, z);  cg.xor (z);  x := Save (z);
          Push (b);  Get (r, z);  cg.xor (z);  Get (x, z);  cg.and (z);
          PushIntT (TInt.Zero, z);  cg.compare (z, Int, M3CG.CompareOp.LT);
      | Op.ISubOverflows =>
          Push (a);  Push (b);  cg.subtract (z);  r := Save (z);
          Push (a);  Push (b);  cg.xor (z);  x := Save (z);
          Push (a);  Get (r, z);  cg.xor (z);  Get (x, z);  cg.and (z);
          PushIntT (TInt.Zero, z);  cg.compare (z, Int, M3CG.CompareOp.LT);
      | Op.IMulOverflows =>
          PushProduct ();  p := Save (z);
          PushTrivial ();  tr := Save (Int);
          Push (a);  Get (tr, Int);  Widen ();  PushIntT (TInt.One, z);
          cg.subtract (z);  cg.and (z);
          Get (tr, Int);  Widen ();  cg.or (z);  d := Save (z);
          Get (p, z);  Get (d, z);
          cg.div (z, M3CG.Sign.Unknown, M3CG.Sign.Unknown);
          Push (b);  cg.compare (z, Int, M3CG.CompareOp.NE);
          Get (tr, Int);  PushIntT (TInt.One, Int);  cg.xor (Int);
          cg.and (Int);
          PushEq (a, TInt.MOne);  PushEq (b, first);  cg.and (Int);
          cg.or (Int);
      ELSE <* ASSERT FALSE *>
      END;
    END Wide;

  BEGIN
    <* ASSERT IntBits (t) = StackBits (t) *>
    IF z = Target.Integer.cg_type
      THEN first := Target.Integer.min;
      ELSE first := Target.Longint.min;
    END;
    IF IntBits (t) > Target.Word.size THEN Wide ();  RETURN END;
    CASE MSIR.InsnOp (i) OF
    | Op.IAddOverflows =>
        (* ((a XOR r) AND (b XOR r)) < 0, r = a + b *)
        Push (a);  Push (a);  Push (b);  cg.add (z);  cg.xor (z);
        Push (b);  Push (a);  Push (b);  cg.add (z);  cg.xor (z);
        cg.and (z);
        PushIntT (TInt.Zero, z);  cg.compare (z, Int, M3CG.CompareOp.LT);
    | Op.ISubOverflows =>
        (* ((a XOR b) AND (a XOR r)) < 0, r = a - b *)
        Push (a);  Push (b);  cg.xor (z);
        Push (a);  Push (a);  Push (b);  cg.subtract (z);  cg.xor (z);
        cg.and (z);
        PushIntT (TInt.Zero, z);  cg.compare (z, Int, M3CG.CompareOp.LT);
    | Op.IMulOverflows =>
        (* (a = -1 AND b = FIRST)  OR  (a NOT IN {0, -1} AND r DIV d # b),
           r = a * b, dividing by d = 1 when a IN {0, -1} so that the test
           cannot trap: d = (a AND (t - 1)) OR t, t = ORD (a IN {0, -1}) *)
        PushProduct ();
        Push (a);  PushTrivial ();  Widen ();  PushIntT (TInt.One, z);
        cg.subtract (z);  cg.and (z);
        PushTrivial ();  Widen ();  cg.or (z);
        cg.div (z, M3CG.Sign.Unknown, M3CG.Sign.Unknown);
        Push (b);  cg.compare (z, Int, M3CG.CompareOp.NE);
        PushTrivial ();  PushIntT (TInt.One, Int);  cg.xor (Int);
        cg.and (Int);
        PushEq (a, TInt.MOne);  PushEq (b, first);  cg.and (Int);
        cg.or (Int);
    ELSE <* ASSERT FALSE *>
    END;
  END OverflowFlag;

PROCEDURE Binop (i: MSIR.Insn) =
  BEGIN
    Push (MSIR.InsnOperand (i, 0));
    Push (MSIR.InsnOperand (i, 1));
  END Binop;

PROCEDURE CmpOp (p: MSIR.CmpPred): M3CG.CompareOp =
  BEGIN
    CASE p OF
    | MSIR.CmpPred.Eq => RETURN M3CG.CompareOp.EQ;
    | MSIR.CmpPred.Ne => RETURN M3CG.CompareOp.NE;
    | MSIR.CmpPred.Slt, MSIR.CmpPred.Ult => RETURN M3CG.CompareOp.LT;
    | MSIR.CmpPred.Sle, MSIR.CmpPred.Ule => RETURN M3CG.CompareOp.LE;
    | MSIR.CmpPred.Sgt, MSIR.CmpPred.Ugt => RETURN M3CG.CompareOp.GT;
    | MSIR.CmpPred.Sge, MSIR.CmpPred.Uge => RETURN M3CG.CompareOp.GE;
    END;
  END CmpOp;

PROCEDURE FCmpOp (p: MSIR.FCmpPred): M3CG.CompareOp =
  BEGIN
    CASE p OF
    | MSIR.FCmpPred.OEq => RETURN M3CG.CompareOp.EQ;
    | MSIR.FCmpPred.OLt => RETURN M3CG.CompareOp.LT;
    | MSIR.FCmpPred.OLe => RETURN M3CG.CompareOp.LE;
    | MSIR.FCmpPred.OGt => RETURN M3CG.CompareOp.GT;
    | MSIR.FCmpPred.OGe => RETURN M3CG.CompareOp.GE;
    ELSE RETURN M3CG.CompareOp.NE;
    END;
  END FCmpOp;

(* A call of runtime hook h (bound: Lowerable checked) with one address. *)
PROCEDURE HookCall (h: MSIR.RtHook;  arg: MSIR.Value) =
  VAR q := ProcFor (MSIR.ModuleRtHook (mod, h));
  BEGIN
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    Push (arg);
    cg.pop_param (Addr);
    cg.call_direct (q, M3CG.Type.Void);
  END HookCall;

(* Jump if the integer on the stack is zero (IfZero) or not (IfNonZero).
   M3CG's if_true and if_false are for BOOLEANs: cm3cg converts the value
   to a one-bit boolean, testing only its low bit, so a header bit test
   (RH_gray, RH_dirty) or a setjmp result through them was wrong on the gcc
   backend: the read barrier never ran (B72).  These compare with 0, as the
   CG walk does a value that is not a BOOLEAN. *)
PROCEDURE IfZero (t: M3CG.IType;  l: M3CG.Label;  f: M3CG.Frequency) =
  BEGIN
    PushInt (0, t);
    cg.if_compare (t, M3CG.CompareOp.EQ, l, f);
  END IfZero;

PROCEDURE IfNonZero (t: M3CG.IType;  l: M3CG.Label;  f: M3CG.Frequency) =
  BEGIN
    PushInt (0, t);
    cg.if_compare (t, M3CG.CompareOp.NE, l, f);
  END IfNonZero;

(* Push the RefHeader word of the heap object v: its fields are at
   M3RT.RH_shift in it (D24). *)
PROCEDURE PushHeader (v: MSIR.Value) =
  BEGIN
    Push (v);
    cg.load_indirect (-Target.Address.bytes, Int, Int);
  END PushHeader;

(* The CM3 write barrier: call CheckStoreTraced unless already dirty. *)
PROCEDURE WriteBarrier (container: MSIR.Value) =
  VAR skip := cg.next_label ();
  BEGIN
    PushHeader (container);
    PushInt (Word.Shift (1, M3RT.RH_shift (M3RT.RH_dirty_offset,
                                         M3RT.RH_dirty_size)));
    cg.and (Int);
    IfNonZero (Int, skip, M3CG.Always);
    HookCall (MSIR.RtHook.CheckStoreTraced, container);
    cg.set_label (skip);
  END WriteBarrier;

(* The block read barrier after a copy (gc.load_block, #1388):
   RTHooks.CheckLoadTracedBlock (dst, map, n, stride), the element's gc map
   in the constant segment. *)
PROCEDURE BlockReadBarrier (i: MSIR.Insn) =
  VAR
    q   := ProcFor (MSIR.ModuleRtHook (mod, MSIR.RtHook.CheckLoadTracedBlock));
    off := MSIRLayout.Bytes (lay, MSIR.InsnBlockMap (i), "gc_map (block copy)");
  BEGIN
    cg.start_call_direct (q, 0, M3CG.Type.Void);
    PassArgList (ARRAY OF Arg {
      Arg {kind := ArgKind.Val, v := MSIR.InsnOperand (i, 0), t := Addr},
      Arg {kind := ArgKind.AddrOf, var := SegVar (lay.cseg), n := off, t := Addr},
      Arg {kind := ArgKind.ValAs, v := MSIR.InsnOperand (i, 1), t := Int},
      Arg {kind := ArgKind.Int, n := MSIR.InsnBlockStride (i), t := Int}});
    cg.call_direct (q, M3CG.Type.Void);
  END BlockReadBarrier;

(*------------------------------------------------- call arguments (B63) *)

(* A call's arguments are given in source order and passed in the target's:
   the integrated back end pushes each pop_param as it comes, so with
   args_left_to_right FALSE they are passed last first.  The hidden result
   parameter goes before them only when args_left_to_right =
   results_on_left. *)

TYPE
  ArgKind = {Val, ValAs, AddrOf, Load, Int, Struct};
  Arg = RECORD
    kind: ArgKind;
    v   : MSIR.Value := NIL;   (* Val, ValAs *)
    var : M3CG.Var := NIL;     (* AddrOf, Load *)
    n   : INTEGER := 0;        (* AddrOf, Load: offset; Int: value;
                                  Struct: the record's type UID *)
    t   : M3CG.Type;           (* as passed *)
  END;

PROCEDURE ArgsLeftToRight (): BOOLEAN =
  BEGIN
    RETURN Target.DefaultCall.args_left_to_right;
  END ArgsLeftToRight;

PROCEDURE ResultBeforeArgs (): BOOLEAN =
  BEGIN
    RETURN Target.DefaultCall.args_left_to_right
             = Target.DefaultCall.results_on_left;
  END ResultBeforeArgs;

PROCEDURE PassArg (READONLY a: Arg) =
  BEGIN
    CASE a.kind OF
    | ArgKind.Val    => Push (a.v);
    | ArgKind.ValAs  => PushAs (a.v, a.t);
    | ArgKind.AddrOf => cg.load_address (a.var, a.n);
    | ArgKind.Load   => cg.load (a.var, a.n, a.t, a.t);
    | ArgKind.Int    => PushInt (a.n, a.t);
    | ArgKind.Struct =>
        (* a C function's record VALUE argument: its address, which the
           back end passes as the record itself (#1539) *)
        VAR al: INTEGER;  sz := Size (MSIR.ValueType (a.v), al);
        BEGIN
          Push (a.v);
          cg.pop_struct (a.n, sz, al);
          RETURN;
        END;
    END;
    cg.pop_param (a.t);
  END PassArg;

PROCEDURE PassArgList (READONLY args: ARRAY OF Arg) =
  BEGIN
    IF ArgsLeftToRight () THEN
      FOR k := FIRST (args) TO LAST (args) DO PassArg (args[k]) END;
    ELSE
      FOR k := LAST (args) TO FIRST (args) BY -1 DO PassArg (args[k]) END;
    END;
  END PassArgList;

(* s1.A := s1.A + s0.Int * size; pop.  An element of size zero (an empty
   array or record) is at its array's address whatever the index, and
   index_address takes no zero size. *)
PROCEDURE IndexAddress (size: INTEGER) =
  BEGIN
    IF size = 0
      THEN cg.pop (Int);
      ELSE cg.index_address (Int, size);
    END;
  END IndexAddress;

(* Pass the address of res's temp as the hidden result parameter. *)
PROCEDURE PassResult (res: MSIR.Value) =
  BEGIN
    cg.load_address (Loc0 (res).var, 0);
    cg.pop_param (Addr);
  END PassResult;

(*------------------------------------------------------ checks (B57) *)

(* The checks MSIRRuntime.Expand leaves for M3CG's own check ops, which
   every M3CG back end implements as the CG walk uses them: a NIL check, a
   subscript check, and a range check with constant bounds on a value no
   wider than a word.  The rest are expanded into a compare, a branch and a
   ReportFault call. *)
PROCEDURE KeepCheck (i: MSIR.Insn): BOOLEAN =
  VAR t: MSIR.T;
  BEGIN
    IF noChecks THEN RETURN FALSE END;
    CASE MSIR.InsnOp (i) OF
    | Op.NilCheck => RETURN TRUE;
    | Op.SubscriptCheck =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        RETURN IsInt (t) AND IntBits (t) <= Target.Word.size;
    | Op.RangeCheck =>
        t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        (* an unsigned check only at a word: a narrower value is
           sign-extended on the stack, which an unsigned compare at the
           word's width would misjudge *)
        RETURN IsInt (t) AND IntBits (t) <= Target.Word.size
           AND (NOT MSIR.InsnCheckUnsigned (i) OR IntBits (t) = Target.Word.size)
           AND IsConstInt (MSIR.InsnOperand (i, 1))
           AND IsConstInt (MSIR.InsnOperand (i, 2));
    ELSE RETURN FALSE;
    END;
  END KeepCheck;

PROCEDURE IsConstInt (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN MSIR.GetValueKind (v) = ValueKind.ConstInt;
  END IsConstInt;

(* A kept check, as the M3CG check op that leaves its operand on the stack,
   then popped. *)
PROCEDURE GenCheck (i: MSIR.Insn) =
  VAR code := VAL (MSIR.InsnCheckCode (i), M3CG.RuntimeError);
      v := MSIR.InsnOperand (i, 0);  t := MSIR.ValueType (v);
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.NilCheck =>
        Push (v);
        cg.check_nil (code);
        cg.pop (Addr);
    | Op.SubscriptCheck =>
        (* 0 <= idx < bound, compared unsigned: check_index *)
        VAR z := StackZ (t);
        BEGIN
          Push (v);
          Push (MSIR.InsnOperand (i, 1));
          cg.check_index (z, code);
          cg.pop (z);
        END;
    | Op.RangeCheck =>
        VAR u := MSIR.InsnCheckUnsigned (i);
            w := IntBits (t);
            lo := MSIR.InsnOperand (i, 1);  hi := MSIR.InsnOperand (i, 2);
            noLo := MSIRRuntime.Extreme (lo, TRUE, u, w);
            noHi := MSIRRuntime.Extreme (hi, FALSE, u, w);
            z := StackZ (t);  ct := z;
        BEGIN
          IF u THEN ct := StackW (t) END;  (* compared unsigned *)
          Push (v);
          IF ct # z THEN cg.loophole (z, ct) END;
          IF noLo AND noHi THEN
            (* nothing to check *)
          ELSIF noLo THEN
            cg.check_hi (ct, MSIRLayout.Canon (MSIR.GetTIntVal (hi), w), code);
          ELSIF noHi THEN
            cg.check_lo (ct, MSIRLayout.Canon (MSIR.GetTIntVal (lo), w), code);
          ELSE
            cg.check_range (ct, MSIRLayout.Canon (MSIR.GetTIntVal (lo), w),
                            MSIRLayout.Canon (MSIR.GetTIntVal (hi), w), code);
          END;
          cg.pop (ct);
        END;
    ELSE <* ASSERT FALSE *>
    END;
  END GenCheck;

(* CASE.  A jump table (case_jump) where ShouldBeIndexed finds one worth
   building, as the CG walk did, and otherwise a chain of compares, each
   label's tests at the label's line.  The selector is not deferred
   (PushesOnce), so it is pushed from its variable as often as needed, as
   the CG walk pushed its saved value. *)
PROCEDURE GenCase (i: MSIR.Insn) =
  VAR
    sel := MSIR.InsnOperand (i, 0);
    z := StackZ (MSIR.ValueType (sel));
    n := MSIR.InsnCaseLabelCount (i);
    def := LabelOf (MSIR.InsnCaseDefault (i));
    selMin, selMax, minL, maxL: INTEGER;
  BEGIN
    MSIR.InsnCaseBounds (i, selMin, selMax);
    IF n = 0 THEN cg.jump (def);  RETURN END;
    minL := MSIR.InsnCaseLabel (i, 0).lo;
    maxL := MSIR.InsnCaseLabel (i, n - 1).hi;
    IF z = Target.Integer.cg_type AND ShouldBeIndexed (i, minL, maxL) THEN
      VAR labels := NEW (REF ARRAY OF M3CG.Label, maxL - minL + 1);
      BEGIN
        FOR j := 0 TO LAST (labels^) DO labels[j] := def END;
        FOR k := 0 TO n - 1 DO
          VAR cs := MSIR.InsnCaseLabel (i, k);  l := LabelOf (cs.block);
          BEGIN
            FOR x := cs.lo - minL TO cs.hi - minL DO labels[x] := l END;
          END;
        END;
        (* the range checks the selector's type leaves *)
        IF selMin < minL THEN
          Push (sel);  PushInt (minL, z);
          cg.if_compare (z, M3CG.CompareOp.LT, def, M3CG.Never);
        END;
        IF selMax > maxL THEN
          Push (sel);  PushInt (maxL, z);
          cg.if_compare (z, M3CG.CompareOp.GT, def, M3CG.Never);
        END;
        Push (sel);
        IF minL # 0 THEN PushInt (minL, z);  cg.subtract (z) END;
        cg.case_jump (z, labels^);
      END;
    ELSE
      (* adjacent ranges to the same block as one *)
      VAR k := 0;  next := selMin;  covered := FALSE;
          lo, hi, line, lastInt: INTEGER;  blk: MSIR.Block;
      BEGIN
        EVAL TInt.ToInt (Target.Integer.max, lastInt);
        WHILE k < n DO
          WITH cs = MSIR.InsnCaseLabel (i, k) DO
            lo := cs.lo;  hi := cs.hi;  blk := cs.block;  line := cs.line;
          END;
          INC (k);
          WHILE k < n AND MSIR.InsnCaseLabel (i, k).block = blk
                AND MSIR.InsnCaseLabel (i, k).lo = hi + 1 DO
            hi := MSIR.InsnCaseLabel (i, k).hi;  INC (k);
          END;
          IF line > 0 AND line # curLine AND inlineVal = NIL THEN
            cg.set_source_line (line);  curLine := line;
          END;
          IF next < lo THEN
            Push (sel);  PushInt (lo, z);
            cg.if_compare (z, M3CG.CompareOp.LT, def, M3CG.Never);
          END;
          covered := hi >= selMax;
          IF k = n AND covered THEN
            (* every value of the type is in a range: this one holds it *)
            cg.jump (LabelOf (blk));
          ELSE
            Push (sel);  PushInt (hi, z);
            cg.if_compare (z, M3CG.CompareOp.LE, LabelOf (blk), M3CG.Maybe);
          END;
          IF hi >= lastInt THEN next := hi ELSE next := hi + 1 END;
        END;
        IF NOT covered THEN cg.jump (def) END;
      END;
    END;
  END GenCase;

(* The CG walk's rule for a jump table: a table if the labels as
   written need at least 8 tests, and their range is at most 4096 slots
   and either small or at least 5% covered by the CASE's arms. *)
PROCEDURE ShouldBeIndexed (i: MSIR.Insn;  minL, maxL: INTEGER): BOOLEAN =
  VAR
    n := MSIR.InsnCaseLabelCount (i);
    nTests := 0;  nArms := 0;  firstInt: INTEGER;
    last: INTEGER;
    arms := NEW (REF ARRAY OF MSIR.Block, n);
    blk: MSIR.Block;  seen: BOOLEAN;
  BEGIN
    EVAL TInt.ToInt (Target.Integer.min, firstInt);
    last := firstInt;
    FOR k := 0 TO n - 1 DO
      WITH cs = MSIR.InsnCaseLabel (i, k) DO
        IF cs.lo > firstInt AND last < cs.lo - 1 THEN INC (nTests) END;
        INC (nTests);
        last := cs.hi;
        blk := cs.block;
      END;
      seen := FALSE;
      FOR a := 0 TO nArms - 1 DO
        IF arms[a] = blk THEN seen := TRUE;  EXIT END;
      END;
      IF NOT seen THEN arms[nArms] := blk;  INC (nArms) END;
    END;
    IF nTests < 8 THEN RETURN FALSE END;
    IF maxL - minL < 0 THEN RETURN FALSE END;  (* wider than half INTEGER: wrapped *)
    IF maxL - minL > 4096 THEN RETURN FALSE END;  (* no huge tables *)
    IF maxL - minL <= 256 THEN RETURN TRUE END;
    RETURN nArms * 20 > maxL - minL;
  END ShouldBeIndexed;

(* A procedure's line, before its begin_procedure, as the CG walk gives
   it: the integrated back end's COFF writer takes a procedure's first line
   from the last line before it, and marks its symbol a function only if
   that is not 0 (mklib then leaves it out of a DLL's exports: B61). *)
PROCEDURE StartLine (line: INTEGER) =
  BEGIN
    IF line <= 0 THEN line := 1 END;
    cg.set_source_line (line);
    curLine := line;
  END StartLine;

PROCEDURE LineOf (i: MSIR.Insn) =
  VAR line := MSIR.InsnSrcLine (i);
  BEGIN
    IF line > 0 AND line # curLine AND inlineVal = NIL THEN
      cg.set_source_line (line);
      curLine := line;
    END;
  END LineOf;

(* m3front's MSIRBuilder calls the C library's memcpy and memset (always
   with fill 0 and a constant size) for aggregate copies and zeroing.
   Declaring them as procedures gives C prototypes that clash with the
   compiler's built-ins (gcc warns), so they become M3CG's copy_n and zero,
   as the CG path would emit; the call's result, the destination, is the
   first operand. *)
TYPE Mem = {None, Copy, Move, Zero};

PROCEDURE MemOp (p: MSIR.Proc): Mem =
  VAR n := MSIR.ProcName (p);
  BEGIN
    IF MSIR.ProcBlockCount (p) > 0 OR n = NIL THEN RETURN Mem.None END;
    IF Text.Equal (n, "memcpy") THEN RETURN Mem.Copy END;
    IF Text.Equal (n, "memmove") THEN RETURN Mem.Move END;
    IF Text.Equal (n, "memset") THEN RETURN Mem.Zero END;
    RETURN Mem.None;
  END MemOp;

PROCEDURE GenMemCall (i: MSIR.Insn;  m: Mem) =
  VAR res := MSIR.InsnResult (i);
  BEGIN
    Push (MSIR.InsnOperand (i, 0));
    IF m = Mem.Zero THEN
      (* a constant count (Lowerable checks): M3C has no zero_n *)
      cg.zero (MSIR.GetIntVal (MSIR.InsnOperand (i, 2)), M3CG.Type.Word8);
    ELSE
      Push (MSIR.InsnOperand (i, 1));
      PushAs (MSIR.InsnOperand (i, 2), Int);
      cg.copy_n (Int, M3CG.Type.Word8, m = Mem.Move);
    END;
    IF res # NIL THEN
      Push (MSIR.InsnOperand (i, 0));
      Def (res);
    END;
  END GenMemCall;

PROCEDURE GenRet (v: MSIR.Value) =
  VAR t := MSIR.ValueType (v);
  BEGIN
    PopRaisesFrame ();
    <* ASSERT NOT IsAgg (t) *>  (* a large result goes through MSIR's
                                    Result parameter *)
    Push (v);
    cg.exit_proc (SigType (t));
  END GenRet;

(*-------------------------------------------------------------- atomics *)

(* MSIR's memory orders and read-modify-write operations are M3CG's, in
   the same order; Xchg is M3CG's exchange, not a fetch_and_op. *)
PROCEDURE MemOrd (o: MSIR.MemOrder): M3CG.MemoryOrder =
  BEGIN
    RETURN VAL (ORD (o), M3CG.MemoryOrder);
  END MemOrd;

CONST
  AtomOp = ARRAY MSIR.AtomicRMWOp OF M3CG.AtomicOp {
    M3CG.AtomicOp.Add (* Xchg: exchange *), M3CG.AtomicOp.Add,
    M3CG.AtomicOp.Sub, M3CG.AtomicOp.And, M3CG.AtomicOp.Or,
    M3CG.AtomicOp.Xor };

PROCEDURE GenAtomic (i: MSIR.Insn) =
  (* The atomic operations, as M3CG's: an operation's operands are pushed
     in the order M3CG_Ops gives, and a traced store's object (the last
     operand, when there is one) gets the write barrier first, as GcStore. *)
  VAR op := MSIR.InsnOp (i);  nOps := MSIR.InsnOperandCount (i);
      res := MSIR.InsnResult (i);  rt: MSIR.T := NIL;
      ord := MemOrd (MSIR.InsnMemOrder (i));
  BEGIN
    IF res # NIL THEN rt := MSIR.ValueType (res) END;
    CASE op OF
    | Op.AtomicFence =>
        cg.fence (ord);
    | Op.AtomicLoad =>
        Push (MSIR.InsnOperand (i, 0));
        cg.load_ordered (MType (rt), ZType (rt), ord);
        Def (res);
    | Op.AtomicStore =>
        VAR val := MSIR.InsnOperand (i, 0);  vt := MSIR.ValueType (val);
        BEGIN
          IF nOps = 3 THEN WriteBarrier (MSIR.InsnOperand (i, 2)) END;
          Push (MSIR.InsnOperand (i, 1));
          Push (val);
          cg.store_ordered (ZType (vt), MType (vt), ord);
        END;
    | Op.AtomicRMW =>
        IF nOps = 3 THEN WriteBarrier (MSIR.InsnOperand (i, 2)) END;
        Push (MSIR.InsnOperand (i, 0));
        Push (MSIR.InsnOperand (i, 1));
        IF MSIR.InsnAtomicOp (i) = MSIR.AtomicRMWOp.Xchg THEN
          cg.exchange (MType (rt), ZType (rt), ord);
        ELSE
          cg.fetch_and_op (AtomOp[MSIR.InsnAtomicOp (i)], MType (rt),
                           ZType (rt), ord);
        END;
        Def (res);
    | Op.AtomicCmpXchg =>
        VAR et := MSIR.InsnTargetType (i);
        BEGIN
          IF nOps = 4 THEN WriteBarrier (MSIR.InsnOperand (i, 3)) END;
          Push (MSIR.InsnOperand (i, 0));  (* the variable's address *)
          Push (MSIR.InsnOperand (i, 1));  (* the expected value's *)
          Push (MSIR.InsnOperand (i, 2));  (* the desired value *)
          cg.compare_exchange (MType (et), ZType (et), StackZ (rt), ord,
                               MemOrd (MSIR.InsnMemOrder2 (i)));
          Def (res);
        END;
    ELSE <* ASSERT FALSE *>
    END;
  END GenAtomic;

(* fpfloor, fpceil, fpround: a float rounded to an integral float of any
   magnitude.  M3CG has only conversions to integers.  A value below 2^63 in
   magnitude is converted to an Int64 and back.  Any other REAL, LONGREAL or
   binary64 EXTENDED is an integer already, an infinity or a NaN, and is the
   result itself.  (Most are integers from 2^52, but an x87 may hold a value
   with more bits than its type has.)
   A binary128 EXTENDED may have a fraction up to 2^112.  Below that, it is
   split at bit 56 into two parts that an Int64 holds; the upper is a
   multiple of 2^56, so it changes neither the lower's rounding nor its
   parity. *)
PROCEDURE GenRound (i: MSIR.Insn) =
  CONST Split = 56;
  VAR
    res   := MSIR.InsnResult (i);
    rt    := MSIR.ValueType (res);
    z     := RType (rt);
    pool  := ScalarPool (z);
    x     := Scratch (pool);
    high  : M3CG.Var := NIL;
    skip  := cg.next_label ();
    wide  := MSIR.BitWidth (rt) = 128;
    limit := 63;

  PROCEDURE Load (v: M3CG.Var) =
    BEGIN
      cg.load (v, 0, z, z);
    END Load;

  PROCEDURE Store (v: M3CG.Var) =
    BEGIN
      cg.store (v, 0, z, z);
    END Store;

  PROCEDURE LoadPower (n: INTEGER) =
    BEGIN
      cg.load_float (z, PowerOfTwo (n, z));
    END LoadPower;

  BEGIN
    IF wide THEN limit := 2 * Split END;
    Push (MSIR.InsnOperand (i, 0));
    Store (x);
    Load (x);
    cg.abs (z);
    LoadPower (limit);
    cg.compare (z, Int, M3CG.CompareOp.LT);  (* FALSE for a NaN *)
    cg.if_false (Int, skip, M3CG.Never);
    IF wide THEN
      (* high := the multiple of 2^56 next to x towards zero;  x := x - high.
         Both are exact. *)
      high := Scratch (pool);
      Load (x);
      LoadPower (Split);
      cg.divide (z);
      cg.cvt_int (z, Int64, M3CG.ConvertOp.Trunc);
      cg.cvt_float (Int64, z);
      LoadPower (Split);
      cg.multiply (z);
      Store (high);
      Load (x);
      Load (high);
      cg.subtract (z);
      Store (x);
    END;
    Load (x);
    cg.cvt_int (z, Int64, RoundOp[MSIR.InsnOp (i)]);
    cg.cvt_float (Int64, z);
    IF wide THEN
      Load (high);
      cg.add (z);
    END;
    Store (x);
    cg.set_label (skip);
    Load (x);
    Def (res);
  END GenRound;

PROCEDURE PowerOfTwo (n: INTEGER;  z: M3CG.RType): Target.Float =
  VAR f: Target.Float;  pre := Target.Precision.Long;  ok: BOOLEAN;
  BEGIN
    CASE z OF
    | M3CG.Type.Reel  => pre := Target.Precision.Short;
    | M3CG.Type.LReel => pre := Target.Precision.Long;
    | M3CG.Type.XReel => pre := Target.Precision.Extended;
    END;
    ok := TFloat.FloatI (TInt.One, pre, f);
    FOR k := 1 TO n DO  ok := ok AND TFloat.Add (f, f, f);  END;
    <*ASSERT ok*>
    RETURN f;
  END PowerOfTwo;

PROCEDURE GenInsn (i: MSIR.Insn) =
  VAR op := MSIR.InsnOp (i);  res := MSIR.InsnResult (i);
      nOps := MSIR.InsnOperandCount (i);  rt: MSIR.T;  a: INTEGER;
  BEGIN
    (* a deferred value is generated where its user pushes it (B59) *)
    IF IsDeferred (res) AND NOT Inlining (res) THEN RETURN END;
    IF IsDead (res) THEN RETURN END;
    (* an alloca is a declaration, hoisted to the entry block: its line,
       the statement that needed it, is not where the entry's code is *)
    IF op # Op.Alloca THEN LineOf (i) END;
    IF res # NIL THEN rt := MSIR.ValueType (res) END;
    CASE op OF
    | Op.Alloca => (* declared in GenProc *)

    | Op.AllocaDyn =>
        (* The C library's alloca: like LLVM's alloca with a run-time count,
           the memory lives until the procedure returns, and the
           conservative stack scan sees any traced references in it. *)
        cg.start_call_direct (allocaProc, 0, Addr);
        PushAs (MSIR.InsnOperand (i, 0), Int);
        cg.loophole (Int, Wrd);
        cg.pop_param (Wrd);
        cg.call_direct (allocaProc, Addr);
        Def (res);

    | Op.NilCheck, Op.SubscriptCheck, Op.RangeCheck => GenCheck (i);
    | Op.Load =>
        IF IsAgg (rt) AND Inlining (res) THEN
          (* deferred to the Store that copies it (AggLoad): its address *)
          Push (MSIR.InsnOperand (i, 0));
        ELSIF IsAgg (rt) THEN
          cg.load_address (Loc0 (res).var, 0);
          Push (MSIR.InsnOperand (i, 0));
          CopyAgg (rt);
        ELSIF IsOddInt (rt) THEN
          LoadOddInt (i, MSIR.InsnOperand (i, 0), rt);
          Def (res);
        ELSE
          VAR off: INTEGER;  local := LocalPart (i, off);
          BEGIN
            IF local # NIL THEN
              cg.load (local, off, MType (rt), ZType (rt));
            ELSE
              Push (MSIR.InsnOperand (i, 0));
              cg.load_indirect (0, MType (rt), ZType (rt));
            END;
          END;
          Def (res);
        END;
    | Op.Store, Op.GcStore =>
        VAR val := MSIR.InsnOperand (i, 0);  vt := MSIR.ValueType (val);
        BEGIN
          IF op = Op.GcStore AND nOps = 3 THEN
            WriteBarrier (MSIR.InsnOperand (i, 2));
          END;
          IF IsOddInt (vt) THEN
            StoreOddInt (i, val, vt, MSIR.InsnOperand (i, 1));
          ELSIF NOT IsAgg (vt) THEN
            VAR off: INTEGER;  local := LocalPart (i, off);
            BEGIN
              IF local # NIL THEN
                Push (val);
                cg.store (local, off, ZType (vt), MType (vt));
              ELSE
                Push (MSIR.InsnOperand (i, 1));
                Push (val);
                cg.store_indirect (0, ZType (vt), MType (vt));
              END;
            END;
          ELSIF MSIR.GetValueKind (val) IN SET OF ValueKind {
                  ValueKind.ConstNil, ValueKind.ConstStruct,
                  ValueKind.ConstAggArray } THEN
            StoreConstAgg (val, vt, MSIR.InsnOperand (i, 1));
          ELSE
            Push (MSIR.InsnOperand (i, 1));
            Push (val);
            CopyAgg (vt);
          END;
        END;
    | Op.AtomicFence, Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW,
      Op.AtomicCmpXchg =>
        GenAtomic (i);
    | Op.GcDirty =>
        WriteBarrier (MSIR.InsnOperand (i, 0));
    | Op.GcLoadBlock =>
        BlockReadBarrier (i);

    | Op.ArrayElemAddr =>
        VAR t := MSIR.ValueType (MSIR.InsnOperand (i, 0));
        BEGIN
          IF IsPtr (t) THEN t := MSIR.EltType (t) END;
          Push (MSIR.InsnOperand (i, 0));
          PushAs (MSIR.InsnOperand (i, 1), Int);
          IndexAddress (Size (MSIR.FixedArrayElt (t), a));
          Def (res);
        END;
    | Op.OpenArraySize =>
        Push (MSIR.InsnOperand (i, 0));
        cg.load_indirect (B (M3RT.OA_sizes)
                            + MSIR.GetIntVal (MSIR.InsnOperand (i, 1))
                              * Target.Integer.bytes, Int, Int);
        Def (res);
    | Op.OpenArrayElemAddr =>
        (* data + ((i0*n1 + i1)*n2 + ...) * sizeof(elt), over the row-major
           data the open-array dope describes *)
        VAR oa := MSIR.InsnOperand (i, 0);  t := MSIR.ValueType (oa);
        BEGIN
          IF IsPtr (t) THEN t := MSIR.EltType (t) END;  (* ReadDopesInPlace *)
          Push (oa);
          cg.load_indirect (B (M3RT.OA_elt_ptr), Addr, Addr);
          PushAs (MSIR.InsnOperand (i, 1), Int);
          FOR k := 1 TO MSIR.OpenArrayRank (t) - 1 DO
            Push (oa);
            cg.load_indirect (B (M3RT.OA_sizes) + k * Target.Integer.bytes,
                              Int, Int);
            cg.multiply (Int);
            PushAs (MSIR.InsnOperand (i, 1 + k), Int);
            cg.add (Int);
          END;
          IndexAddress (Size (MSIR.OpenArrayElt (t), a));
          Def (res);
        END;
    | Op.PtrAdd, Op.FieldAddr =>
        Push (MSIR.InsnOperand (i, 0));
        IF MSIR.InsnExtractIdx (i) # 0 THEN
          cg.add_offset (MSIR.InsnExtractIdx (i));
        END;
        Def (res);
    | Op.PtrAddDyn =>
        Push (MSIR.InsnOperand (i, 0));
        PushAs (MSIR.InsnOperand (i, 1), Int);
        cg.index_address (Int, 1);
        Def (res);

    | Op.IAdd => Binop (i);  cg.add (StackZ (rt));  Canon (rt);  Def (res);
    | Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows =>
        OverflowFlag (i);  Def (res);
    | Op.ISub => Binop (i);  cg.subtract (StackZ (rt));  Canon (rt);  Def (res);
    | Op.IMul => Binop (i);  cg.multiply (StackZ (rt));  Canon (rt);  Def (res);
    | Op.IDiv =>
        Binop (i);
        cg.div (StackZ (rt), M3CG.Sign.Unknown, M3CG.Sign.Unknown);
        Canon (rt);  Def (res);
    | Op.IMod =>
        Binop (i);
        cg.mod (StackZ (rt), M3CG.Sign.Unknown, M3CG.Sign.Unknown);
        Canon (rt);  Def (res);
    | Op.IUDiv, Op.IUMod =>
        Push (MSIR.InsnOperand (i, 0));  Mask (rt);
        Push (MSIR.InsnOperand (i, 1));  Mask (rt);
        IF op = Op.IUDiv
          THEN cg.div (StackW (rt), M3CG.Sign.Positive, M3CG.Sign.Positive);
          ELSE cg.mod (StackW (rt), M3CG.Sign.Positive, M3CG.Sign.Positive);
        END;
        Canon (rt);  Def (res);
    | Op.IAnd => Binop (i);  cg.and (StackZ (rt));  Def (res);
    | Op.IOr => Binop (i);  cg.or (StackZ (rt));  Def (res);
    | Op.IXor => Binop (i);  cg.xor (StackZ (rt));  Def (res);
    (* M3CG's shift and rotate counts are INTEGERs *)
    | Op.IShl =>
        Push (MSIR.InsnOperand (i, 0));
        PushAs (MSIR.InsnOperand (i, 1), Int);
        cg.shift_left (StackW (rt));  Canon (rt);  Def (res);
    | Op.ILShr =>
        Push (MSIR.InsnOperand (i, 0));
        Mask (rt);
        PushAs (MSIR.InsnOperand (i, 1), Int);
        cg.shift_right (StackW (rt));
        Canon (rt);  Def (res);
    | Op.IAShr =>
        (* x < 0: NOT (NOT x >> n); else x >> n.  The value is sign-extended,
           so this is correct for every width. *)
        VAR neg := cg.next_label ();  done := cg.next_label ();
        BEGIN
          Push (MSIR.InsnOperand (i, 0));
          PushInt (0, StackZ (rt));
          cg.if_compare (StackZ (rt), M3CG.CompareOp.LT, neg, M3CG.Maybe);
          Push (MSIR.InsnOperand (i, 0));
          PushAs (MSIR.InsnOperand (i, 1), Int);
          cg.shift_right (StackW (rt));
          Def (res);
          cg.jump (done);
          cg.set_label (neg);
          Push (MSIR.InsnOperand (i, 0));
          cg.not (StackZ (rt));
          PushAs (MSIR.InsnOperand (i, 1), Int);
          cg.shift_right (StackW (rt));
          cg.not (StackZ (rt));
          Def (res);
          cg.set_label (done);
        END;
    | Op.IRotL =>
        (* Word.Rotate's signed count, as the CG path uses: rotate_left's
           count is a word, so a negative constant count is a huge
           unsigned one, which M3C's C rejects.  Rotations are mod the stack
           width, which Lowerable makes the value's width. *)
        Push (MSIR.InsnOperand (i, 0));
        PushAs (MSIR.InsnOperand (i, 1), Int);
        cg.rotate (StackW (rt));  Def (res);
    | Op.IRotR =>
        Push (MSIR.InsnOperand (i, 0));
        PushAs (MSIR.InsnOperand (i, 1), Int);
        cg.negate (Int);
        cg.rotate (StackW (rt));
        Def (res);
    | Op.Select =>
        VAR else := cg.next_label ();  done := cg.next_label ();
        BEGIN
          Push (MSIR.InsnOperand (i, 0));
          cg.if_false (StackZ (MSIR.ValueType (MSIR.InsnOperand (i, 0))),
                       else, M3CG.Maybe);
          Push (MSIR.InsnOperand (i, 1));  Def (res);
          cg.jump (done);
          cg.set_label (else);
          Push (MSIR.InsnOperand (i, 2));  Def (res);
          cg.set_label (done);
        END;

    | Op.FAdd => Binop (i);  cg.add (RType (rt));  Def (res);
    | Op.FSub => Binop (i);  cg.subtract (RType (rt));  Def (res);
    | Op.FMul => Binop (i);  cg.multiply (RType (rt));  Def (res);
    | Op.FDiv => Binop (i);  cg.divide (RType (rt));  Def (res);
    | Op.FNeg => Push (MSIR.InsnOperand (i, 0));  cg.negate (RType (rt));  Def (res);
    | Op.FPAbs => Push (MSIR.InsnOperand (i, 0));  cg.abs (RType (rt));  Def (res);
    | Op.FPFloor, Op.FPCeil, Op.FPRound =>
        IF Inlining (res) THEN
          (* The operand of an fptosi (ChooseDeferred), as FLOOR, CEILING
             and ROUND give: the value is converted to an integer anyway. *)
          Push (MSIR.InsnOperand (i, 0));
          cg.cvt_int (RType (rt), Int64, RoundOp[op]);
          cg.cvt_float (Int64, RType (rt));
          Def (res);
        ELSE
          GenRound (i);
        END;

    | Op.ICmp =>
      IF IsWideSet (MSIR.ValueType (MSIR.InsnOperand (i, 0))) THEN
        Binop (i);
        cg.set_compare (SetBytes (MSIR.ValueType (MSIR.InsnOperand (i, 0))),
                        CmpOp (MSIR.InsnCmpPred (i)), StackZ (rt));
        Def (res);
      ELSE
        VAR z := PushCompared (i);
        BEGIN
          cg.compare (z, StackZ (rt), CmpOp (MSIR.InsnCmpPred (i)));
          Def (res);
        END;
      END;
    | Op.FCmp =>
        VAR pred := MSIR.InsnFCmpPred (i);
            ft := RType (MSIR.ValueType (MSIR.InsnOperand (i, 0)));
        BEGIN
          IF pred IN SET OF MSIR.FCmpPred {MSIR.FCmpPred.OLt, MSIR.FCmpPred.OLe} THEN
            (* a < b as b > a, as the CG walk emits it: the integrated back
               end's x87 compare gives FALSE for a NaN only in that form
               (p116b on I386_NT, B69) *)
            Push (MSIR.InsnOperand (i, 1));  Push (MSIR.InsnOperand (i, 0));
            IF pred = MSIR.FCmpPred.OLt
              THEN cg.compare (ft, StackZ (rt), M3CG.CompareOp.GT);
              ELSE cg.compare (ft, StackZ (rt), M3CG.CompareOp.GE);
            END;
          ELSE
            Binop (i);
            cg.compare (ft, StackZ (rt), FCmpOp (pred));
          END;
        END;
        Def (res);

    (* Set intrinsics (D19) on a multi-word set: the result is the address
       of its temporary, filled by M3CG's set_* ops. *)
    | Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetSymDifference =>
        VAR n := SetBytes (rt);
        BEGIN
          cg.load_address (Loc0 (res).var, 0);
          Binop (i);
          CASE op OF
          | Op.SetUnion         => cg.set_union (n);
          | Op.SetIntersect     => cg.set_intersection (n);
          | Op.SetDifference    => cg.set_difference (n);
          | Op.SetSymDifference => cg.set_sym_difference (n);
          ELSE <* ASSERT FALSE *>
          END;
        END;
    | Op.SetMember =>
        Binop (i);
        cg.set_member (SetBytes (MSIR.ValueType (MSIR.InsnOperand (i, 0))), Int);
        Def (res);
    | Op.SetSingleton, Op.SetRange =>
        VAR n := SetBytes (rt);  var := Loc0 (res).var;
        BEGIN
          cg.load_address (var, 0);
          cg.zero (n DIV Target.Integer.bytes, Int);
          cg.load_address (var, 0);
          Push (MSIR.InsnOperand (i, 0));
          IF op = Op.SetSingleton THEN
            cg.set_singleton (n, Int);
          ELSE
            Push (MSIR.InsnOperand (i, 1));
            cg.set_range (n, Int);
          END;
        END;

    | Op.Br => GoTo (i, 0);
    | Op.CondBr =>
        VAR t := MSIR.InsnBrTarget (i, 0);  f := MSIR.InsnBrTarget (i, 1);
            noT := MSIR.InsnBrArgCount (i, 0) = 0;
            noF := MSIR.InsnBrArgCount (i, 1) = 0;
            edge: M3CG.Label;
        BEGIN
          IF noT AND (t # nextBlk OR NOT noF) THEN
            BranchIf (i, TRUE, LabelOf (t));
            GoTo (i, 1);
          ELSIF noF THEN
            BranchIf (i, FALSE, LabelOf (f));
            GoTo (i, 0);
          ELSE
            edge := cg.next_label ();
            BranchIf (i, FALSE, edge);
            PassArgs (i, 0, t);
            cg.jump (LabelOf (t));
            cg.set_label (edge);
            GoTo (i, 1);
          END;
        END;
    | Op.Ret =>
        IF nOps = 0 THEN PopRaisesFrame ();  cg.exit_proc (M3CG.Type.Void);
        ELSE GenRet (MSIR.InsnOperand (i, 0));
        END;
    | Op.Typecase =>
        (* case_jump on ScanTypecase (ref, table), as the CG walk's
           TypeCaseStmt: the index of the first clause whose type the
           referent has, or of the last, ELSE, when none has it *)
        VAR q := ProcFor (MSIR.ModuleRtHook(mod, MSIR.RtHook.ScanTypecase));
            n := MSIR.InsnTypecaseClauseCount (i);
            labels := NEW (REF ARRAY OF M3CG.Label, n);
        BEGIN
          FOR k := 0 TO n - 1 DO
            labels[k] := LabelOf (MSIR.InsnTypecaseClause (i, k).block);
          END;
          cg.start_call_direct (q, 0, Int);
          PassArgList (ARRAY OF Arg {
            Arg {kind := ArgKind.Val, v := MSIR.InsnOperand (i, 0), t := Addr},
            Arg {kind := ArgKind.AddrOf, var := SegVar (lay.dseg), n := MSIRLayout.TypecaseOff (lay, i),
                 t := Addr}});
          CallDirect (q, Int);
          cg.case_jump (Int, labels^);
        END;
    | Op.Case => GenCase (i);
    | Op.UnwindTo =>
        Leave (curScope, MSIR.InsnBrTarget (i, 0), i, FALSE, NIL);
    | Op.RetThroughEnvelope =>
        IF nOps = 0 THEN Leave (curScope, NIL, NIL, TRUE, NIL);
        ELSE Leave (curScope, NIL, NIL, TRUE, MSIR.InsnOperand (i, 0));
        END;
    | Op.EndFinally => EndFinally (curScope);
    | Op.HandlerActivation =>
        (* the handled exception's activation; in FINALLY code, the one
           that entered it, or NIL if no exception did *)
        VAR e := EHOf (HandlerOwner (curScope));  nil, done: M3CG.Label;
        BEGIN
          IF MSIR.ScopeKindOf (e.s) = MSIR.ScopeKind.Except THEN
            cg.load (e.act, 0, Addr, Addr);  Def (res);
          ELSE
            nil := cg.next_label ();  done := cg.next_label ();
            cg.load (e.sel, 0, Int, Int);
            PushInt (Sel_Exc);
            cg.if_compare (Int, M3CG.CompareOp.NE, nil, M3CG.Maybe);
            cg.load (e.act, 0, Addr, Addr);  Def (res);
            cg.jump (done);
            cg.set_label (nil);
            cg.load_nil ();  Def (res);
            cg.set_label (done);
          END;
        END;
    | Op.Unreachable =>
        cg.abort (M3CG.RuntimeError.UnhandledException);

    | Op.Call =>
      IF MemOp (MSIR.InsnCallee (i)) # Mem.None THEN
        GenMemCall (i, MemOp (MSIR.InsnCallee (i)));
      ELSE
        VAR callee := MSIR.InsnCallee (i);  q := ProcFor (callee);
            rtype := ProcRetType (callee);
            agg := HasAggResult (callee);
        BEGIN
          cg.start_call_direct (q, 0, rtype);
          IF agg AND ResultBeforeArgs () THEN PassResult (res) END;
          VAR args := NEW (REF ARRAY OF Arg, nOps);
          BEGIN
            FOR k := 0 TO nOps - 1 DO
              args[k] := Arg {kind := ArgKind.Val, v := MSIR.InsnOperand (i, k),
                              t := SigType (MSIR.ValueType (MSIR.ProcParam (callee, k)))};
              IF ExternalStruct (callee, k) # 0 THEN
                args[k].kind := ArgKind.Struct;
                args[k].n := ExternalStruct (callee, k);
              END;
            END;
            PassArgList (args^);
          END;
          IF agg AND NOT ResultBeforeArgs () THEN PassResult (res) END;
          CallDirect (q, rtype);
          IF agg THEN
            (* the result is already in place; a Struct call leaves the
               hidden pointer's value, which is res's temp *)
            IF rtype = M3CG.Type.Struct THEN cg.pop (Addr) END;
          ELSIF res # NIL THEN
            IF IsInt (rt) THEN Canon (rt) END;
            Def (res);
          ELSIF rtype # M3CG.Type.Void THEN
            cg.pop (rtype);
          END;
        END;
      END;
    | Op.CallIndirect =>
        (* a procedure value is called with the Modula-3 convention: a
           large result goes through MSIR's Result parameter *)
        VAR rtype := SigType (MSIR.InsnTargetType (i));
        BEGIN
          cg.start_call_indirect (rtype, Conv (MSIR.InsnCallConv (i)));
          VAR args := NEW (REF ARRAY OF Arg, MAX (nOps - 1, 0));
          BEGIN
            FOR k := 1 TO nOps - 1 DO
              VAR v := MSIR.InsnOperand (i, k);
              BEGIN
                args[k - 1] := Arg {kind := ArgKind.Val, v := v,
                                    t := SigType (MSIR.ValueType (v))};
              END;
            END;
            PassArgList (args^);
          END;
          Push (MSIR.InsnOperand (i, 0));
          CallIndirect (rtype, Conv (MSIR.InsnCallConv (i)));
          IF res # NIL THEN
            IF IsInt (rt) THEN Canon (rt) END;
            Def (res);
          ELSIF rtype # M3CG.Type.Void THEN
            cg.pop (rtype);
          END;
        END;

    | Op.Convert =>
        VAR src := MSIR.InsnOperand (i, 0);  st := MSIR.ValueType (src);
            dt := MSIR.InsnTargetType (i);
        BEGIN
          IF dt = NIL THEN dt := rt END;
          Push (src);
          IF IsPtr (st) AND IsPtr (dt) THEN
            (* nothing *)
          ELSIF IsPtr (st) AND IsFloat (dt) THEN
            AddrToFloat (dt);
          ELSIF IsFloat (st) AND IsPtr (dt) THEN
            FloatToAddr (st);
          ELSIF IsPtr (st) THEN
            AddrToInt (dt);
          ELSIF IsPtr (dt) THEN
            (* an integer narrower than an address extends by its
               signedness (Tony, 2026-12-20): the stack holds an unsigned
               one sign-extended *)
            IF NOT MSIR.IsSignedInt (st) AND IntBits (st) < Target.Address.size THEN
              Mask (st);
            END;
            IntToAddr (st);
          ELSIF IsFloat (st) AND IsFloat (dt) THEN
            IF RType (st) # RType (dt) THEN cg.cvt_float (RType (st), RType (dt)) END;
          ELSIF IsFloat (st) THEN
            (* bitcast: reinterpret as the integer of the float's size, then
               resize to the result's stack type, zero-extending if the
               result is wider than the float *)
            cg.loophole (RType (st), FloatInt (st));
            IF StackZ (dt) # FloatInt (st) THEN
              cg.loophole (FloatInt (st), StackZ (dt));
              IF IntBits (dt) > FloatBits (st) THEN
                cg.extract_mn (StackZ (dt), FALSE, 0, FloatBits (st));
              END;
            END;
            Canon (dt);
          ELSIF IsFloat (dt) THEN
            (* an integer narrower than the float is zero-extended to it; a
               wider one is truncated (by the loophole to the float's size) *)
            IF IntBits (st) < FloatBits (dt) THEN Mask (st) END;
            IF StackZ (st) # FloatInt (dt) THEN
              cg.loophole (StackZ (st), FloatInt (dt));
              IF IntBits (st) < FloatBits (dt) AND StackBits (st) < FloatBits (dt) THEN
                cg.extract_mn (FloatInt (dt), FALSE, 0, StackBits (st));
              END;
            END;
            cg.loophole (FloatInt (dt), RType (dt));
          ELSIF IntBits (dt) > IntBits (st) AND NOT MSIR.IsSignedInt (st) THEN
            (* widening an unsigned integer (or i1) extends it by zero
               (MSIR.BuildConvert), as ZExt does *)
            IF StackZ (st) = StackZ (dt) THEN
              Mask (st);
            ELSE
              Restack (st, dt);
              cg.extract_mn (StackZ (dt), FALSE, 0, IntBits (st));
            END;
          ELSE
            Restack (st, dt);
            IF IntBits (dt) < IntBits (st) THEN Canon (dt) END;
          END;
          Def (res);
        END;
    | Op.SIToFP =>
        Push (MSIR.InsnOperand (i, 0));
        cg.cvt_float (StackZ (MSIR.ValueType (MSIR.InsnOperand (i, 0))), RType (rt));
        Def (res);
    | Op.FPToSI =>
        VAR src := MSIR.InsnOperand (i, 0);
        BEGIN
          Push (src);
          cg.cvt_int (RType (MSIR.ValueType (src)), StackZ (rt), M3CG.ConvertOp.Trunc);
          Canon (rt);
          Def (res);
        END;
    | Op.FPExt, Op.FPTrunc =>
        VAR src := MSIR.InsnOperand (i, 0);
        BEGIN
          Push (src);
          cg.cvt_float (RType (MSIR.ValueType (src)), RType (rt));
          Def (res);
        END;
    | Op.ZExt =>
        VAR src := MSIR.InsnOperand (i, 0);  st := MSIR.ValueType (src);
        BEGIN
          Push (src);
          IF StackZ (st) = StackZ (rt) THEN
            Mask (st);
          ELSE
            Restack (st, rt);
            cg.extract_mn (StackZ (rt), FALSE, 0, IntBits (st));
          END;
          Def (res);
        END;
    | Op.SExt =>
        VAR src := MSIR.InsnOperand (i, 0);  st := MSIR.ValueType (src);
        BEGIN
          Push (src);
          IF IntBits (st) = 1 THEN cg.negate (StackZ (st)) END;
          Restack (st, rt);
          Def (res);
        END;
    | Op.INarrow =>
        Push (MSIR.InsnOperand (i, 0));
        Restack (MSIR.ValueType (MSIR.InsnOperand (i, 0)), rt);
        Canon (rt);
        Def (res);
    ELSE
      <* ASSERT FALSE *>
    END;
  END GenInsn;

BEGIN
END MSIRToM3CG.
