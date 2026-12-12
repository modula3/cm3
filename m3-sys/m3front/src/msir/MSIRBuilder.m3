(* MSIRBuilder; the interface has the overview.  Sections, in order:
   state and context save/restore; FormalParam and BeginProc; variable
   access (LookupVar, LoadBlock, LoadTracedRef, LookupVarAddr); varMap
   registration; procedure lifecycle and the block cursor (EndProc,
   Abandon, CurrentBlock, helper procedures); EH scopes, goto and return;
   calls (nested, closures, direct, indirect, CheckCallee); the runtime-op
   emitters (D32-D36) and ASSERT; method calls; exception descriptors;
   type links and revelations; HookProc and the procedure registry;
   BeginModule; libc stubs, block copies and the GC block maps; value and
   type utilities; globalMap and import chains; module init; bit fields. *)

MODULE MSIRBuilder;

IMPORT MSIR, MSIRType, MSIREmit, MSIRBitLoc, MSIRPuns;
IMPORT M3ID, Type, Value, Formal, Variable, Scope, ProcType, Fmt, Target, Text, Word;
IMPORT Error;
IMPORT RunTyme, Procedure, M3FP, CaptureAnalysis, M3RT;
IMPORT TInt;
IMPORT Scanner;
IMPORT RefType, Exceptionz, Host, M3CG, Expr, TipeMap, OpenArrayType;
IMPORT RecordType, ObjectType, Field;

CONST InitVarMap   = 64;   (* initial varMap size; it grows (B55) *)
(* Initial sizes of the module-wide maps, which grow on demand: a module has
   no procedure to abandon, so an entry must never be dropped. *)
CONST InitProcMap   = 256;
CONST InitShimMap   = 64;
CONST InitGlobalMap = 256;
CONST InitNestDepth = 16;  (* nested procedures' contexts, to begin with *)

(* Each formal maps to a Param SSA value (elemType = NIL).
   Each local maps to an alloca ptr (elemType = the allocated type). *)
TYPE VarEntry = RECORD
  key:         Variable.T;
  val:         MSIR.Value;
  storageType: MSIR.T;     (* MType: narrow memory type; NIL => by-value formal *)
  wideType:    MSIR.T;     (* ZType: computation type; = TI64 for narrow ordinals *)
  signedWiden: BOOLEAN;    (* TRUE → SExt on widen; FALSE → ZExt (lo >= 0 or BOOLEAN) *)
  (* Bit-field VIEW binding: a WITH alias over a designator with no byte
     address (`WITH s = rec.bitfield`, `WITH e = packed[i]`).  bfLoc holds
     its location, the base captured once at WITH entry; reads go through
     ExtractBitLoc and writes through InsertBitLoc, matching the C backend's
     by-reference alias. *)
  isBitField:  BOOLEAN := FALSE;
  bfLoc:       MSIRBitLoc.T;
  (* WITH designator alias over a HEAP lvalue: the containing heap object,
     the designator's container at bind time (Expr.HeapLValueMSIR).  Returned
     by VarContainer so a store THROUGH the alias carries the
     generational/incremental write barrier — Table.mg Put's
     `WITH first = tbl.buckets[h] DO ... first := NEW(...)` emitted gc.store
     with no container, the young EntryList was missed by the minor GC, and
     the stage-2 driver crashed on stale TextIntTbl keys. *)
  container:   MSIR.Value := NIL;
END;

(* Saved state for one level of proc context (for nested proc compilation). *)
TYPE VarMapRef = REF ARRAY OF VarEntry;

TYPE ProcContext = RECORD
  proc:          MSIR.Proc;
  block:         MSIR.Block;
  abandoned:     BOOLEAN;
  blockSeq:      INTEGER;
  varMapN:       INTEGER;
  varMap:        VarMapRef;    (* the outer proc's, handed back on pop *)
  scope:         MSIR.Scope;   (* curScope *)
END;

TYPE ProcEntry   = RECORD
  key:  Value.T;
  val:  MSIR.Proc;
END;
TYPE GlobalEntry = RECORD
  key:         Variable.T;
  val:         MSIR.Global;
  needsLoad:   BOOLEAN := FALSE;  (* TRUE for large indirect globals: struct holds ptr-to-data *)
  dataType:    MSIR.T  := NIL;   (* actual element type for indirect globals; used for typed ptr *)
  importBind:  TEXT    := NIL;   (* non-NIL for import chain entries: owning module binder name *)
  varByteOff:  INTEGER := 0;     (* byte offset of variable in imported module's interface struct *)
  varMSIRType: MSIR.T  := NIL;  (* stored element type for import chain entries *)
END;

VAR
  curProc:          MSIR.Proc  := NIL;
  curBlock:         MSIR.Block := NIL;
  abandoned:        BOOLEAN    := FALSE;
  blockSeq:         INTEGER    := 0;

  (* Saved contexts for nested proc compilation. *)
  procContextStack := NEW (REF ARRAY OF ProcContext, InitNestDepth);
  procContextDepth: INTEGER := 0;

  varMap:  VarMapRef := NIL;      (* grows with GrowVarMap *)
  varMapN: INTEGER := 0;


  (* The EH scope new blocks go in (D26); NIL: the proc's root. *)
  curScope: MSIR.Scope := NIL;

  procMap:  REF ARRAY OF ProcEntry := NEW (REF ARRAY OF ProcEntry, InitProcMap);
  procMapN: INTEGER := 0;


TYPE ShimEntry = RECORD key: Value.T; val: MSIR.Proc END;
VAR
  shimMap:  REF ARRAY OF ShimEntry := NEW (REF ARRAY OF ShimEntry, InitShimMap);
  shimMapN: INTEGER := 0;

VAR globalMap:  REF ARRAY OF GlobalEntry :=
                  NEW (REF ARRAY OF GlobalEntry, InitGlobalMap);
  globalMapN: INTEGER := 0;

VAR
  constArraySeq:  INTEGER := 0;

  memcpyProc: MSIR.Proc := NIL;  (* lazy C memcpy stub *)
  (* the value of the last call with a hidden result, and the temporary it
     was loaded from (CallResultAddr) *)
  lastResultLoad, lastResultTemp: MSIR.Value := NIL;
  memmoveProc: MSIR.Proc := NIL; (* lazy C memmove stub *)
  memcmpProc: MSIR.Proc := NIL;  (* lazy C memcmp stub *)
  memsetProc: MSIR.Proc := NIL;  (* lazy C memset stub *)

PROCEDURE IsScalarType(mt: MSIR.T): BOOLEAN =
  (* TRUE for types safe to pass by value as a capture param.
     Integer and float widths are pure values; Ptr covers UNTRACED REF, ADDRESS,
     and procedure values (addrspace 0).  GcRef (addrspace 1) is excluded: traced
     references must remain on the stack so the conservative GC scanner finds them. *)
  BEGIN
    CASE MSIR.Kind(mt) OF
    | MSIR.TypeKind.I1,  MSIR.TypeKind.I8,  MSIR.TypeKind.I16, MSIR.TypeKind.I32,
      MSIR.TypeKind.I64, MSIR.TypeKind.W8,  MSIR.TypeKind.W16, MSIR.TypeKind.W32,
      MSIR.TypeKind.W64, MSIR.TypeKind.F32, MSIR.TypeKind.F64, MSIR.TypeKind.F128,
      MSIR.TypeKind.Ptr, MSIR.TypeKind.Enum => RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END IsScalarType;

(* Called on failed BeginProc after we've already pushed the outer context.
   Restores the outer proc's state so the caller can continue normally. *)
PROCEDURE PopBeginContext() =
  BEGIN
    IF procContextDepth <= 0 THEN RETURN END;
    DEC(procContextDepth);
    WITH ctx = procContextStack[procContextDepth] DO
      curProc          := ctx.proc;
      curBlock         := ctx.block;
      abandoned        := ctx.abandoned;
      blockSeq         := ctx.blockSeq;
      varMapN          := ctx.varMapN;
      curScope         := ctx.scope;
      varMap           := ctx.varMap;
    END;
  END PopBeginContext;

(* The MSIR parameter for a formal of MSIR type pt.  VAR and READONLY
   formals are passed by reference (a READONLY one, scalar or not, as the C
   backend and Formal.EmitArgMSIR pass it, so a READONLY designator
   aliases its actual, p031); a VALUE open array by the address of its
   dope; a large VALUE formal Copied, by the address of its actual, unless
   it is a record and the procedure a C function (cabi), which takes it by
   value as C does (CRecord).  BeginProc, closure shims and procedure stubs share it, so a
   definition and its callers agree on the signature. *)
PROCEDURE FormalParam(READONLY info: Formal.Info;  pt: MSIR.T;
                      cabi := FALSE): MSIR.Param =
  VAR p: MSIR.Param;
  BEGIN
    p.name := "a." & M3ID.ToText(info.name);
    CASE info.mode OF
    | Formal.Mode.mVALUE =>
        p.mode := MSIR.ParamMode.ByValue;
        IF MSIR.Kind(pt) = MSIR.TypeKind.OpenArray THEN
          p.type := MSIR.TPtr(pt);
        ELSIF MSIR.IsLarge(pt) AND NOT (cabi AND CRecord(pt)) THEN
          p.mode := MSIR.ParamMode.Copied;  p.type := MSIR.TPtr(pt);
        ELSE
          p.type := pt;
        END;
    | Formal.Mode.mVAR =>
        p.mode := MSIR.ParamMode.Var;       p.type := MSIR.TPtr(pt);
    | Formal.Mode.mREADONLY =>
        p.mode := MSIR.ParamMode.Readonly;  p.type := MSIR.TPtr(pt);
    END;
    RETURN p;
  END FormalParam;

(* Whether a procedure with result type resultT, a C function if cabi,
   returns it through a hidden Result parameter. *)
PROCEDURE ResultByRef(resultT: MSIR.T;  cabi := FALSE): BOOLEAN =
  BEGIN
    RETURN MSIR.IsLarge(resultT) AND NOT (cabi AND CRecord(resultT));
  END ResultByRef;

(* Whether a C function takes and returns a value of type t as C does,
   by value: a record.  C has no array or set values (an array formal is
   a pointer), so a C function takes and returns those as a Modula-3
   procedure does, by address (#1655). *)
PROCEDURE CRecord(t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.Kind(t) = MSIR.TypeKind.Struct;
  END CRecord;

(* The hidden result parameter of a procedure whose result type is
   resultT: parameter 0, a pointer to the caller's fresh temporary. *)
PROCEDURE ResultParam(resultT: MSIR.T): MSIR.Param =
  BEGIN
    RETURN MSIR.Param{name := "_result", type := MSIR.TPtr(resultT),
                      mode := MSIR.ParamMode.Result};
  END ResultParam;

(* Whether p returns its result through a hidden Result parameter. *)
PROCEDURE HasResultParam(p: MSIR.Proc): BOOLEAN =
  BEGIN
    RETURN MSIR.ProcParamCount(p) > 0
       AND MSIR.ProcParamMode(p, 0) = MSIR.ParamMode.Result;
  END HasResultParam;

(* The procedure's result type as the source has it: the type its Result
   parameter points to, if it has one. *)
PROCEDURE SourceResultType(p: MSIR.Proc): MSIR.T =
  BEGIN
    IF HasResultParam(p) THEN
      RETURN MSIR.EltType(MSIR.ValueType(MSIR.ProcParam(p, 0)));
    END;
    RETURN MSIR.ProcResultType(p);
  END SourceResultType;

PROCEDURE ResultType(): MSIR.T =
  BEGIN
    IF curProc = NIL THEN RETURN NIL END;
    RETURN SourceResultType(curProc);
  END ResultType;

PROCEDURE ArgModes(formals: Value.T;  n: INTEGER): REF ARRAY OF MSIR.ParamMode =
  VAR r := NEW(REF ARRAY OF MSIR.ParamMode, n);  info: Formal.Info;
      pt: MSIR.T;
  BEGIN
    FOR k := 0 TO n - 1 DO
      r[k] := MSIR.ParamMode.ByValue;
      IF formals # NIL THEN
        Formal.Split(formals, info);
        pt := MSIRType.TranslateVar(info.type);
        IF pt # NIL THEN r[k] := FormalParam(info, pt).mode END;
        formals := formals.next;
      END;
    END;
    RETURN r;
  END ArgModes;

PROCEDURE BeginProc(name: TEXT;
                    formals: Value.T;
                    syms: Scope.T;
                    result: Type.T;
                    isExternal: BOOLEAN;
                    captures: CaptureAnalysis.T := NIL): BOOLEAN =
  VAR
    info:          Formal.Info;
    nFormals:      INTEGER := 0;
    nCaptures:     INTEGER := 0;
    f:             Value.T;
    resultT:       MSIR.T;
    pBase:         INTEGER;  (* param index of the first formal *)
    nRes:          INTEGER;  (* 1 if there is a hidden Result parameter *)
    caps:          REF ARRAY OF CaptureAnalysis.Capture;
    reuseProc:     MSIR.Proc;
  BEGIN
    IF NOT MSIREmit.IsEnabled() THEN RETURN FALSE END;
    (* Push current state if we're already inside a proc (nested proc). *)
    IF curProc # NIL THEN
      GrowContextStack ();
      WITH ctx = procContextStack[procContextDepth] DO
        ctx.proc       := curProc;
        ctx.block      := curBlock;
        ctx.abandoned  := abandoned;
        ctx.blockSeq   := blockSeq;
        ctx.varMapN    := varMapN;
        ctx.scope      := curScope;
        ctx.varMap     := varMap;
        varMap         := NIL;   (* the inner proc gets its own *)
      END;
      INC(procContextDepth);
      (* The caller (Procedure.GenBodyMSIR) now passes the canonical
         Value.GlobalName — already fully qualified (module + enclosing procs +
         a scope number for shadowed siblings), matching the call site's
         LookupOrCreateProc name.  So no parent-prefix reconstruction here; doing
         it would double-qualify and (for shadowed procs) still diverge from the
         call site. *)
    END;
    abandoned      := FALSE;
    varMapN        := 0;
    curScope       := NIL;
    blockSeq       := 0;

    resultT := MSIRType.TranslateResult(result);
    IF resultT = NIL THEN
      PopBeginContext();
      RETURN FALSE;
    END;
    (* A large result goes through the hidden Result parameter, first:
       the parameters are [result, captures…, formals…], and the procedure
       returns void (MSIR.ParamMode). *)
    nRes := ORD(ResultByRef(resultT));

    IF captures = NIL THEN caps := NIL
    ELSE caps := CaptureAnalysis.GetCaptures(captures)
    END;
    IF caps = NIL THEN nCaptures := 0
    ELSE nCaptures := NUMBER(caps^)
    END;
    pBase := nRes + nCaptures;

    f := formals;
    WHILE f # NIL DO INC(nFormals); f := f.next END;

    VAR params := NEW(REF ARRAY OF MSIR.Param, pBase + nFormals);
    BEGIN
      IF nRes = 1 THEN
        params[0] := ResultParam(resultT);
        resultT := MSIR.TVoid();
      END;
      (* Lambda-lifted capture params.
         Read-only scalar captures pass by value (Integer, Float, Ptr).
         Written or aggregate captures pass a typed ptr so callers can do
         typed GEP/subscript without needing a fallback retype heuristic. *)
      FOR i := 0 TO nCaptures - 1 DO
        VAR v:  Variable.T := caps[i].var;
            vt: Type.T;  vg, vi, vlhs: BOOLEAN;
            mt: MSIR.T;
            bfStat: MSIRBitLoc.T;
        BEGIN
          Variable.Split(v, vt, vg, vi, vlhs);
          mt := MSIRType.Translate(Variable.StorageType(v));
          (* "c.x": the captured variable's name, for debuggers (MSIRToLLVM,
             MSIRToM3CG show it as x); unique among the captures *)
          params[nRes + i].name := "c." & Value.GlobalName(v, dots := FALSE, with_module := FALSE);
          FOR j := 0 TO i - 1 DO
            IF Text.Equal(params[nRes + j].name, params[nRes + i].name) THEN
              params[nRes + i].name := params[nRes + i].name & "_" & Fmt.Int(i);  EXIT;
            END;
          END;
          params[nRes + i].mode := MSIR.ParamMode.ByValue;
          IF CapturedBitLoc(v, bfStat) THEN
            (* a bit-field WITH alias: the address of its view slot (B50) *)
            params[nRes + i].type := MSIR.TPtr(MSIR.TVoid());
          ELSIF NOT caps[i].written AND mt # NIL AND IsScalarType(mt) THEN
            (* By-value scalar capture: use ZType (computation width), not MType.
               The value passed in is always ZType (LookupVar widens; the outer
               var's own slot is ZType), so the param, the closure-env spill
               slot, and the shim's reload must all be ZType to match (p048). *)
            params[nRes + i].type := MSIRType.ComputeType(vt);  (* by value *)
          ELSIF mt # NIL THEN
            params[nRes + i].type := MSIR.TPtr(mt); (* typed ptr to storage *)
          ELSE
            params[nRes + i].type := MSIR.TPtr(MSIR.TVoid()); (* unknown type *)
          END;
        END;
      END;
      (* Regular explicit formals, shifted past capture params. *)
      f := formals;
      FOR i := 0 TO nFormals - 1 DO
        Formal.Split(f, info);
        VAR pt := MSIRType.TranslateVar(info.type);
        BEGIN
          IF pt = NIL THEN
            PopBeginContext();
            RETURN FALSE;
          END;
          params[i + pBase] := FormalParam(info, pt);
        END;
        f := f.next;
      END;

      (* If LookupOrCreateProc already built a bodyless stub with this name
         (because the proc was called before its body was compiled), reuse
         that stub as curProc so the definition and the call-site reference
         the same MSIR.Proc object and end up at the same LLVM symbol.
         Only fall through to the uniqueness rename when no bodyless stub
         exists — that path handles genuinely duplicate proc names (e.g.
         sequential BEGIN...END blocks that happen to share a generated name). *)
      reuseProc := NIL;
      FOR i := 0 TO procMapN - 1 DO
        VAR pn := MSIR.ProcName(procMap[i].val); BEGIN
          IF pn # NIL AND Text.Equal(pn, name)
             AND MSIR.ProcBlockCount(procMap[i].val) = 0 THEN
            reuseProc := procMap[i].val;
            EXIT;
          END;
        END;
      END;
      IF reuseProc # NIL THEN
        curProc := reuseProc;
        (* The stub was built by LookupOrCreateProc from the source formals only
           (nFormals); the real definition also has lambda-lifted
           capture params.  Widen the reused stub's param list to the full set
           so the capture/formal bindings below (ProcParam by index) are in
           range and the definition's signature matches the call site (whose
           capture args came from the pre-registered capture list). *)
        MSIR.ProcSetParams(curProc, params^);
      ELSE
        (* Ensure unique LLVM function name; multiple Modula-3 procs of the
           same name at the same nesting level would produce an "invalid
           redefinition" llc error. *)
        VAR uniqueName := name;  nameCounter := 1;
        BEGIN
          LOOP
            VAR clash := FALSE;
            BEGIN
              FOR i := 0 TO procMapN - 1 DO
                VAR pn := MSIR.ProcName(procMap[i].val); BEGIN
                  IF pn # NIL AND Text.Equal(pn, uniqueName) THEN
                    clash := TRUE;  EXIT;
                  END;
                END;
              END;
              IF NOT clash THEN EXIT END;
            END;
            INC(nameCounter);
            uniqueName := name & "__" & Fmt.Int(nameCounter);
          END;
          name := uniqueName;
        END;
        curProc := MSIR.NewProc(name, params^, resultT);
      END;
      (* The hidden result parameter's record, for a debugger. *)
      IF nRes = 1 THEN
        MSIR.ProcSetResultDbg(curProc, MSIRType.DbgType(result));
      END;
      (* A capture passed by address is the captured variable, to a
         debugger as to the code: describe it as a VAR formal is. *)
      FOR i := 0 TO nCaptures - 1 DO
        VAR v: Variable.T := caps[i].var;  vt: Type.T;  vg, vi, vlhs: BOOLEAN;
            bfStat: MSIRBitLoc.T;  pt := params[nRes + i].type;
        BEGIN
          Variable.Split(v, vt, vg, vi, vlhs);
          IF MSIR.Kind(pt) = MSIR.TypeKind.Ptr
             AND MSIR.Kind(MSIR.EltType(pt)) # MSIR.TypeKind.Void
             AND NOT CapturedBitLoc(v, bfStat) THEN
            MSIR.SetParamDbgType(curProc, nRes + i, MSIRType.DbgType(vt));
          END;
        END;
      END;
      curBlock := MSIR.NewBlock("entry", ARRAY OF MSIR.BlockParam{});
      MSIR.ProcAddBlock(curProc, curBlock);
      IF NOT isExternal THEN
        MSIR.ProcSetLinkage(curProc, MSIR.Linkage.Internal);
      END;
      VAR srcFile: TEXT;  srcLine: INTEGER;
      BEGIN
        Scanner.Here(srcFile, srcLine);
        IF srcFile # NIL AND srcLine > 0 THEN
          MSIR.ProcSetSrcLoc(curProc, srcFile, srcLine);
          MSIR.SetCurrentSrcLine(srcLine);
        END;
      END;

      (* For nested procs: bind capture params in the inner proc's varMap.
         Read-only scalar captures: param holds the value directly (elemType=NIL).
         Written or aggregate captures: param holds a ptr; loads go through it.
         Use nCaptures > 0 (not isNested) because GenBody may call BeginProc
         at procContextDepth=0 — after the outer proc's EndProc — even for
         genuinely nested procs that have capture params. *)
      IF nCaptures > 0 THEN
        FOR i := 0 TO nCaptures - 1 DO
          VAR v:  Variable.T := caps[i].var;
              vt: Type.T;  vg, vi, vlhs: BOOLEAN;
              mt: MSIR.T;
              bfStat: MSIRBitLoc.T;
          BEGIN
            Variable.Split(v, vt, vg, vi, vlhs);
            mt := MSIRType.Translate(Variable.StorageType(v));
            IF CapturedBitLoc(v, bfStat) THEN
              BindCapturedBitField(v, MSIR.ProcParam(curProc, nRes + i), bfStat);
            ELSIF mt # NIL THEN
              GrowVarMap ();
              varMap[varMapN].key := v;
              varMap[varMapN].isBitField := FALSE;  (* slot reused: clear stale flag *)
              varMap[varMapN].val := MSIR.ProcParam(curProc, nRes + i);
              IF NOT caps[i].written AND IsScalarType(mt) THEN
                varMap[varMapN].storageType := NIL;  (* by-value: return param directly *)
                varMap[varMapN].wideType    := NIL;
                varMap[varMapN].signedWiden := FALSE;
                varMap[varMapN].container   := NIL;
              ELSE
                varMap[varMapN].storageType := mt;   (* ptr: load through it *)
                varMap[varMapN].wideType    := mt;
                varMap[varMapN].signedWiden := FALSE;
                varMap[varMapN].container   := NIL;
              END;
              INC(varMapN);
            END;
          END;
        END;
      END;

      (* Bind formals and locals in one pass over the proc scope, mirroring the
         CG path's scope enumeration.  Do NOT resolve formals via Scope.LookUp:
         LookUp marks the symbol used and, while Scanner.in_main, spuriously
         fires the "<*UNUSED*> symbol used" warning for <*UNUSED*> formals (a
         diff the CG path never produces — p269/p270/p280).  BindFormalMSIR
         self-locates its parameter by name, so scope-list order is fine. *)
      VAR sv: Value.T := Scope.ToList(syms);
      BEGIN
        WHILE sv # NIL DO
          TYPECASE sv OF
          | Variable.T(svv) =>
              IF Variable.IsFormal(svv) THEN
                Variable.BindFormalMSIR(svv, curProc, curBlock);
              ELSE
                EVAL Variable.AddLocalMSIR(svv, curBlock);
              END;
          ELSE
          END;
          sv := sv.next;
        END;
      END;
    END;
    RETURN TRUE;
  END BeginProc;

PROCEDURE LookupVar(v: Variable.T): MSIR.Value =
  (* Centralized ordinal-read widening: every variable VALUE read — local,
     global, formal, WITH-alias, captured, via VarExpr OR NamedExpr OR a
     qualified reference — returns the ZType (machine width).  Local allocas
     already widen internally; globals/captured-by-value return narrow MType, so
     widen here.  This is the single choke point that lets binops assume uniform
     machine-width operands (no per-op coercion band-aids). *)
  VAR res := LookupVarRaw(v);
      t   := Value.TypeOf(v);
      zt  : MSIR.T;
  BEGIN
    IF res = NIL OR t = NIL THEN RETURN res END;
    zt := MSIRType.ComputeType(t);
    IF zt # NIL AND MSIR.BitWidth(zt) > 0
       AND MSIR.BitWidth(MSIR.ValueType(res)) > 0
       AND NOT MSIR.Equal(zt, MSIR.ValueType(res)) THEN
      res := CoerceToMSIR(CurrentBlock(), res, zt);
    END;
    RETURN res;
  END LookupVar;

PROCEDURE LookupVarRaw(v: Variable.T): MSIR.Value =
  VAR gv: MSIR.Value;  gt: MSIR.T;
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN
        IF varMap[i].isBitField THEN
          (* Bit-field WITH alias: extract from the captured base each read. *)
          RETURN ExtractBitLoc(varMap[i].bfLoc);
        ELSIF varMap[i].storageType = NIL THEN
          RETURN varMap[i].val;   (* by-value formal: return param directly *)
        ELSE
          (* Local alloca: load as storageType (MType), widen to wideType (ZType).
             A traced reference is loaded as the front end decides (D30):
             gc.load for a global or indirect variable (a byref formal, a
             WITH alias bound to a designator: `WITH wr = Stdio.stdout`, a
             REF ARRAY element), a plain load for one in the frame (a local,
             or a captured local of an enclosing procedure, reached through
             its capture pointer like the C walk's static link). *)
          VAR slotT := MSIR.ValueType(varMap[i].val);
          BEGIN
            IF MSIR.Kind(slotT) = MSIR.TypeKind.GcSlot THEN
              RETURN LoadTracedRef(varMap[i].val,
                                   MSIR.TGcRef(MSIR.EltType(slotT)),
                                   Expr.VarLoadNeedsBarrier(v));
            ELSIF MSIR.Kind(varMap[i].storageType) = MSIR.TypeKind.GcRef THEN
              RETURN LoadTracedRef(varMap[i].val, varMap[i].storageType,
                                   Expr.VarLoadNeedsBarrier(v));
            END;
          END;
          (* A WITH alias of a packed element (WITH d = a[i], a: ARRAY OF
             BITS 8 FOR BOOLEAN): the address's element type is the storage
             (i8), narrower or wider than the alias type's (i1).  Load at
             the storage width and fit to the alias's value type (B47). *)
          VAR pt := MSIR.ValueType(varMap[i].val);
              st := varMap[i].storageType;
              et: MSIR.T := NIL;
          BEGIN
            IF MSIR.Kind(pt) = MSIR.TypeKind.Ptr THEN et := MSIR.EltType(pt) END;
            IF et # NIL AND st # NIL
               AND MSIR.Kind(et) >= MSIR.TypeKind.I1
               AND MSIR.Kind(et) <= MSIR.TypeKind.W64
               AND MSIR.Kind(st) >= MSIR.TypeKind.I1
               AND MSIR.Kind(st) <= MSIR.TypeKind.W64
               AND MSIR.BitWidth(et) # MSIR.BitWidth(st) THEN
              VAR raw := MSIR.BuildLoad(CurrentBlock(), "", et, varMap[i].val);
                  tgt := varMap[i].wideType;
              BEGIN
                IF tgt = NIL THEN tgt := st END;
                RETURN CoerceToMSIR(CurrentBlock(), raw, tgt);
              END;
            END;
          END;
          VAR loaded := MSIR.BuildLoad(CurrentBlock(), "", varMap[i].storageType, varMap[i].val);
          BEGIN
            IF NOT MSIR.Equal(varMap[i].storageType, varMap[i].wideType) THEN
              IF varMap[i].signedWiden
                THEN RETURN MSIR.BuildSExt(CurrentBlock(), "", loaded, varMap[i].wideType)
                ELSE RETURN MSIR.BuildZExt(CurrentBlock(), "", loaded, varMap[i].wideType)
              END;
            END;
            RETURN loaded;
          END;
        END;
      END;
    END;
    FOR i := 0 TO globalMapN - 1 DO
      IF globalMap[i].key = v THEN
        IF globalMap[i].importBind # NIL THEN
          (* Import chain: load the import ptr, GEP to the var, load the value. *)
          VAR addr := ImportChainAddr(globalMap[i].importBind, globalMap[i].varByteOff);
          VAR mt   := globalMap[i].varMSIRType;
          BEGIN
            IF addr = NIL THEN RETURN NIL END;
            IF globalMap[i].needsLoad THEN
              (* Large indirect imported global: the slot holds a ptr to the
                 storage; load the ptr, then load the value through it. *)
              VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
              BEGIN
                IF globalMap[i].dataType # NIL THEN
                  VAR typedPtr := MSIR.RetypeValue(dataPtr,
                                    MSIR.TPtr(globalMap[i].dataType));
                  BEGIN
                    RETURN MSIR.BuildLoad(CurrentBlock(), "", globalMap[i].dataType, typedPtr);
                  END;
                END;
                RETURN dataPtr;
              END;
            END;
            IF mt = NIL THEN RETURN NIL END;
            (* Traced ref imported global: as the front end decides (D30). *)
            IF MSIR.Kind(mt) = MSIR.TypeKind.GcRef THEN
              RETURN LoadTracedRef(addr, mt, Expr.VarLoadNeedsBarrier(v));
            END;
            RETURN MSIR.BuildLoad(CurrentBlock(), "", mt, addr);
          END;
        END;
        gv := MSIR.GlobalValue(globalMap[i].val);
        IF globalMap[i].needsLoad THEN
          (* Large indirect global: struct field holds ptr-to-data.
             Load the ptr, then load the value through it. *)
          VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), gv);
          BEGIN
            IF globalMap[i].dataType # NIL THEN
              VAR typedPtr := MSIR.RetypeValue(dataPtr,
                                MSIR.TPtr(globalMap[i].dataType));
              BEGIN
                RETURN MSIR.BuildLoad(CurrentBlock(), "", globalMap[i].dataType, typedPtr);
              END;
            END;
            gt := MSIR.GlobalType(globalMap[i].val);
            RETURN MSIR.BuildLoad(CurrentBlock(), "", gt, dataPtr);
          END;
        ELSIF MSIR.Kind(MSIR.ValueType(gv)) = MSIR.TypeKind.GcSlot THEN
          RETURN LoadTracedRef(gv, MSIR.TGcRef(MSIR.EltType(MSIR.ValueType(gv))),
                               Expr.VarLoadNeedsBarrier(v));
        ELSE
          gt := MSIR.GlobalType(globalMap[i].val);
          (* Traced ref in the module's own globals: as the front end
             decides (D30). *)
          IF MSIR.Kind(gt) = MSIR.TypeKind.GcRef THEN
            RETURN LoadTracedRef(gv, gt, Expr.VarLoadNeedsBarrier(v));
          END;
          RETURN MSIR.BuildLoad(CurrentBlock(), "", gt, gv);
        END;
      END;
    END;
    RETURN NIL;
  END LookupVarRaw;

PROCEDURE LoadBlock(addr: MSIR.Value;  ty: MSIR.T;  t: Type.T;
                    barrier: BOOLEAN): MSIR.Value =
  VAR info: Type.Info;  tmp: MSIR.Value;
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN NIL END;
    (* An open array's value is its dope, not its elements: no block. *)
    IF barrier AND NOT OpenArrayType.Is(t) THEN
      EVAL Type.CheckInfo(t, info);
      IF info.size > 0 AND info.size MOD Target.Byte = 0
         AND BlockMapFor(t) # NIL THEN
        tmp := MSIR.BuildAlloca(CurrentBlock(), "", ty);
        EmitMemcpy(tmp, addr, info.size DIV Target.Byte);
        EmitLoadBlock(tmp, t);
        RETURN MSIR.BuildLoad(CurrentBlock(), "", ty, tmp);
      END;
    END;
    (* No barrier, as the front end decided: a load that records it. *)
    IF MSIR.HoldsGcRef(ty) THEN
      RETURN MSIR.BuildUnbarrieredLoad(CurrentBlock(), "", ty, addr);
    END;
    RETURN MSIR.BuildLoad(CurrentBlock(), "", ty, addr);
  END LoadBlock;

PROCEDURE LoadCopied(addr: MSIR.Value;  ty: MSIR.T): MSIR.Value =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN NIL END;
    IF MSIR.HoldsGcRef(ty) THEN
      RETURN MSIR.BuildUnbarrieredLoad(CurrentBlock(), "", ty, addr);
    END;
    RETURN MSIR.BuildLoad(CurrentBlock(), "", ty, addr);
  END LoadCopied;

PROCEDURE LoadTracedRef(addr: MSIR.Value;  refT: MSIR.T;
                        barrier: BOOLEAN): MSIR.Value =
  VAR want: MSIR.T;
  BEGIN
    IF barrier THEN
      want := MSIR.TGcSlot(MSIR.EltType(refT));
      IF NOT MSIR.Equal(MSIR.ValueType(addr), want) THEN
        addr := MSIR.RetypeValue(addr, want);
      END;
      RETURN MSIR.BuildGcLoad(CurrentBlock(), "", addr);
    END;
    want := MSIR.TPtr(refT);
    IF MSIR.Kind(MSIR.ValueType(addr)) # MSIR.TypeKind.Ptr THEN
      addr := MSIR.RetypeValue(addr, want);
    END;
    RETURN MSIR.BuildUnbarrieredLoad(CurrentBlock(), "", refT, addr);
  END LoadTracedRef;

PROCEDURE LookupVarAddr(v: Variable.T): MSIR.Value =
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN
        IF varMap[i].isBitField THEN
          (* Bit-field WITH alias has no plain lvalue; writes go through
             BitLocOfVar (Expr.BitLocMSIR) and InsertBitLoc. *)
          RETURN NIL;
        END;
        IF varMap[i].storageType = NIL THEN
          Abandon("cannot store to by-value formal in MSIR v0: "
                  & Value.GlobalName (v, dots := TRUE, with_module := FALSE));
          RETURN NIL;
        END;
        RETURN varMap[i].val;   (* alloca ptr (typed as ptr(storageType)) *)
      END;
    END;
    FOR i := 0 TO globalMapN - 1 DO
      IF globalMap[i].key = v THEN
        IF globalMap[i].importBind # NIL THEN
          (* Import chain: load the import ptr, GEP to the var's address.
             Retype to Ptr(varMSIRType) so subscript/field accesses get a
             typed pointer instead of ptr void. *)
          VAR addr := ImportChainAddr(globalMap[i].importBind, globalMap[i].varByteOff);
              mt   := globalMap[i].varMSIRType;
          BEGIN
            IF addr = NIL THEN RETURN NIL END;
            IF globalMap[i].needsLoad THEN
              (* Large indirect imported global: the import-chain slot holds a
                 POINTER to the separately-allocated storage; load through it. *)
              VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
              BEGIN
                IF globalMap[i].dataType # NIL THEN
                  RETURN MSIR.RetypeValue(dataPtr, MSIR.TPtr(globalMap[i].dataType));
                END;
                RETURN dataPtr;
              END;
            END;
            IF mt # NIL THEN RETURN MSIR.RetypeValue(addr, MSIR.TPtr(mt)) END;
            RETURN addr;
          END;
        END;
        VAR ref := MSIR.GlobalValue(globalMap[i].val);
        BEGIN
          IF globalMap[i].needsLoad THEN
            (* Large indirect global: the struct field holds a ptr-to-data.
               Load it to get the address of the actual variable storage.
               Retype to a typed pointer when we know the actual element type. *)
            VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), ref);
            BEGIN
              IF globalMap[i].dataType # NIL THEN
                RETURN MSIR.RetypeValue(dataPtr, MSIR.TPtr(globalMap[i].dataType));
              END;
              RETURN dataPtr;
            END;
          END;
          RETURN ref;
        END;
      END;
    END;
    RETURN NIL;
  END LookupVarAddr;

PROCEDURE UniqueLocalName(rawName: TEXT): TEXT =
  (* Return rawName if no existing varMap entry resolves to the same LLVM SSA
     name in the current function.  If there is a clash, append ".<N>" for the
     smallest N >= 1 that is free.  Both alloca values (name = "%foo") and
     param values (name = "foo") are checked by stripping a leading '%'. *)
  VAR suffix := 0;
      name   := rawName;
      clash  : BOOLEAN;
      vn     : TEXT;
  BEGIN
    LOOP
      clash := FALSE;
      FOR i := 0 TO varMapN - 1 DO
        vn := MSIR.ValueName(varMap[i].val);
        IF Text.Length(vn) > 0 AND Text.GetChar(vn, 0) = '%' THEN
          vn := Text.Sub(vn, 1);
        END;
        IF Text.Equal(vn, name) THEN clash := TRUE;  EXIT END;
      END;
      IF NOT clash AND NOT ProcHasSlot(name) THEN RETURN name END;
      INC(suffix);
      name := rawName & "." & Fmt.Int(suffix);
    END;
  END UniqueLocalName;

(* Whether the current procedure already has a slot named "%" & name: one
   out of scope now (an earlier WITH's or block's), or one no variable
   names (a WITH alias), which varMap does not hold.  An LLVM function's
   local names are one namespace. *)
PROCEDURE ProcHasSlot(name: TEXT): BOOLEAN =
  VAR b: MSIR.Block;  i: MSIR.Insn;  want := "%" & name;
  BEGIN
    IF curProc = NIL THEN RETURN FALSE END;
    FOR bi := 0 TO MSIR.ProcBlockCount(curProc) - 1 DO
      b := MSIR.ProcBlock(curProc, bi);
      FOR j := 0 TO MSIR.BlockInsnCount(b) - 1 DO
        i := MSIR.BlockInsn(b, j);
        IF MSIR.InsnOp(i) = MSIR.Op.Alloca
          AND Text.Equal(MSIR.ValueName(MSIR.InsnResult(i)), want) THEN
          RETURN TRUE;
        END;
      END;
    END;
    RETURN FALSE;
  END ProcHasSlot;

PROCEDURE AddLocal(v: Variable.T): BOOLEAN =
  (* Delegate to Variable.AddLocalMSIR — the single canonical registration
     path for all scalar locals. *)
  BEGIN
    RETURN Variable.AddLocalMSIR(v, CurrentBlock());
  END AddLocal;

PROCEDURE BindVarAddr(v: Variable.T; addr: MSIR.Value; elemType: MSIR.T;
                      container: MSIR.Value := NIL) =
  (* WITH designator: addr is already a pointer to the target; no alloca widening. *)
  BEGIN
    GrowVarMap ();
    varMap[varMapN].key         := v;
    varMap[varMapN].isBitField  := FALSE;  (* slot reused: clear stale flag *)
    varMap[varMapN].val         := addr;
    varMap[varMapN].storageType := elemType;
    varMap[varMapN].wideType    := elemType;  (* WITH aliases keep natural type *)
    varMap[varMapN].signedWiden := FALSE;
    varMap[varMapN].container   := container;
    INC(varMapN);
  END BindVarAddr;

(* Captured bit-field aliases (B50).  A WITH alias of a designator with no
   byte address is a bit location (base, bitOff, width, type, and for a
   packed array element idx and containerBits).  When a nested procedure
   captures it, the enclosing procedure stores the run-time parts, base and
   idx, in a two-word view slot and passes the slot's address as the
   capture; the nested procedure loads them and rebinds the alias with the
   static parts, which it finds here: it may be compiled when the enclosing
   procedure's context has already gone (see BeginProc). *)
VAR
  capturedBF  : REF ARRAY OF RECORD v: Variable.T;  loc: MSIRBitLoc.T END;
  capturedBFN : INTEGER := 0;

PROCEDURE NoteCapturedBitField(v: Variable.T;  READONLY loc: MSIRBitLoc.T) =
  BEGIN
    IF capturedBF = NIL THEN
      capturedBF := NEW(REF ARRAY OF RECORD v: Variable.T;  loc: MSIRBitLoc.T END, 8);
    ELSIF capturedBFN >= NUMBER(capturedBF^) THEN
      VAR n := NEW(REF ARRAY OF RECORD v: Variable.T;  loc: MSIRBitLoc.T END,
                   2 * capturedBFN);
      BEGIN
        SUBARRAY(n^, 0, capturedBFN) := capturedBF^;
        capturedBF := n;
      END;
    END;
    capturedBF[capturedBFN].v   := v;
    capturedBF[capturedBFN].loc := loc;
    INC(capturedBFN);
  END NoteCapturedBitField;

PROCEDURE CapturedBitLoc(v: Variable.T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  (* TRUE if v is a bit-field alias that nested procedures capture through
     a view; loc gets its static parts. *)
  BEGIN
    FOR i := capturedBFN - 1 TO 0 BY -1 DO
      IF capturedBF[i].v = v THEN loc := capturedBF[i].loc;  RETURN TRUE END;
    END;
    RETURN FALSE;
  END CapturedBitLoc;

PROCEDURE BitFieldView(v: Variable.T): MSIR.Value =
  (* The view slot of v in the current procedure, if v is a captured
     bit-field alias here; NIL otherwise. *)
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN
        IF varMap[i].isBitField THEN RETURN varMap[i].bfLoc.view END;
        RETURN NIL;
      END;
    END;
    RETURN NIL;
  END BitFieldView;

PROCEDURE BindVarBitField(v: Variable.T;  READONLY loc: MSIRBitLoc.T;
                          captured := FALSE) =
  VAR l := loc;
  BEGIN
    GrowVarMap ();
    IF captured AND l.view = NIL THEN
      VAR b    := CurrentBlock();
          ptrT := MSIR.TPtr(MSIR.TVoid());
          view := MSIR.BuildAlloca(b, "", TFixedArrayI(2, ptrT));
      BEGIN
        MSIR.BuildStore(b, l.base, MSIR.BuildPtrAdd(b, "", view, 0));
        IF l.idx # NIL THEN
          MSIR.BuildStore(b, l.idx,
            MSIR.BuildPtrAdd(b, "", view, Target.Address.bytes));
        END;
        l.view := view;
        NoteCapturedBitField(v, l);
      END;
    END;
    varMap[varMapN].key         := v;
    varMap[varMapN].val         := l.base;
    varMap[varMapN].storageType := NIL;
    varMap[varMapN].wideType    := NIL;
    varMap[varMapN].signedWiden := FALSE;
    varMap[varMapN].container   := NIL;
    varMap[varMapN].isBitField  := TRUE;
    varMap[varMapN].bfLoc       := l;
    INC(varMapN);
  END BindVarBitField;

PROCEDURE BindCapturedBitField(v: Variable.T;  view: MSIR.Value;
                               READONLY stat: MSIRBitLoc.T) =
  (* In a nested procedure's prologue: rebind the captured bit-field alias v
     from the view slot its caller passed (B50). *)
  VAR l := stat;  b := CurrentBlock();
  BEGIN
    l.view := view;
    l.base := LoadAs(b, MSIR.ValueType(stat.base),
                     MSIR.BuildPtrAdd(b, "", view, 0));
    IF stat.idx # NIL THEN
      l.idx := LoadAs(b, MSIR.ValueType(stat.idx),
                      MSIR.BuildPtrAdd(b, "", view, Target.Address.bytes));
    END;
    BindVarBitField(v, l);
  END BindCapturedBitField;

PROCEDURE LoadAs(b: MSIR.Block;  t: MSIR.T;  addr: MSIR.Value): MSIR.Value =
  (* A traced reference in a view slot is reloaded without a barrier, as a
     traced value held on the stack is. *)
  BEGIN
    IF MSIR.Kind(t) = MSIR.TypeKind.GcRef THEN
      RETURN MSIR.BuildUnbarrieredLoad(b, "", t, addr);
    END;
    RETURN MSIR.BuildLoad(b, "", t, addr);
  END LoadAs;

PROCEDURE IsBitFieldVar(v: Variable.T): BOOLEAN =
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN RETURN varMap[i].isBitField END;
    END;
    RETURN FALSE;
  END IsBitFieldVar;

PROCEDURE BitLocOfVar(v: Variable.T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN
        IF NOT varMap[i].isBitField THEN RETURN FALSE END;
        loc := varMap[i].bfLoc;
        RETURN TRUE;
      END;
    END;
    RETURN FALSE;
  END BitLocOfVar;

PROCEDURE EndProc() =
  VAR resultT: MSIR.T;
  BEGIN
    IF curProc = NIL THEN RETURN END;
    IF NOT abandoned
       AND curBlock # NIL
       AND NOT MSIR.BlockIsTerminated(curBlock) THEN
      (* Implicit fall-through at end of body: emit `ret` for void procs;
         emit `unreachable` for value-returning procs (the source omits a
         return path, which is a runtime error in M3 if reached). *)
      resultT := SourceResultType(curProc);
      IF resultT # NIL AND MSIR.Kind(resultT) = MSIR.TypeKind.Void THEN
        MSIR.BuildRet(CurrentBlock(), NIL);
      ELSE
        MSIR.BuildUnreachable(CurrentBlock());
      END;
    END;
    IF NOT abandoned THEN
      MSIREmit.AddProc(curProc);
    ELSE
      (* Abandoned: emit an unreachable stub so the linker still finds the
         symbol.  This prevents undefined-symbol link errors when the proc is
         called from other procs in the same module that compiled successfully.
         Add `unreachable` to the current (partial) block, then emit. *)
      IF curBlock # NIL AND NOT MSIR.BlockIsTerminated(curBlock) THEN
        MSIR.BuildUnreachable(CurrentBlock());
      END;
      MSIREmit.AddProc(curProc);
      (* Keep in procMap so callers in this module find the stub definition
         rather than creating a fresh external reference. *)
    END;
    (* Pop saved outer proc context if we're returning from a nested proc. *)
    IF procContextDepth > 0 THEN
      DEC(procContextDepth);
      WITH ctx = procContextStack[procContextDepth] DO
        curProc          := ctx.proc;
        curBlock         := ctx.block;
        abandoned        := ctx.abandoned;
        blockSeq         := ctx.blockSeq;
        varMapN          := ctx.varMapN;
        curScope         := ctx.scope;
        varMap           := ctx.varMap;
      END;
    ELSE
      curProc          := NIL;
      curBlock         := NIL;
      abandoned        := FALSE;
      varMapN          := 0;
      curScope         := NIL;
      MSIR.SetCurrentSrcLine(0);
    END;
  END EndProc;

PROCEDURE Abandon(reason: TEXT) =
  VAR pname: TEXT;
  BEGIN
    IF NOT abandoned THEN
      IF curProc # NIL
        THEN pname := MSIR.ProcName(curProc)
        ELSE pname := "<no-proc>"
      END;
      (* In MSIRObj/MSIRAsm mode the MSIR lowering IS the object code, so an
         abandon mid-procedure leaves truncated/malformed IR (its symptom is the
         verifier's "empty block").  There is no C fallback, so fail the build
         with the root reason rather than silently emitting a broken module.
         In parallel emission (@M3m3front-msir, backend = C) the C output is
         authoritative, so abandons stay informational. *)
      IF MSIREmit.Authoritative () THEN
        Error.Msg ("MSIR cannot compile " & pname & ": " & reason);
      END;
      (* The module now holds an `unreachable` stub for this procedure (see
         EndProc), so it must not be lowered as the unit's code: @M3msircg
         would otherwise report it lowered and run the stub.  Marking the
         module incomplete makes MSIRToM3CG.Lowerable fall back to C. *)
      IF MSIREmit.CurrentModule () # NIL THEN
        MSIR.ModuleSetIncomplete (MSIREmit.CurrentModule (),
                                  "abandoned " & pname & ": " & reason);
      END;
      abandoned := TRUE;
    END;
  END Abandon;

PROCEDURE InProc(): BOOLEAN =
  BEGIN
    RETURN curProc # NIL AND NOT abandoned;
  END InProc;

PROCEDURE IsAbandoned(): BOOLEAN =
  BEGIN RETURN abandoned END IsAbandoned;


PROCEDURE VarContainer(v: Variable.T): MSIR.Value =
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN RETURN varMap[i].container END;
    END;
    RETURN NIL;
  END VarContainer;


PROCEDURE CurrentProc(): MSIR.Proc =
  BEGIN RETURN curProc END CurrentProc;

PROCEDURE CurrentBlock(): MSIR.Block =
  BEGIN
    IF curBlock # NIL AND MSIR.BlockIsTerminated(curBlock) THEN
      INC(blockSeq);
      VAR dead := MSIR.NewBlock("dead." & Fmt.Int(blockSeq),
                                ARRAY OF MSIR.BlockParam{});
      BEGIN
        MSIR.ProcAddBlock(curProc, dead);
        IF curScope # NIL THEN MSIR.BlockSetScope(dead, curScope) END;
        curBlock := dead;
      END;
    END;
    RETURN curBlock;
  END CurrentBlock;

PROCEDURE NewBlock(label: TEXT): MSIR.Block =
  VAR b: MSIR.Block;  uniq: TEXT;
  BEGIN
    INC(blockSeq);
    uniq := label & "." & Fmt.Int(blockSeq);
    b := MSIR.NewBlock(uniq, ARRAY OF MSIR.BlockParam{});
    MSIR.ProcAddBlock(curProc, b);
    IF curScope # NIL THEN MSIR.BlockSetScope(b, curScope) END;
    RETURN b;
  END NewBlock;

PROCEDURE NewBlockWithParam(label: TEXT;  paramName: TEXT;  paramType: MSIR.T): MSIR.Block =
  VAR b: MSIR.Block;  uniq: TEXT;
  BEGIN
    INC(blockSeq);
    uniq := label & "." & Fmt.Int(blockSeq);
    b := MSIR.NewBlock(uniq,
           ARRAY OF MSIR.BlockParam{MSIR.BlockParam{
                                       name := paramName & "." & Fmt.Int(blockSeq),
                                       type := paramType}});
    MSIR.ProcAddBlock(curProc, b);
    IF curScope # NIL THEN MSIR.BlockSetScope(b, curScope) END;
    RETURN b;
  END NewBlockWithParam;

PROCEDURE SetCurrentBlock(b: MSIR.Block) =
  BEGIN
    curBlock := b;
  END SetCurrentBlock;

PROCEDURE BeginHelperProc(p: MSIR.Proc;  entry: MSIR.Block) =
  (* Save the whole current context (procedure, block, EH scope, abandoned
     flag, variable map), as BeginProc does for a nested procedure, and
     start the helper p with a fresh one; EndHelperProc restores it. *)
  BEGIN
    GrowContextStack ();
    WITH ctx = procContextStack[procContextDepth] DO
      ctx.proc       := curProc;
      ctx.block      := curBlock;
      ctx.abandoned  := abandoned;
      ctx.blockSeq   := blockSeq;
      ctx.varMapN    := varMapN;
      ctx.scope      := curScope;
      ctx.varMap     := varMap;
      varMap         := NIL;   (* the inner proc gets its own *)
    END;
    INC(procContextDepth);
    curProc   := p;
    curBlock  := entry;
    curScope  := NIL;
    abandoned := FALSE;
    varMapN   := 0;
  END BeginHelperProc;

PROCEDURE EndHelperProc() =
  (* Back to the context BeginHelperProc saved. *)
  BEGIN
    PopBeginContext();
  END EndHelperProc;

PROCEDURE CurrentBlockTerminated(): BOOLEAN =
  BEGIN
    RETURN MSIR.BlockIsTerminated(curBlock);
  END CurrentBlockTerminated;

(*----------------------------------------------------------- EH scopes *)

PROCEDURE CurrentScope(): MSIR.Scope =
  BEGIN
    IF curScope # NIL THEN RETURN curScope END;
    RETURN MSIR.ProcScope(curProc);
  END CurrentScope;

PROCEDURE SetScope(s: MSIR.Scope): MSIR.Scope =
  VAR prev := curScope;
  BEGIN
    curScope := s;
    RETURN prev;
  END SetScope;

PROCEDURE NewScope(kind: MSIR.ScopeKind;  parent: MSIR.Scope;
                   owner: MSIR.Scope := NIL): MSIR.Scope =
  BEGIN
    RETURN MSIR.NewScope(curProc, kind, parent, owner);
  END NewScope;

PROCEDURE EmitGoto(target: MSIR.Block;  READONLY args: ARRAY OF MSIR.Value) =
  BEGIN
    IF MSIR.BlockScope(target) = CurrentScope() THEN
      MSIR.BuildBr(CurrentBlock(), target, args);
    ELSE
      MSIR.BuildUnwindTo(CurrentBlock(), target, args);
    END;
  END EmitGoto;

PROCEDURE EmitRet(v: MSIR.Value) =
  BEGIN
    IF v # NIL AND HasResultParam(curProc) THEN
      (* into the caller's fresh temporary, then return void; inside a
         FINALLY the store precedes it, and a FINALLY that raises leaves
         only the temporary, which the caller discards *)
      MSIR.BuildStore(CurrentBlock(), v, MSIR.ProcParam(curProc, 0));
      v := NIL;
    END;
    IF MSIR.ScopeIndex(CurrentScope()) = 0 THEN
      MSIR.BuildRet(CurrentBlock(), v);
    ELSE
      MSIR.BuildRetThroughEnvelope(CurrentBlock(), v);
    END;
  END EmitRet;

PROCEDURE EmitNestedCall(name: TEXT;  callee: MSIR.Proc;
                         caps: REF ARRAY OF CaptureAnalysis.Capture;
                         READONLY args: ARRAY OF MSIR.Value): MSIR.Value =
  (* Build capture args from the outer proc's varMap, then call.
     Read-only scalar captures are passed by value; others by pointer. *)
  VAR
    nCaps   : INTEGER;
    allArgs : REF ARRAY OF MSIR.Value;
    v       : Variable.T;
    vt      : Type.T;  vg, vi, vlhs: BOOLEAN;
    mt      : MSIR.T;
    bfStat  : MSIRBitLoc.T;
  BEGIN
    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;
    allArgs := NEW(REF ARRAY OF MSIR.Value, nCaps + NUMBER(args));
    FOR i := 0 TO nCaps - 1 DO
      v := caps[i].var;
      Variable.Split(v, vt, vg, vi, vlhs);
      mt := MSIRType.Translate(Variable.StorageType(v));
      IF CapturedBitLoc(v, bfStat) THEN
        allArgs[i] := BitFieldView(v);   (* the alias's view slot (B50) *)
      ELSIF NOT caps[i].written AND mt # NIL AND IsScalarType(mt) THEN
        allArgs[i] := LookupVar(v);   (* pass the current value *)
      ELSE
        allArgs[i] := LookupVarAddr(v);  (* pass the alloca address *)
      END;
      IF allArgs[i] = NIL THEN
        Abandon("capture var not found in outer proc varMap");
        RETURN NIL;
      END;
    END;
    FOR i := 0 TO NUMBER(args) - 1 DO allArgs[nCaps + i] := args[i] END;
    RETURN EmitCall(name, callee, allArgs^);
  END EmitNestedCall;

PROCEDURE GetOrCreateClosureShim(v: Value.T;  nested: MSIR.Proc;
                                   caps: REF ARRAY OF CaptureAnalysis.Capture;
                                   procType: Type.T): MSIR.Proc =
  (* Build a shim function  @F__shim([result,] ptr %__env, explicit_params…)
     that unpacks env and calls the lambda-lifted nested proc
     F([result,] captures…, explicit_params…), passing its own result
     pointer and Copied formals straight through. *)
  VAR
    ptrT    := MSIR.TPtr(MSIR.TVoid());
    AP      := Target.Address.bytes;
    nCaps   : INTEGER;
    nFormals: INTEGER;
    nRes    : INTEGER;
    resultT : MSIR.T;
    params  : REF ARRAY OF MSIR.Param;
    shimProc: MSIR.Proc;
    shimBlk : MSIR.Block;
    shimName: TEXT;
    envP    : MSIR.Value;
    capArgs : REF ARRAY OF MSIR.Value;
    allArgs : REF ARRAY OF MSIR.Value;
    f       : Value.T;
    info    : Formal.Info;
  BEGIN
    FOR i := 0 TO shimMapN - 1 DO
      IF shimMap[i].key = v THEN RETURN shimMap[i].val END;
    END;

    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;
    resultT := MSIRType.TranslateResult(ProcType.Result(procType));
    IF resultT = NIL THEN RETURN NIL END;
    nRes := ORD(ResultByRef(resultT));

    (* Count explicit formals. *)
    f := ProcType.Formals(procType);
    nFormals := 0;
    WHILE f # NIL DO INC(nFormals); f := f.next END;

    (* params: [result,] [ptr %__env, explicit_formals…] *)
    params := NEW(REF ARRAY OF MSIR.Param, nRes + 1 + nFormals);
    IF nRes = 1 THEN
      params[0] := ResultParam(resultT);
      resultT := MSIR.TVoid();
    END;
    params[nRes].name := "__env";
    params[nRes].type := ptrT;
    params[nRes].mode := MSIR.ParamMode.ByValue;
    f := ProcType.Formals(procType);
    FOR i := 0 TO nFormals - 1 DO
      Formal.Split(f, info);
      VAR pt := MSIRType.TranslateVar(info.type);
      BEGIN
        IF pt = NIL THEN RETURN NIL END;
        params[nRes + 1 + i] := FormalParam(info, pt);
        f := f.next;
      END;
    END;

    shimName := MSIR.ProcName(nested) & "__shim";

    (* Save outer proc context. *)
    IF curProc # NIL THEN
      GrowContextStack ();
      WITH ctx = procContextStack[procContextDepth] DO
        ctx.proc       := curProc;
        ctx.block      := curBlock;
        ctx.abandoned  := abandoned;
        ctx.blockSeq   := blockSeq;
        ctx.varMapN    := varMapN;
        ctx.scope      := curScope;
        ctx.varMap     := varMap;
        varMap         := NIL;   (* the inner proc gets its own *)
      END;
      INC(procContextDepth);
    END;

    abandoned      := FALSE;
    varMapN        := 0;
    curScope       := NIL;
    blockSeq       := 0;

    shimProc := MSIR.NewProc(shimName, params^, resultT);
    shimBlk  := MSIR.NewBlock("entry", ARRAY OF MSIR.BlockParam{});
    MSIR.ProcAddBlock(shimProc, shimBlk);
    MSIR.ProcSetLinkage(shimProc, MSIR.Linkage.Internal);
    curProc  := shimProc;
    curBlock := shimBlk;

    (* Unpack capture env: env follows the result pointer. *)
    envP := MSIR.ProcParam(shimProc, nRes);
    capArgs := NEW(REF ARRAY OF MSIR.Value, nCaps);
    FOR k := 0 TO nCaps - 1 DO
      VAR v_k  := caps[k].var;
          vt   : Type.T;  vg, vi, vlhs: BOOLEAN;
          mt   : MSIR.T;
          slot : MSIR.Value;
          ptr  : MSIR.Value;
          bfStat: MSIRBitLoc.T;
      BEGIN
        Variable.Split(v_k, vt, vg, vi, vlhs);
        mt   := MSIRType.Translate(Variable.StorageType(v_k));
        (* slot 0 is the frame variable's address (BuildClosureValue) *)
        slot := MSIR.BuildPtrAdd(CurrentBlock(), "", envP, (k + 1) * AP);
        ptr  := MSIR.BuildLoad(CurrentBlock(), "", ptrT, slot);
        IF CapturedBitLoc(v_k, bfStat) THEN
          capArgs[k] := ptr;   (* the alias's view slot (B50) *)
        ELSIF NOT caps[k].written AND mt # NIL AND IsScalarType(mt) THEN
          (* Reload the by-value scalar capture at ZType to match the env slot
             and the nested proc's (now ZType) capture param (p048). *)
          capArgs[k] := MSIR.BuildLoad(CurrentBlock(), "", MSIRType.ComputeType(vt), ptr);
        ELSE
          capArgs[k] := ptr;
        END;
      END;
    END;

    (* Build allArgs: [result,] [caps…, explicit_formals…]. *)
    allArgs := NEW(REF ARRAY OF MSIR.Value, nRes + nCaps + nFormals);
    IF nRes = 1 THEN allArgs[0] := MSIR.ProcParam(shimProc, 0) END;
    FOR k := 0 TO nCaps - 1 DO allArgs[nRes + k] := capArgs[k] END;
    FOR i := 0 TO nFormals - 1 DO
      allArgs[nRes + nCaps + i] := MSIR.ProcParam(shimProc, nRes + 1 + i);
    END;

    (* A large result is already in the caller's temporary. *)
    MSIR.BuildRet(CurrentBlock(), MSIR.BuildCall(CurrentBlock(), "", nested, allArgs^));

    (* Register shim with module. *)
    VAR m := MSIREmit.CurrentModule();
    BEGIN
      IF m # NIL THEN MSIR.ModuleAddProc(m, shimProc) END;
    END;

    (* Restore outer proc context. *)
    IF procContextDepth > 0 THEN
      DEC(procContextDepth);
      WITH ctx = procContextStack[procContextDepth] DO
        curProc          := ctx.proc;
        curBlock         := ctx.block;
        abandoned        := ctx.abandoned;
        blockSeq         := ctx.blockSeq;
        varMapN          := ctx.varMapN;
        curScope         := ctx.scope;
        varMap           := ctx.varMap;
      END;
    ELSE
      curProc  := NIL;
      curBlock := NIL;
    END;

    IF shimMapN >= NUMBER (shimMap^) THEN
      VAR n := NEW (REF ARRAY OF ShimEntry, 2 * shimMapN);
      BEGIN SUBARRAY (n^, 0, shimMapN) := shimMap^;  shimMap := n END;
    END;
    shimMap[shimMapN].key := v;
    shimMap[shimMapN].val := shimProc;
    INC(shimMapN);
    RETURN shimProc;
  END GetOrCreateClosureShim;

PROCEDURE BuildClosureValue(v: Value.T; procType: Type.T;
                            caps: REF ARRAY OF CaptureAnalysis.Capture): MSIR.Value =
  VAR
    ptrT     := MSIR.TPtr(MSIR.TVoid());
    intT     := MSIR.TI(Target.Integer.size);
    IP       := Target.Integer.bytes;
    AP       := Target.Address.bytes;
    clSize   := IP + AP + AP;
    b        : MSIR.Block;
    msirProc : MSIR.Proc;
    nCaps    : INTEGER;
    shim     : MSIR.Proc;
    envAlloca: MSIR.Value;
    clAlloca : MSIR.Value;
    markerV  : MSIR.Value;
  BEGIN
    IF NOT InProc() THEN RETURN NIL END;
    msirProc := LookupOrCreateProc(v, procType);
    IF msirProc = NIL THEN RETURN NIL END;
    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;

    shim := GetOrCreateClosureShim(v, msirProc, caps, procType);
    IF shim = NIL THEN
      Abandon("BuildClosureValue: shim creation failed");
      RETURN NIL;
    END;
    IF abandoned THEN RETURN NIL END;

    b := CurrentBlock();

    (* The environment: the address of the frame variable of the scope the
       procedure is declared in (Procedure.FrameVar), which stands for the
       activation the closure is of, then a slot for each capture.  Two
       closures of one procedure are equal if they are of one activation
       (EqualExpr reads slot 0); the capture slots say nothing of that, a
       scalar captured by value being in a temporary of its own at each
       place a closure is built. *)
    envAlloca := MSIR.BuildAlloca(b, "", TFixedArrayI(nCaps + 1, ptrT));
    VAR fv := Procedure.FrameVar(v);  tok: MSIR.Value := NIL;
    BEGIN
      IF fv # NIL THEN
        tok := LookupVarAddr(fv);
        IF tok = NIL THEN
          Abandon("BuildClosureValue: the frame variable of the procedure's "
                  & "scope is not in reach");
          RETURN NIL;
        END;
      ELSE
        tok := MSIR.ConstNil(ptrT);
      END;
      MSIR.BuildStore(b, tok, MSIR.BuildPtrAdd(b, "", envAlloca, 0));
    END;
    IF nCaps > 0 THEN
      FOR k := 0 TO nCaps - 1 DO
        VAR capVar  := caps[k].var;
            vt      : Type.T;  vg, vi, vlhs: BOOLEAN;
            mt      : MSIR.T;
            capAddr : MSIR.Value;
            bfStat  : MSIRBitLoc.T;
        BEGIN
          Variable.Split(capVar, vt, vg, vi, vlhs);
          mt := MSIRType.Translate(Variable.StorageType(capVar));
          IF CapturedBitLoc(capVar, bfStat) THEN
            capAddr := BitFieldView(capVar);   (* the alias's view slot (B50) *)
            IF capAddr = NIL THEN
              Abandon("BuildClosureValue: bit-field alias has no view");
              RETURN NIL;
            END;
          ELSIF NOT caps[k].written AND mt # NIL AND IsScalarType(mt) THEN
            (* Scalar read-only capture: no alloca exists for it (it was passed
               by value).  Spill the current value to a fresh stack slot so the
               closure env can hold a stable pointer.  The shim will reload the
               value through this pointer when invoking the nested proc. *)
            VAR tmp := MSIR.BuildAlloca(b, "", MSIRType.ComputeType(vt));
                val := LookupVar(capVar);   (* ZType; slot must match (p048) *)
            BEGIN
              IF val = NIL THEN
                Abandon("BuildClosureValue: scalar cap var not found");
                RETURN NIL;
              END;
              MSIR.BuildStore(b, val, tmp);
              capAddr := tmp;
            END;
          ELSE
            capAddr := LookupVarAddr(capVar);
            IF capAddr = NIL THEN
              Abandon("BuildClosureValue: cap var not in outer proc varMap");
              RETURN NIL;
            END;
          END;
          MSIR.BuildStore(b, capAddr,
                          MSIR.BuildPtrAdd(b, "", envAlloca, (k + 1) * AP));
        END;
      END;
    END;

    (* Allocate closure struct as [clSize x i8]. *)
    clAlloca := MSIR.BuildAlloca(b, "", TFixedArrayI(clSize, MSIR.TI(8)));

    (* Store CL_marker = -1 at byte offset 0. Use BuildPtrAdd(…,0) to get a
       TPtr(TVoid()) destination so the verifier's type-match check is skipped. *)
    markerV := MSIR.ConstInt(intT, M3RT.CL_marker_value);
    MSIR.BuildStore(b, markerV, MSIR.BuildPtrAdd(b, "", clAlloca, 0));

    (* Store CL_proc = shim at byte offset IP. *)
    MSIR.BuildStore(b, MSIR.ConstProcRef(shim),
                    MSIR.BuildPtrAdd(b, "", clAlloca, IP));

    (* Store CL_frame = envAlloca at byte offset IP+AP. *)
    MSIR.BuildStore(b, envAlloca,
                    MSIR.BuildPtrAdd(b, "", clAlloca, IP + AP));

    RETURN clAlloca;
  END BuildClosureValue;

PROCEDURE ProcIdentity(v: MSIR.Value;  VAR code, frame: MSIR.Value) =
  VAR
    ptrT  := MSIR.TPtr(MSIR.TVoid());
    intT  := MSIR.TI(Target.Integer.size);
    IP    := Target.Integer.bytes;
    AP    := Target.Address.bytes;
    none  := ARRAY [0 .. -1] OF MSIR.Value {};
    b     : MSIR.Block;
    codeSlot, frameSlot, frameAt, shim, env, tag: MSIR.Value;
    chk, cl, join: MSIR.Block;
  BEGIN
    IF NOT MSIR.Equal(MSIR.ValueType(v), ptrT) THEN
      v := MSIR.RetypeValue(v, ptrT);
    END;
    IF MSIR.GetValueKind(v) = MSIR.ValueKind.ConstProc THEN
      (* a procedure that is not nested, named: no closure *)
      code := v;  frame := MSIR.ConstNil(ptrT);
      RETURN;
    END;
    (* The two results are merged through slots: block parameters are not
       lowered to phis. *)
    b := CurrentBlock();
    codeSlot  := MSIR.BuildAlloca(b, "", ptrT);
    frameSlot := MSIR.BuildAlloca(b, "", ptrT);
    frameAt   := MSIR.BuildPtrAdd(b, "", frameSlot, 0);  (* as ptr void *)
    MSIR.BuildStore(b, v, MSIR.BuildPtrAdd(b, "", codeSlot, 0));
    MSIR.BuildStore(b, MSIR.ConstNil(ptrT), frameAt);
    chk  := NewBlock("pid.chk");
    cl   := NewBlock("pid.closure");
    join := NewBlock("pid.join");
    MSIR.BuildCondBr(b, MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, v,
                                       MSIR.ConstNil(ptrT)),
                     join, none, chk, none);
    (* Not NIL: a closure if its first word is the marker (as a call
       tells, EmitClosureCall). *)
    SetCurrentBlock(chk);
    b := CurrentBlock();
    tag := MSIR.BuildLoad(b, "", intT, v);
    MSIR.BuildCondBr(b, MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, tag,
                          MSIR.ConstInt(intT, M3RT.CL_marker_value)),
                     cl, none, join, none);
    SetCurrentBlock(cl);
    b := CurrentBlock();
    shim := MSIR.BuildLoad(b, "", ptrT, MSIR.BuildPtrAdd(b, "", v, IP));
    env  := MSIR.BuildLoad(b, "", ptrT, MSIR.BuildPtrAdd(b, "", v, IP + AP));
    MSIR.BuildStore(b, shim, MSIR.BuildPtrAdd(b, "", codeSlot, 0));
    (* Slot 0 of the environment (BuildClosureValue).  An environment that
       is NIL (a closure from a unit compiled before environments held
       this) reads as NIL: frameSlot holds NIL here. *)
    env := MSIR.BuildSelect(b, "",
             MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, env, MSIR.ConstNil(ptrT)),
             frameAt, env);
    MSIR.BuildStore(b, MSIR.BuildLoad(b, "", ptrT, env), frameAt);
    MSIR.BuildBr(b, join, none);
    SetCurrentBlock(join);
    b := CurrentBlock();
    code  := MSIR.BuildLoad(b, "", ptrT, MSIR.BuildPtrAdd(b, "", codeSlot, 0));
    frame := MSIR.BuildLoad(b, "", ptrT, frameAt);
  END ProcIdentity;

(*------------------------------------------------- calls (the convention) *)

(* A call's arguments, ready to pass with the Modula-3 convention for large
   values (MSIR.ParamMode): an aggregate value that goes to a Copied
   parameter is spilled to a fresh temporary and passed by address, and a
   large result has a fresh temporary of its own, passed first. *)
TYPE
  CallArgs = RECORD
    args : REF ARRAY OF MSIR.Value;      (* the explicit arguments *)
    modes: REF ARRAY OF MSIR.ParamMode;  (* theirs; NIL for a direct call *)
    rt   : MSIR.T;                       (* the source result type *)
    tmp  : MSIR.Value := NIL;            (* the result's temporary, if large *)
  END;

(* v, at the address of a fresh temporary. *)
PROCEDURE Spill(v: MSIR.Value): MSIR.Value =
  VAR slot := MSIR.BuildAlloca(CurrentBlock(), "", MSIR.ValueType(v));
  BEGIN
    MSIR.BuildStore(CurrentBlock(), v, slot);
    RETURN slot;
  END Spill;

(* Whether v is an aggregate value, which a Copied parameter takes by
   address, rather than an address already. *)
PROCEDURE IsAggValue(v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL AND MSIR.IsLarge(MSIR.ValueType(v));
  END IsAggValue;

(* The arguments of a direct call of callee.  A C function (cabi) takes
   a record as it is, and returns one. *)
PROCEDURE DirectArgs(callee: MSIR.Proc;
                     READONLY args: ARRAY OF MSIR.Value): CallArgs =
  VAR ca: CallArgs;  cabi := MSIR.ProcIsExternal(callee);
  BEGIN
    ca.args := NEW(REF ARRAY OF MSIR.Value, NUMBER(args));
    ca.args^ := args;
    ca.rt := SourceResultType(callee);
    FOR k := 0 TO LAST(args) DO
      IF IsAggValue(args[k])
         AND NOT (cabi AND CRecord(MSIR.ValueType(args[k]))) THEN
        ca.args[k] := Spill(args[k]);
      END;
    END;
    IF HasResultParam(callee) THEN
      ca.tmp := MSIR.BuildAlloca(CurrentBlock(), "", ca.rt);
    END;
    RETURN ca;
  END DirectArgs;

(* The arguments of an indirect call with result type rtype (the source's,
   NIL for none) and argument modes (ArgModes; NIL if unknown, when an
   aggregate value is taken to be Copied).  A procedure value is always
   called with the Modula-3 convention: its type does not say whether it
   is a C function (MSIR-design G7). *)
PROCEDURE IndirectArgs(rtype: MSIR.T;  READONLY args: ARRAY OF MSIR.Value;
                       modes: REF ARRAY OF MSIR.ParamMode): CallArgs =
  VAR ca: CallArgs;
  BEGIN
    ca.args := NEW(REF ARRAY OF MSIR.Value, NUMBER(args));
    ca.args^ := args;
    ca.modes := NEW(REF ARRAY OF MSIR.ParamMode, NUMBER(args));
    ca.rt := rtype;
    FOR k := 0 TO LAST(args) DO
      IF modes # NIL
        THEN ca.modes[k] := modes[k];
        ELSE ca.modes[k] := MSIR.ParamMode.ByValue;
      END;
      IF IsAggValue(args[k]) THEN
        ca.args[k] := Spill(args[k]);
        ca.modes[k] := MSIR.ParamMode.Copied;
      END;
    END;
    IF rtype # NIL AND ResultByRef(rtype) THEN
      ca.tmp := MSIR.BuildAlloca(CurrentBlock(), "", rtype);
    END;
    RETURN ca;
  END IndirectArgs;

(* Call fn with ca, after lead (self, or a closure's environment) if it is
   not NIL: [result,] [lead,] args.  The result, NIL if it went to ca.tmp. *)
PROCEDURE CallIndirectWith(name: TEXT;  fn: MSIR.Value;  READONLY ca: CallArgs;
                           lead: MSIR.Value;  cc: MSIR.CallingConvention): MSIR.Value =
  VAR nRes := ORD(ca.tmp # NIL);  nLead := ORD(lead # NIL);
      n := nRes + nLead + NUMBER(ca.args^);
      all := NEW(REF ARRAY OF MSIR.Value, n);
      modes := NEW(REF ARRAY OF MSIR.ParamMode, n);
      rt := ca.rt;
  BEGIN
    IF nRes = 1 THEN
      all[0] := ca.tmp;  modes[0] := MSIR.ParamMode.Result;
      rt := MSIR.TVoid();
    END;
    IF nLead = 1 THEN
      all[nRes] := lead;  modes[nRes] := MSIR.ParamMode.ByValue;
    END;
    SUBARRAY(all^, nRes + nLead, NUMBER(ca.args^)) := ca.args^;
    SUBARRAY(modes^, nRes + nLead, NUMBER(ca.args^)) := ca.modes^;
    RETURN MSIR.BuildCallIndirect(CurrentBlock(), name, fn, rt, all^, cc, modes);
  END CallIndirectWith;

(* The call's value: v, or the result loaded from its temporary. *)
PROCEDURE CallValue(name: TEXT;  READONLY ca: CallArgs;  v: MSIR.Value): MSIR.Value =
  BEGIN
    IF ca.tmp = NIL THEN RETURN v END;
    IF MSIR.HoldsGcRef(ca.rt)
      THEN v := MSIR.BuildUnbarrieredLoad(CurrentBlock(), name, ca.rt, ca.tmp);
      ELSE v := MSIR.BuildLoad(CurrentBlock(), name, ca.rt, ca.tmp);
    END;
    lastResultLoad := v;  lastResultTemp := ca.tmp;
    RETURN v;
  END CallValue;

PROCEDURE CallResultAddr(v: MSIR.Value): MSIR.Value =
  BEGIN
    IF v # NIL AND v = lastResultLoad THEN RETURN lastResultTemp END;
    RETURN NIL;
  END CallResultAddr;

PROCEDURE EmitClosureCall(name: TEXT;  fn: MSIR.Value;  rtype: MSIR.T;
                           READONLY args: ARRAY OF MSIR.Value;
                           cc := MSIR.CallingConvention.M3;
                           modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value =
  (* Runtime CL_marker check: if *fn == -1 it's a closure, else a direct ptr.
     Uses an alloca slot to merge a small result across the two paths, since
     MSIRToLLVM does not yet lower block-param values to phi nodes.  A large
     result goes to one temporary from either path: the shim passes its
     result pointer on to the lifted procedure. *)
  VAR
    ptrT       := MSIR.TPtr(MSIR.TVoid());
    intT       := MSIR.TI(Target.Integer.size);
    IP         := Target.Integer.bytes;
    AP         := Target.Address.bytes;
    b          := CurrentBlock();
    markerVal  : MSIR.Value;
    isClosure  : MSIR.Value;
    closureBlk : MSIR.Block;
    directBlk  : MSIR.Block;
    mergeBlk   : MSIR.Block;
    shimPtr    : MSIR.Value;
    envPtr     : MSIR.Value;
    isVoid     : BOOLEAN;
    resultSlot : MSIR.Value;
    closureRes : MSIR.Value;
    directRes  : MSIR.Value;
    ca         : CallArgs;
  BEGIN
    (* A NIL procedure is no closure; its call faults (CG.If_closure, then
       CG.Gen_Call_indirect's check).  Check before reading the marker. *)
    CheckCallee(fn);
    ca := IndirectArgs(rtype, args, modes);
    b := CurrentBlock();
    isVoid := (rtype = NIL) OR (MSIR.Kind(rtype) = MSIR.TypeKind.Void)
              OR (ca.tmp # NIL);
    IF NOT isVoid THEN
      resultSlot := MSIR.BuildAlloca(b, "", rtype);
    END;

    markerVal := MSIR.BuildLoad(b, "", intT, fn);
    isClosure := MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, markerVal,
                                MSIR.ConstInt(intT, M3RT.CL_marker_value));

    closureBlk := NewBlock("cl.closure");
    directBlk  := NewBlock("cl.direct");
    mergeBlk   := NewBlock("cl.merge");

    MSIR.BuildCondBr(b, isClosure,
      closureBlk, ARRAY OF MSIR.Value{},
      directBlk,  ARRAY OF MSIR.Value{});

    (* Closure path: unpack CL_proc (shim) and CL_frame (env), call
       shim([result,] env, formals…). *)
    SetCurrentBlock(closureBlk);
    shimPtr := MSIR.BuildLoad(CurrentBlock(), "", ptrT,
                 MSIR.BuildPtrAdd(CurrentBlock(), "", fn, IP));
    envPtr  := MSIR.BuildLoad(CurrentBlock(), "", ptrT,
                 MSIR.BuildPtrAdd(CurrentBlock(), "", fn, IP + AP));
    (* fn was checked above; the shim of a closure is never NIL *)
    closureRes := CallIndirectWith(name, shimPtr, ca, envPtr, cc);
    IF NOT isVoid THEN
      MSIR.BuildStore(CurrentBlock(), closureRes, resultSlot);
    END;
    MSIR.BuildBr(CurrentBlock(), mergeBlk, ARRAY OF MSIR.Value{});

    (* Direct path: call fn directly. *)
    SetCurrentBlock(directBlk);
    directRes := CallIndirectWith(name, fn, ca, NIL, cc);
    IF NOT isVoid THEN
      MSIR.BuildStore(CurrentBlock(), directRes, resultSlot);
    END;
    MSIR.BuildBr(CurrentBlock(), mergeBlk, ARRAY OF MSIR.Value{});

    SetCurrentBlock(mergeBlk);
    IF ca.tmp # NIL THEN
      RETURN CallValue(name, ca, NIL);
    ELSIF isVoid THEN
      RETURN NIL;
    ELSE
      RETURN MSIR.BuildLoad(CurrentBlock(), name, rtype, resultSlot);
    END;
  END EmitClosureCall;

PROCEDURE EmitCall(name: TEXT;  callee: MSIR.Proc;
                   READONLY args: ARRAY OF MSIR.Value): MSIR.Value =
  VAR ca := DirectArgs(callee, args);
      all: REF ARRAY OF MSIR.Value;
  BEGIN
    IF ca.tmp = NIL THEN
      RETURN MSIR.BuildCall(CurrentBlock(), name, callee, ca.args^);
    END;
    all := NEW(REF ARRAY OF MSIR.Value, 1 + NUMBER(args));
    all[0] := ca.tmp;
    SUBARRAY(all^, 1, NUMBER(args)) := ca.args^;
    EVAL MSIR.BuildCall(CurrentBlock(), "", callee, all^);
    RETURN CallValue(name, ca, NIL);
  END EmitCall;

PROCEDURE EmitCallIndirect(name: TEXT;  fn: MSIR.Value;  rtype: MSIR.T;
                            READONLY args: ARRAY OF MSIR.Value;
                            cc := MSIR.CallingConvention.M3;
                            modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value =
  VAR ca: CallArgs;
  BEGIN
    CheckCallee(fn);
    ca := IndirectArgs(rtype, args, modes);
    RETURN CallValue(name, ca, CallIndirectWith(name, fn, ca, NIL, cc));
  END EmitCallIndirect;

PROCEDURE CheckCallee(fn: MSIR.Value) =
  (* As CG.Gen_Call_indirect: with Host.doProcChk, calling a NIL procedure
     faults with BadMemoryReference before the call. *)
  VAR k := MSIR.Kind(MSIR.ValueType(fn));
  BEGIN
    IF NOT Host.doProcChk THEN RETURN END;
    IF k # MSIR.TypeKind.Ptr AND k # MSIR.TypeKind.GcRef THEN RETURN END;
    EmitNilCheck(fn, ORD(M3CG.RuntimeError.BadMemoryReference));
  END CheckCallee;

PROCEDURE CurrentModuleInfoRef(): MSIR.Value =
  VAR m := MSIREmit.CurrentModule();
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    RETURN MSIR.StructFieldRef(MSIR.ModuleInfoName(m), 0,
                               MSIR.TPtr(MSIR.TVoid()));
  END CurrentModuleInfoRef;

PROCEDURE EmitNilCheck(ref: MSIR.Value;  errCode: INTEGER) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR ref = NIL THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildNilCheck(CurrentBlock(), ref, errCode, line);
  END EmitNilCheck;

PROCEDURE EmitNarrow(v, cell: MSIR.Value;  test: MSIR.TypeTest;
                     uid, errCode: INTEGER;  t: MSIR.T): MSIR.Value =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR v = NIL THEN RETURN v END;
    IF t = NIL THEN t := MSIR.ValueType(v) END;
    Scanner.Here(f, line);
    RETURN MSIR.BuildNarrow(CurrentBlock(), "", v, cell, test, uid, errCode,
                            line, t);
  END EmitNarrow;

PROCEDURE EmitShapeCheck(n, m: MSIR.Value;  errCode: INTEGER) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR n = NIL OR m = NIL THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildShapeCheck(CurrentBlock(), n, m, errCode, line);
  END EmitShapeCheck;

PROCEDURE EmitFault(errCode: INTEGER) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildFault(CurrentBlock(), errCode, line);
  END EmitFault;

PROCEDURE EmitClosureFault(fn: MSIR.Value;  errCode: INTEGER) =
  VAR intT := MSIR.TI(Target.Integer.size);
      b: MSIR.Block;  test, fail, ok: MSIR.Block;
      isNil, marker, isClosure: MSIR.Value;
      k: MSIR.TypeKind;
  BEGIN
    IF NOT InProc() OR fn = NIL THEN RETURN END;
    k := MSIR.Kind(MSIR.ValueType(fn));
    IF k # MSIR.TypeKind.Ptr AND k # MSIR.TypeKind.GcRef THEN RETURN END;
    IF MSIR.GetValueKind(fn) = MSIR.ValueKind.ConstNil THEN RETURN END;
    test := NewBlock("clchk.test");
    fail := NewBlock("clchk.fail");
    ok   := NewBlock("clchk.ok");
    b := CurrentBlock();
    isNil := MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, fn,
                            MSIR.ConstNil(MSIR.ValueType(fn)));
    MSIR.BuildCondBr(b, isNil, ok, ARRAY OF MSIR.Value{},
                     test, ARRAY OF MSIR.Value{});
    SetCurrentBlock(test);
    (* the marker, as EmitClosureCall reads it *)
    marker := MSIR.BuildLoad(test, "", intT, fn);
    isClosure := MSIR.BuildICmp(test, "", MSIR.CmpPred.Eq, marker,
                                MSIR.ConstInt(intT, M3RT.CL_marker_value));
    MSIR.BuildCondBr(test, isClosure, fail, ARRAY OF MSIR.Value{},
                     ok, ARRAY OF MSIR.Value{});
    SetCurrentBlock(fail);
    EmitFault(errCode);
    SetCurrentBlock(ok);
  END EmitClosureFault;

PROCEDURE EmitSubscriptCheck(idx, bound: MSIR.Value;  errCode: INTEGER) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR idx = NIL THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildSubscriptCheck(CurrentBlock(), idx, bound, errCode, line);
  END EmitSubscriptCheck;

PROCEDURE EmitCheckedArith(op: MSIR.Op;  a, b: MSIR.Value;
                           errCode: INTEGER): MSIR.Value =
  VAR f: TEXT;  line: INTEGER;  blk := CurrentBlock();
  BEGIN
    IF NOT InProc() THEN
      CASE op OF
      | MSIR.Op.IAddOvf => RETURN MSIR.BuildIAdd(blk, "", a, b);
      | MSIR.Op.ISubOvf => RETURN MSIR.BuildISub(blk, "", a, b);
      ELSE                 RETURN MSIR.BuildIMul(blk, "", a, b);
      END;
    END;
    Scanner.Here(f, line);
    RETURN MSIR.BuildCheckedArith(blk, "", op, a, b, errCode, line);
  END EmitCheckedArith;

PROCEDURE EmitRangeCheck(v, lo, hi: MSIR.Value;  unsigned: BOOLEAN;
                         errCode: INTEGER) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR v = NIL THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildRangeCheck(CurrentBlock(), v, lo, hi, errCode, line, unsigned);
  END EmitRangeCheck;

PROCEDURE WidenCallResult(v: MSIR.Value;  resultType: Type.T): MSIR.Value =
  BEGIN
    IF v = NIL OR resultType = NIL THEN RETURN v END;
    RETURN CoerceToMSIR(CurrentBlock(), v, MSIRType.ComputeType(resultType));
  END WidenCallResult;

PROCEDURE PackConstBits(byteVals: REF ARRAY OF INTEGER;
                        bitOff, bitWidth, value: INTEGER) =
  (* OR the low bitWidth bits of value (two's complement; bits past the
     host word repeat its sign) into byteVals at bit offset bitOff.  Bit by
     bit with Word.Extract: 2^bitWidth, which this once computed, wraps to 0
     for a full-word field (a 32-bit field on a 32-bit host, a 64-bit one on
     a 64-bit host), and "MOD 0" traps on x86 (SIGFPE compiling m3core's
     LongRealRep on I386) and silently gives garbage on ARM64. *)
  VAR b, pos: INTEGER;
  BEGIN
    FOR bit := 0 TO bitWidth - 1 DO
      IF bit < BITSIZE(INTEGER) THEN
        b := Word.Extract(value, bit, 1);
      ELSIF value < 0 THEN
        b := 1;
      ELSE
        b := 0;
      END;
      IF b = 1 THEN
        pos := bitOff + bit;
        byteVals[pos DIV Target.Byte] := Word.Or(byteVals[pos DIV Target.Byte],
                                          Word.Shift(1, pos MOD Target.Byte));
      END;
    END;
  END PackConstBits;

PROCEDURE EmitAssertFail(faultCond: MSIR.Value;  msgVal: MSIR.Value) =
  VAR
    assertProc := HookProc(RunTyme.Hook.AssertFailed);  (* RTHooks__AssertFailed *)
    faultBlk, contBlk: MSIR.Block;
    f: TEXT;  line: INTEGER;
    ptrT  := MSIR.TPtr(MSIR.TVoid());
    modRef: MSIR.Value;
    args  : ARRAY [0..2] OF MSIR.Value;
  BEGIN
    IF NOT InProc() OR faultCond = NIL OR msgVal = NIL THEN RETURN END;
    IF assertProc = NIL THEN
      Abandon("assert: RTHooks__AssertFailed hook unavailable");  RETURN;
    END;
    Scanner.Here(f, line);
    faultBlk := NewBlock("assert.fault");
    contBlk  := NewBlock("assert.cont");
    MSIR.BuildCondBr(CurrentBlock(), faultCond,
                     faultBlk, ARRAY OF MSIR.Value{},
                     contBlk,  ARRAY OF MSIR.Value{});
    curBlock := faultBlk;
    modRef := CurrentModuleInfoRef();
    IF modRef = NIL THEN modRef := MSIR.ConstNil(ptrT) END;
    args[0] := modRef;                                              (* module *)
    args[1] := MSIR.ConstInt(MSIR.TI(Target.Integer.size), line);  (* line *)
    args[2] := msgVal;                                             (* msg: TEXT *)
    EVAL EmitCall("", assertProc, args);
    IF NOT CurrentBlockTerminated() THEN
      MSIR.BuildUnreachable(CurrentBlock());
    END;
    curBlock := contBlk;
  END EmitAssertFail;

PROCEDURE EmitMethodCall(name: TEXT;  obj: MSIR.Value;  midx: INTEGER;
                          rtype: MSIR.T;
                          READONLY args: ARRAY OF MSIR.Value;
                          selector: TEXT := NIL;  uid := 0;
                          modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value =
  VAR fn: MSIR.Value;  ca: CallArgs;
  BEGIN
    (* The method in slot midx of obj's suite (D36). *)
    fn := MSIR.BuildMethod(CurrentBlock(), "", obj, NIL,
                           midx * Target.Address.bytes, selector, uid);
    (* [result,] obj (self), then the explicit args. *)
    ca := IndirectArgs(rtype, args, modes);
    (* Indirect call, after the check Gen_Call_indirect makes. *)
    CheckCallee(fn);
    RETURN CallValue(name, ca,
                     CallIndirectWith(name, fn, ca, obj, MSIR.CallingConvention.M3));
  END EmitMethodCall;

PROCEDURE ExcDescValue (v: Value.T): MSIR.Value =
  VAR d := ExcDescFor(v);
  BEGIN
    IF d = NIL THEN RETURN NIL END;
    RETURN MSIR.ExcDescValue(d);
  END ExcDescValue;

PROCEDURE ExcDescFor (v: Value.T): MSIR.ExcDesc =
  VAR
    m    := MSIREmit.CurrentModule();
    name := Value.GlobalName(v, dots := FALSE, with_module := TRUE) & "_excptr";
    uid  := M3FP.ToInt(M3FP.FromText(Value.GlobalName(v)));
    desc : MSIR.ExcDesc;
    argT := Exceptionz.ArgType(v);
    mt   : MSIR.T := NIL;
    byRef := FALSE;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    IF argT # NIL THEN
      mt := MSIRType.Translate(argT);
      byRef := Exceptionz.ArgByReference(argT);
    END;
    (* Check if already registered for this module. *)
    FOR i := 0 TO MSIR.ModuleExcDescCount(m) - 1 DO
      desc := MSIR.ModuleExcDesc(m, i);
      IF Text.Equal(MSIR.ExcDescName(desc), name) THEN
        IF MSIR.ExcDescArgType(desc) = NIL AND mt # NIL THEN
          MSIR.SetExcDescArg(desc, mt, byRef);
        END;
        RETURN desc;
      END;
    END;
    (* Not found — create and register.  Carry the qualified display name
       ("Module.Exc") so the descriptor's RT0.ExceptionDesc.name field can point
       at it — RTException.Crash reads it via M3toC.StoT to print "Unhandled
       exception: Module.Exc"; a null name there prints blank and then SEGVs. *)
    desc := MSIR.NewExcDesc(name, uid,
              Value.GlobalName(v, dots := TRUE, with_module := TRUE),
              argType := mt, argByRef := byRef,
              implicit := Exceptionz.IsImplicit(v));
    MSIR.ModuleAddExcDesc(m, desc);
    RETURN desc;
  END ExcDescFor;

PROCEDURE SetProcRaises (READONLY excs: ARRAY OF Value.T) =
  VAR ds := NEW (REF ARRAY OF MSIR.ExcDesc, NUMBER (excs));
  BEGIN
    IF curProc = NIL THEN RETURN END;
    FOR i := 0 TO LAST (excs) DO
      ds[i] := ExcDescFor (excs[i]);
      IF ds[i] = NIL THEN RETURN END;
    END;
    MSIR.ProcSetRaises (curProc, ds^);
  END SetProcRaises;

PROCEDURE TypeLinkValueForRef(t: Type.T): MSIR.Value =
  VAR m    := MSIREmit.CurrentModule();
      (* Resolve opaque types to their revealed REF type so the TypeLink UID
         matches the TypeCell UID registered by RefType.InitTypecellMSIR. *)
      tRef := RefType.ReduceToRef(t);
      uid  : INTEGER;
      nm   : TEXT;
      tl   : MSIR.TypeLink;
      addr : MSIR.Value;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    IF tRef # NIL THEN t := tRef END;
    uid := Type.GlobalUID(t);
    nm  := "tl_ref_" & Fmt.Int(uid);
    FOR i := 0 TO MSIR.ModuleTypeLinkCount(m) - 1 DO
      tl := MSIR.ModuleTypeLink(m, i);
      IF Text.Equal(MSIR.TypeLinkName(tl), nm) THEN
        addr := MSIR.TypeCellRef(nm);
        RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
      END;
    END;
    tl := MSIR.NewTypeLink(nm, uid);
    MSIR.ModuleAddTypeLink(m, tl);
    addr := MSIR.TypeCellRef(nm);
    RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
  END TypeLinkValueForRef;

PROCEDURE TypeLinkValueForRefArray(t: Type.T): MSIR.Value =
  VAR m    := MSIREmit.CurrentModule();
      uid  := Type.GlobalUID(t);
      nm   := "tl_arr_" & Fmt.Int(uid);
      tl   : MSIR.TypeLink;
      addr : MSIR.Value;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    FOR i := 0 TO MSIR.ModuleTypeLinkCount(m) - 1 DO
      tl := MSIR.ModuleTypeLink(m, i);
      IF Text.Equal(MSIR.TypeLinkName(tl), nm) THEN
        addr := MSIR.TypeCellRef(nm);
        RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
      END;
    END;
    tl := MSIR.NewTypeLink(nm, uid);
    MSIR.ModuleAddTypeLink(m, tl);
    addr := MSIR.TypeCellRef(nm);
    RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
  END TypeLinkValueForRefArray;

PROCEDURE TypeLinkValueForObject(t: Type.T): MSIR.Value =
  VAR m    := MSIREmit.CurrentModule();
      uid  := Type.GlobalUID(t);
      nm   := "tl_obj_" & Fmt.Int(uid);
      tl   : MSIR.TypeLink;
      addr : MSIR.Value;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    FOR i := 0 TO MSIR.ModuleTypeLinkCount(m) - 1 DO
      tl := MSIR.ModuleTypeLink(m, i);
      IF Text.Equal(MSIR.TypeLinkName(tl), nm) THEN
        addr := MSIR.TypeCellRef(nm);
        RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
      END;
    END;
    tl := MSIR.NewTypeLink(nm, uid);
    MSIR.ModuleAddTypeLink(m, tl);
    addr := MSIR.TypeCellRef(nm);
    RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
  END TypeLinkValueForObject;

PROCEDURE AddRevelation (lhsUID, rhsUID: INTEGER;  partial := FALSE) =
  VAR m := MSIREmit.CurrentModule();
  BEGIN
    IF m = NIL THEN RETURN END;
    MSIR.ModuleAddRevelation(m, MSIR.NewRevelation(lhsUID, rhsUID, partial));
  END AddRevelation;

PROCEDURE HookProc (h: RunTyme.Hook): MSIR.Proc =
  VAR proc: Procedure.T;
  BEGIN
    IF NOT MSIREmit.IsEnabled() THEN RETURN NIL END;
    proc := RunTyme.LookUpProc(h);
    IF proc = NIL THEN RETURN NIL END;
    RETURN LookupOrCreateProc(proc, Value.TypeOf(proc));
  END HookProc;

PROCEDURE RegisterProc(v: Value.T;  p: MSIR.Proc) =
  BEGIN
    IF v = NIL OR p = NIL THEN RETURN END;
    FOR i := 0 TO procMapN - 1 DO
      IF procMap[i].key = v THEN
        procMap[i].val  := p;
        RETURN;
      END;
    END;
    IF procMapN >= NUMBER (procMap^) THEN
      VAR n := NEW (REF ARRAY OF ProcEntry, 2 * procMapN);
      BEGIN SUBARRAY (n^, 0, procMapN) := procMap^;  procMap := n END;
    END;
    procMap[procMapN].key  := v;
    procMap[procMapN].val  := p;
    INC(procMapN);
  END RegisterProc;

PROCEDURE ProcMapHasBody(v: Value.T): BOOLEAN =
(* TRUE only if v's MSIR proc already has a compiled body (>= 1 block).  A
   bodyless forward stub (created when v is CALLED before its body is compiled,
   e.g. a nested proc called by an earlier-compiled sibling) returns FALSE, so
   GenBodyMSIR proceeds to fill the stub in (BeginProc reuses it). *)
  BEGIN
    FOR i := 0 TO procMapN - 1 DO
      IF procMap[i].key = v THEN
        RETURN MSIR.ProcBlockCount(procMap[i].val) > 0;
      END;
    END;
    RETURN FALSE;
  END ProcMapHasBody;

PROCEDURE CallConvOf(procType: Type.T): MSIR.CallingConvention =
  VAR cc: Target.CallingConvention := NIL;
  BEGIN
    IF procType # NIL THEN cc := ProcType.CallConv(procType) END;
    IF cc # NIL AND cc.m3cg_id = 1 THEN
      RETURN MSIR.CallingConvention.WinAPI;
    END;
    RETURN MSIR.CallingConvention.M3;
  END CallConvOf;

PROCEDURE SetCallConv(procType: Type.T) =
  BEGIN
    IF curProc # NIL THEN
      MSIR.ProcSetCallingConvention(curProc, CallConvOf(procType));
    END;
  END SetCallConv;

(* stub is an <*EXTERNAL*> procedure, a C function: say so, with the debug
   types of the records it takes by value and returns, which a back end
   needs to pass and return them as C does. *)
PROCEDURE MarkExternal(stub: MSIR.Proc;  procType: Type.T) =
  VAR f := ProcType.Formals(procType);  info: Formal.Info;  k := 0;
      res := ProcType.Result(procType);
  BEGIN
    MSIR.ProcSetExternal(stub, TRUE);
    WHILE f # NIL DO
      Formal.Split(f, info);
      IF info.mode = Formal.Mode.mVALUE AND IsAggType(info.type) THEN
        MSIR.SetParamDbgType(stub, k, MSIRType.DbgType(info.type));
      END;
      INC(k);  f := f.next;
    END;
    IF res # NIL AND IsAggType(res) THEN
      MSIR.ProcSetResultDbg(stub, MSIRType.DbgType(res));
    END;
  END MarkExternal;

(* A record or array type, which M3 passes by address. *)
PROCEDURE IsAggType(t: Type.T): BOOLEAN =
  VAR mt := MSIRType.TranslateVar(t);
  BEGIN
    RETURN mt # NIL AND MSIR.Kind(mt) IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.Struct, MSIR.TypeKind.FixedArray };
  END IsAggType;

PROCEDURE LookupOrCreateProc(v: Value.T;  procType: Type.T): MSIR.Proc =
  VAR
    f:            Value.T;
    info:         Formal.Info;
    nFormals:     INTEGER := 0;
    resultT:      MSIR.T;
    cabi:         BOOLEAN;
    nRes:         INTEGER;
  BEGIN
    FOR i := 0 TO procMapN - 1 DO
      IF procMap[i].key = v THEN RETURN procMap[i].val END;
    END;
    (* Not found — build an external stub. *)
    resultT := MSIRType.TranslateResult(ProcType.Result(procType));
    IF resultT = NIL THEN
      Abandon("unsupported result type in callee");
      RETURN NIL;
    END;
    (* The signature BeginProc gives a definition: [result,] formals…; a
       nested procedure's definition widens it with its captures.  A C
       function (cabi) takes and returns records as C does. *)
    cabi := Value.IsExternal(v);
    nRes := ORD(ResultByRef(resultT, cabi));
    f := ProcType.Formals(procType);
    WHILE f # NIL DO INC(nFormals);  f := f.next END;
    VAR params := NEW(REF ARRAY OF MSIR.Param, nRes + nFormals);
    BEGIN
      IF nRes = 1 THEN
        params[0] := ResultParam(resultT);
        resultT := MSIR.TVoid();
      END;
      f := ProcType.Formals(procType);
      FOR i := 0 TO nFormals - 1 DO
        Formal.Split(f, info);
        VAR pt := MSIRType.TranslateVar(info.type);
        BEGIN
          IF pt = NIL THEN
            Abandon("unsupported parameter type in callee");
            RETURN NIL;
          END;
          params[nRes + i] := FormalParam(info, pt, cabi);
        END;
        f := f.next;
      END;
      (* dots := FALSE → considerExternal = TRUE in NameToPrefix, so
         <* EXTERNAL ThreadPThread__foo *> pragmas are respected instead
         of generating "InterfaceName.proc" with the interface's name. *)
      VAR stub := MSIR.NewProc(Value.GlobalName(v, dots := FALSE), params^, resultT);
      BEGIN
        MSIR.ProcSetCallingConvention(stub, CallConvOf(procType));
        IF cabi THEN MarkExternal(stub, procType) END;
        RegisterProc(v, stub);
        RETURN stub;
      END;
    END;
  END LookupOrCreateProc;

PROCEDURE GrowGlobalMap () =
  BEGIN
    IF globalMapN >= NUMBER (globalMap^) THEN
      VAR n := NEW (REF ARRAY OF GlobalEntry, 2 * globalMapN);
      BEGIN SUBARRAY (n^, 0, globalMapN) := globalMap^;  globalMap := n END;
    END;
  END GrowGlobalMap;

PROCEDURE BeginModule() =
  BEGIN
    globalMapN       := 0;
    procMapN         := 0;
    shimMapN         := 0;
    procContextDepth := 0;
    constArraySeq    := 0;
    memcpyProc       := NIL;
    memmoveProc      := NIL;
    blockMaps        := NIL;
    memcmpProc       := NIL;
    memsetProc       := NIL;
    nTypeNotes       := 0;
    MSIRType.Reset();
  END BeginModule;

(* The types the module's type table must describe (O24), noted while its
   MSIR is built and described at its end (DescribeTypes), when every
   translation the code needed has been made: describing a type translates
   its fields' types, which must not change the order of the translations
   the code itself asks for (MSIRType's object types break cycles by it). *)
VAR
  typeNotes  := NEW (REF ARRAY OF Type.T, 64);
  nTypeNotes := 0;

PROCEDURE NoteType (t: Type.T) =
  VAR bigger: REF ARRAY OF Type.T;
  BEGIN
    IF t = NIL OR MSIREmit.CurrentModule () = NIL THEN RETURN END;
    IF nTypeNotes = NUMBER (typeNotes^) THEN
      bigger := NEW (REF ARRAY OF Type.T, 2 * nTypeNotes);
      SUBARRAY (bigger^, 0, nTypeNotes) := typeNotes^;
      typeNotes := bigger;
    END;
    typeNotes[nTypeNotes] := t;
    INC (nTypeNotes);
  END NoteType;

PROCEDURE DescribeTypes () =
  VAR k := 0;
  BEGIN
    (* describing a type can translate, and so note, more *)
    WHILE k < nTypeNotes DO
      Type.DescribeMSIR (typeNotes[k]);
      INC (k);
    END;
    nTypeNotes := 0;
  END DescribeTypes;

PROCEDURE GetMemcpyProc(): MSIR.Proc =
  BEGIN
    IF memcpyProc = NIL THEN
      memcpyProc := MSIR.NewProc("memcpy",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "dst",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "src",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "n",    type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TPtr(MSIR.TVoid()));  (* memcpy returns ptr; result unused *)
    END;
    RETURN memcpyProc;
  END GetMemcpyProc;

TYPE BlockMap = REF RECORD
    uid : INTEGER;
    map : MSIR.GcMapBytes;  (* NIL: no traced references *)
    next: BlockMap;
  END;

VAR blockMaps: BlockMap := NIL;  (* the unit's element maps, by type *)

PROCEDURE BlockMapFor(t: Type.T): MSIR.GcMapBytes =
  (* The garbage collector's map of type t (refs only), as RunTyme makes for
     the C payload's block barrier. *)
  VAR uid := Type.GlobalUID(t);  m := blockMaps;
  BEGIN
    WHILE m # NIL DO
      IF m.uid = uid THEN RETURN m.map END;
      m := m.next;
    END;
    TipeMap.Start();
    Type.GenMap(t, 0, -1, refs_only := TRUE);
    m := NEW(BlockMap, uid := uid, map := TipeMap.FinishBytes(),
             next := blockMaps);
    blockMaps := m;
    RETURN m.map;
  END BlockMapFor;

PROCEDURE EmitLoadBlock(dst: MSIR.Value;  t: Type.T;
                        n: MSIR.Value := NIL;  stride: INTEGER := 0) =
  VAR map: MSIR.GcMapBytes;
  BEGIN
    IF curBlock = NIL OR abandoned OR dst = NIL THEN RETURN END;
    IF NOT Host.doIncGC THEN RETURN END;
    map := BlockMapFor(t);
    IF map = NIL THEN RETURN END;
    MSIR.BuildGcLoadBlock(CurrentBlock(), dst, n, map, stride);
  END EmitLoadBlock;

PROCEDURE EmitMemcpy(dst, src: MSIR.Value; byteCount: INTEGER) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    EVAL MSIR.BuildCall(CurrentBlock(), "", GetMemcpyProc(),
      ARRAY OF MSIR.Value{dst, src,
        MSIR.ConstInt(MSIR.TI(Target.Integer.size), byteCount)});
  END EmitMemcpy;

PROCEDURE EmitZeroBytes(dst: MSIR.Value;  byteCount: INTEGER) =
  BEGIN
    IF curBlock = NIL OR abandoned OR byteCount <= 0 THEN RETURN END;
    IF memsetProc = NIL THEN
      memsetProc := MSIR.NewProc("memset",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "dst", type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "c",   type := MSIR.TI(32),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "n",   type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TPtr(MSIR.TVoid()));
    END;
    EVAL MSIR.BuildCall(CurrentBlock(), "", memsetProc,
      ARRAY OF MSIR.Value{dst, MSIR.ConstInt(MSIR.TI(32), 0),
        MSIR.ConstInt(MSIR.TI(Target.Integer.size), byteCount)});
  END EmitZeroBytes;

PROCEDURE BeginCountedLoop(count: MSIR.Value;  VAR l: CountedLoop): MSIR.Value =
  VAR intT := MSIR.TI(Target.Integer.size);  body: MSIR.Block;
  BEGIN
    l := CountedLoop{};
    IF curBlock = NIL OR abandoned THEN RETURN NIL END;
    l.hdr  := NewBlock("loop.hdr");
    body   := NewBlock("loop.body");
    l.exit := NewBlock("loop.exit");
    l.idxA := MSIR.BuildAlloca(CurrentBlock(), "", intT);
    MSIR.BuildStore(CurrentBlock(), MSIR.ConstInt(intT, 0), l.idxA);
    MSIR.BuildBr(CurrentBlock(), l.hdr, ARRAY OF MSIR.Value{});
    l.idx := MSIR.BuildLoad(l.hdr, "", intT, l.idxA);
    MSIR.BuildCondBr(l.hdr,
      MSIR.BuildICmp(l.hdr, "", MSIR.CmpPred.Slt, l.idx, count),
      body, ARRAY OF MSIR.Value{}, l.exit, ARRAY OF MSIR.Value{});
    curBlock := body;
    RETURN l.idx;
  END BeginCountedLoop;

PROCEDURE EndCountedLoop(READONLY l: CountedLoop) =
  VAR intT := MSIR.TI(Target.Integer.size);
  BEGIN
    IF l.hdr = NIL THEN RETURN END;
    IF curBlock # NIL THEN
      MSIR.BuildStore(CurrentBlock(),
        MSIR.BuildIAdd(CurrentBlock(), "", l.idx, MSIR.ConstInt(intT, 1)), l.idxA);
      MSIR.BuildBr(CurrentBlock(), l.hdr, ARRAY OF MSIR.Value{});
    END;
    curBlock := l.exit;
  END EndCountedLoop;

PROCEDURE EmitMemcpyDyn(dst, src, byteCount: MSIR.Value) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    EVAL MSIR.BuildCall(CurrentBlock(), "", GetMemcpyProc(),
      ARRAY OF MSIR.Value{dst, src, byteCount});
  END EmitMemcpyDyn;

PROCEDURE EmitMemmoveDyn(dst, src, byteCount: MSIR.Value) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    IF memmoveProc = NIL THEN
      memmoveProc := MSIR.NewProc("memmove",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "dst",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "src",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "n",    type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TPtr(MSIR.TVoid()));
    END;
    EVAL MSIR.BuildCall(CurrentBlock(), "", memmoveProc,
      ARRAY OF MSIR.Value{dst, src, byteCount});
  END EmitMemmoveDyn;

PROCEDURE GetMemcmpProc(): MSIR.Proc =
  BEGIN
    IF memcmpProc = NIL THEN
      memcmpProc := MSIR.NewProc("memcmp",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "a",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "b",  type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "n",  type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TI(32));  (* memcmp returns int (0 iff equal) *)
    END;
    RETURN memcmpProc;
  END GetMemcmpProc;

PROCEDURE BuildMemcmp(b: MSIR.Block;  a, bb: MSIR.Value;
                       byteCount: INTEGER): MSIR.Value =
(* memcmp(a, bb, byteCount) -> i32 (0 iff the byteCount bytes are equal).  For
   comparing aggregate values (records / fixed arrays) byte-wise, where LLVM
   icmp does not apply (p280 open-array-of-aggregates equality). *)
  BEGIN
    RETURN MSIR.BuildCall(b, "", GetMemcmpProc(),
      ARRAY OF MSIR.Value{a, bb,
        MSIR.ConstInt(MSIR.TI(Target.Integer.size), byteCount)});
  END BuildMemcmp;

PROCEDURE OpenArrayToFixedStore (lhsPtr, rhsVal: MSIR.Value;
                                  lhsType: Type.T): BOOLEAN =
  VAR
    slotT  := MSIR.ValueType (lhsPtr);
    eltT   := MSIR.EltType (slotT);
    rhsT   := MSIR.ValueType (rhsVal);
    srcPtr : MSIR.Value;
    info   : Type.Info;
  BEGIN
    IF MSIR.Kind (eltT) # MSIR.TypeKind.FixedArray OR
       MSIR.Kind (rhsT) # MSIR.TypeKind.OpenArray THEN
      RETURN FALSE;
    END;
    IF curBlock = NIL OR abandoned THEN RETURN TRUE END;
    srcPtr := OpenArrayDataPtr (curBlock, rhsVal);
    IF MSIR.OpenArrayRank (rhsT) = 1 AND
       MSIR.Equal (MSIR.FixedArrayElt (eltT), MSIR.OpenArrayElt (rhsT)) THEN
      VAR tPtr := MSIR.RetypeValue (srcPtr, MSIR.TPtr (eltT));
          arr  := LoadCopied (tPtr, eltT);
      BEGIN
        MSIR.BuildStore (curBlock, arr, lhsPtr);
      END;
    ELSE
      EVAL Type.CheckInfo (lhsType, info);
      EmitMemcpy (lhsPtr, srcPtr, info.size DIV Target.Char.size);
    END;
    (* The elements came from the open array's storage, outside the frame
       but for a VALUE formal's copy: the block read barrier (#1388).  On
       frame storage it is only a needless call. *)
    EmitLoadBlock (lhsPtr, lhsType);
    RETURN TRUE;
  END OpenArrayToFixedStore;

PROCEDURE IsWideSet(t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.Kind(t) = MSIR.TypeKind.IWide
       AND MSIR.BitWidth(t) > Target.Word.size;
  END IsWideSet;

PROCEDURE SetIndex(blk: MSIR.Block;  v: MSIR.Value;  minOrd: INTEGER): MSIR.Value =
  VAR iT := MSIR.TI(Target.Integer.size);
  BEGIN
    v := CoerceToMSIR(blk, v, iT);
    IF minOrd # 0 THEN v := MSIR.BuildISub(blk, "", v, MSIR.ConstInt(iT, minOrd)) END;
    RETURN v;
  END SetIndex;

(* Whether x is a value of t, an integer type of w bits. *)
PROCEDURE FitsIn (x: INTEGER;  t: MSIR.T;  w: INTEGER): BOOLEAN =
  BEGIN
    IF w >= BITSIZE (INTEGER) THEN
      RETURN MSIR.IsSignedInt (t) OR x >= 0;
    ELSIF MSIR.IsSignedInt (t) THEN
      RETURN -Word.LeftShift (1, w - 1) <= x AND x <= Word.LeftShift (1, w - 1) - 1;
    ELSE
      RETURN 0 <= x AND x <= Word.LeftShift (1, w) - 1;
    END;
  END FitsIn;

PROCEDURE CoerceToMSIR(blk: MSIR.Block;  v: MSIR.Value;  rt: MSIR.T): MSIR.Value =
  (* Sign-aware widening/truncation for arithmetic operators.
     SExt for signed I-kind (I8, I16, I32, I64 — signed subranges like [-20..20]).
     ZExt for W-kind (unsigned: W8, W16, W32, W64 — CHAR, [0..N], CARDINAL) AND
     for I1 (BOOLEAN is 0/1 unsigned — there is no signed 1-bit type, so SExt
     would turn TRUE into all-ones).
     MSIRType.Translate encodes signedness: non-negative subranges → TW,
     signed subranges → TI.  No coercion needed when bit-widths match. *)
  VAR vb := MSIR.BitWidth (MSIR.ValueType (v));
      rb := MSIR.BitWidth (rt);
  BEGIN
    IF vb <= 0 OR rb <= 0 OR vb = rb THEN RETURN v END;
    (* A constant that fits rt is the same constant of type rt: no
       extension or truncation to compute at run time, and no multi-line
       sign-extend-of-extract in the C, whose continuation lines a debugger
       steps to as later source lines. *)
    IF MSIR.GetValueKind (v) = MSIR.ValueKind.ConstInt AND MSIR.IntValFits (v) THEN
      (* in range for both types, so the extension or truncation keeps it *)
      VAR x := MSIR.GetIntVal (v);
      BEGIN
        IF FitsIn (x, MSIR.ValueType (v), vb) AND FitsIn (x, rt, rb) THEN
          RETURN MSIR.ConstInt (rt, x);
        END;
      END;
    END;
    IF vb < rb THEN
      (* ... and SExt for a signed odd width (MSIR.TIS: the i24 of
         BITS 24 FOR [-5 .. 5]) *)
      IF MSIR.IsSignedInt (MSIR.ValueType (v))
        THEN RETURN MSIR.BuildSExt (blk, "", v, rt);
        ELSE RETURN MSIR.BuildZExt (blk, "", v, rt);
      END;
    END;
    RETURN MSIR.BuildINarrow (blk, "", v, rt);
  END CoerceToMSIR;

PROCEDURE ConstInt(t: MSIR.T;  READONLY v: Target.Int): MSIR.Value =
  BEGIN
    RETURN MSIR.ConstIntT(t, v);  (* exact, whatever the host's INTEGER *)
  END ConstInt;

PROCEDURE BuildPtrByteOff(b: MSIR.Block;  name: TEXT;  base: MSIR.Value;  off: INTEGER): MSIR.Value =
  BEGIN RETURN MSIR.BuildPtrAdd(b, name, base, off) END BuildPtrByteOff;

PROCEDURE BuildFieldAddr (b: MSIR.Block;  base: MSIR.Value;  off: INTEGER;
                          in: MSIR.FieldIn;  container: Type.T;
                          name: M3ID.T;  index: INTEGER;
                          fieldT: MSIR.T): MSIR.Value =
  VAR uid := 0;  nm: TEXT := NIL;  res: MSIR.Value;  kind: MSIR.SlotKind;
      suid: INTEGER;
  BEGIN
    IF container # NIL THEN
      uid := Type.GlobalUID (Type.Base (container));
      NoteType (container);  (* for the type table (O24) *)
      (* its field.addrs promise nothing if the module puns it (O25) *)
      IF MSIRPuns.IsPunned (container) AND MSIREmit.CurrentModule () # NIL THEN
        MSIR.ModuleAddPunned (MSIREmit.CurrentModule (), uid);
      END;
    END;
    IF name # M3ID.NoID THEN nm := M3ID.ToText (name) END;
    res := MSIR.BuildFieldAddr (b, "", base, off, in, uid, index, nm, fieldT);
    (* the reference class of the field's slot, by its type alone (O25) *)
    IF container # NIL AND name # M3ID.NoID THEN
      kind := MSIRPuns.RefKey (FieldTypeOf (container, name), suid);
      IF kind # MSIR.SlotKind.None THEN MSIR.SetAddrSlot (res, kind, suid) END;
    END;
    RETURN res;
  END BuildFieldAddr;

(* The type of the field name that container declares, or NIL. *)
PROCEDURE FieldTypeOf (container: Type.T;  name: M3ID.T): Type.T =
  VAR info: Type.Info;  u := Type.CheckInfo (Type.Base (container), info);
      v: Value.T := NIL;  vis: Type.T;  f: Field.Info;
  BEGIN
    CASE info.class OF
    | Type.Class.Record => IF NOT RecordType.LookUp (u, name, v) THEN v := NIL END;
    | Type.Class.Object => IF NOT ObjectType.LookUp (u, name, v, vis) THEN v := NIL END;
    ELSE
    END;
    IF v = NIL OR NOT Field.Is (v) THEN RETURN NIL END;
    Field.Split (v, f);
    RETURN f.type;
  END FieldTypeOf;

(* addr reaches a slot of type t (an array element): say which reference
   class it holds, unless the module puns t's slots (O25). *)
PROCEDURE NoteSlot (addr: MSIR.Value;  t: Type.T) =
  VAR uid: INTEGER;  kind: MSIR.SlotKind;
  BEGIN
    IF addr = NIL OR t = NIL OR MSIRPuns.IsSlotPunned (t) THEN RETURN END;
    kind := MSIRPuns.RefKey (t, uid);
    IF kind # MSIR.SlotKind.None THEN MSIR.SetAddrSlot (addr, kind, uid) END;
  END NoteSlot;

PROCEDURE BuildAddrAdd (b: MSIR.Block;  a, n: MSIR.Value): MSIR.Value =
  VAR intT := MSIR.TI (Target.Integer.size);
      bits := MSIR.BuildConvert (b, "", a, intT);
      sum  := MSIR.BuildIAdd (b, "", bits, CoerceToMSIR (b, n, intT));
  BEGIN
    RETURN MSIR.BuildConvert (b, "", sum, MSIR.ValueType (a));
  END BuildAddrAdd;

PROCEDURE TFixedArrayI(len: INTEGER;  elt: MSIR.T): MSIR.T =
  BEGIN RETURN MSIR.TFixedArray(len, elt) END TFixedArrayI;

PROCEDURE ConstArrayGlobal(eltT: MSIR.T;
                           READONLY elts: ARRAY OF MSIR.Value): MSIR.Value =
  VAR ca := MSIR.NewConstArray("constarray_" & Fmt.Int(constArraySeq),
                               eltT, elts);
  BEGIN
    INC(constArraySeq);
    MSIR.ModuleAddConstArray(MSIREmit.CurrentModule(), ca);
    RETURN MSIR.ConstArrayValue(ca);
  END ConstArrayGlobal;

PROCEDURE OpenArrayDataPtr(blk: MSIR.Block;  oa: MSIR.Value): MSIR.Value =
  VAR rank  := MSIR.OpenArrayRank(MSIR.ValueType(oa));
      zeros := NEW(REF ARRAY OF MSIR.Value, MAX(rank, 1));
  BEGIN
    FOR k := 0 TO NUMBER(zeros^) - 1 DO
      zeros[k] := MSIR.ConstInt(MSIR.TI(Target.Integer.size), 0);
    END;
    RETURN MSIR.BuildOpenArrayElemAddr(blk, "", oa, zeros^);
  END OpenArrayDataPtr;

(* ---- raw map-management helpers called from Variable.m3 ---- *)

PROCEDURE GlobalMapAdd(v: Variable.T;  g: MSIR.Global;  m: MSIR.Module) =
  BEGIN
    FOR i := 0 TO globalMapN-1 DO
      IF globalMap[i].key = v THEN RETURN END;
    END;
    GrowGlobalMap ();
    MSIR.ModuleAddGlobal(m, g);
    globalMap[globalMapN].key         := v;
    globalMap[globalMapN].val         := g;
    globalMap[globalMapN].needsLoad   := FALSE;
    globalMap[globalMapN].dataType    := NIL;
    globalMap[globalMapN].importBind  := NIL;
    globalMap[globalMapN].varByteOff  := 0;
    globalMap[globalMapN].varMSIRType := NIL;
    INC(globalMapN);
  END GlobalMapAdd;

PROCEDURE ImportChainAddr(binderName: TEXT;  varByteOff: INTEGER): MSIR.Value =
  (* Load the import pointer for the module whose binder is 'binderName',
     then GEP by varByteOff bytes to get the address of the imported variable.
     The RT0.ImportInfo chain for the current module has its II_import field
     (at byte offset 0) filled in by RTLinker at runtime with a pointer to the
     imported module's interface struct. *)
  VAR
    m       := MSIREmit.CurrentModule();
    modName : TEXT;
    k       : INTEGER := -1;
    nBind   : INTEGER;
    i       : INTEGER;
    impRef  : MSIR.Value;
    impPtr  : MSIR.Value;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    modName := MSIR.ModuleName(m);
    nBind   := MSIR.ModuleImportBinderCount(m);
    i       := 0;
    WHILE i < nBind AND k < 0 DO
      IF Text.Equal(MSIR.ModuleImportBinder(m, i), binderName) THEN
        k := i;
      END;
      INC(i);
    END;
    IF k < 0 THEN
      Abandon("import chain: binder not registered: " & binderName);
      RETURN NIL;
    END;
    (* @<modName>_M3_imp.k field 0 = II_import (ptr to imported interface struct). *)
    impRef := MSIR.StructFieldRef(modName & "_M3_imp." & Fmt.Int(k), 0,
                                  MSIR.TPtr(MSIR.TPtr(MSIR.TVoid())));
    impPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), impRef);
    IF impPtr = NIL THEN RETURN NIL END;
    IF varByteOff = 0 THEN RETURN impPtr END;
    RETURN MSIR.BuildPtrAdd(CurrentBlock(), "", impPtr, varByteOff);
  END ImportChainAddr;

PROCEDURE GlobalMapAddImport(v: Variable.T;
                              ownerBinder: TEXT;  varByteOff: INTEGER;
                              varMSIRType: MSIR.T;
                              needsLoad: BOOLEAN := FALSE;
                              dataType: MSIR.T := NIL) =
  (* Register an imported (non-external) M3 variable as an import-chain entry.
     At code-generation time, LookupVar/LookupVarAddr loads the import pointer
     from @<curMod>_M3_imp.k and GEPs to varByteOff to reach the variable.
     needsLoad = TRUE for a large (indirect) global, whose import-chain slot
     holds a POINTER to separately-allocated storage; LookupVar* loads through
     it, returning a Ptr(dataType). *)
  BEGIN
    FOR i := 0 TO globalMapN - 1 DO
      IF globalMap[i].key = v THEN RETURN END;
    END;
    GrowGlobalMap ();
    (* No MSIR.ModuleAddGlobal call — import chain entries have no standalone global. *)
    globalMap[globalMapN].key         := v;
    globalMap[globalMapN].val         := NIL;
    globalMap[globalMapN].needsLoad   := needsLoad;
    globalMap[globalMapN].dataType    := dataType;
    globalMap[globalMapN].importBind  := ownerBinder;
    globalMap[globalMapN].varByteOff  := varByteOff;
    globalMap[globalMapN].varMSIRType := varMSIRType;
    INC(globalMapN);
  END GlobalMapAddImport;

PROCEDURE GlobalMapAddStruct(v: Variable.T;  g: MSIR.Global;  m: MSIR.Module;
                              infoName: TEXT;  byteOff: INTEGER;
                              fieldType: MSIR.T;  needsLoad: BOOLEAN := FALSE;
                              dataType: MSIR.T := NIL) =
  BEGIN
    FOR i := 0 TO globalMapN - 1 DO
      IF globalMap[i].key = v THEN RETURN END;
    END;
    GrowGlobalMap ();
    (* Patch the global with struct field info and a StructFieldRef value. *)
    MSIR.GlobalSetStructField(g, byteOff,
                              MSIR.StructFieldRef(infoName, byteOff, fieldType));
    MSIR.ModuleAddGlobal(m, g);
    globalMap[globalMapN].key         := v;
    globalMap[globalMapN].val         := g;
    globalMap[globalMapN].needsLoad   := needsLoad;
    globalMap[globalMapN].dataType    := dataType;
    globalMap[globalMapN].importBind  := NIL;
    globalMap[globalMapN].varByteOff  := 0;
    globalMap[globalMapN].varMSIRType := NIL;
    INC(globalMapN);
  END GlobalMapAddStruct;

PROCEDURE GrowContextStack () =
  (* Make room on procContextStack for one more context: procedures nest as
     deep as the source nests them. *)
  VAR n: REF ARRAY OF ProcContext;
  BEGIN
    IF procContextDepth >= NUMBER (procContextStack^) THEN
      n := NEW (REF ARRAY OF ProcContext, 2 * NUMBER (procContextStack^));
      SUBARRAY (n^, 0, procContextDepth)
        := SUBARRAY (procContextStack^, 0, procContextDepth);
      procContextStack := n;
    END;
  END GrowContextStack;

PROCEDURE GrowVarMap () =
  (* Make room in varMap for one more entry (B55). *)
  VAR n: VarMapRef;
  BEGIN
    IF varMap = NIL THEN
      varMap := NEW (VarMapRef, InitVarMap);
    ELSIF varMapN >= NUMBER (varMap^) THEN
      n := NEW (VarMapRef, 2 * NUMBER (varMap^));
      SUBARRAY (n^, 0, varMapN) := SUBARRAY (varMap^, 0, varMapN);
      varMap := n;
    END;
  END GrowVarMap;

PROCEDURE IsIntLike(mt: MSIR.T): BOOLEAN =
  (* an integer of a fixed width, BOOLEAN, or an enumeration *)
  BEGIN
    CASE MSIR.Kind(mt) OF
    | MSIR.TypeKind.I1,  MSIR.TypeKind.I8,  MSIR.TypeKind.I16, MSIR.TypeKind.I32,
      MSIR.TypeKind.I64, MSIR.TypeKind.W8,  MSIR.TypeKind.W16, MSIR.TypeKind.W32,
      MSIR.TypeKind.W64, MSIR.TypeKind.Enum => RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END IsIntLike;

PROCEDURE FitToSlot(blk: MSIR.Block;  v: MSIR.Value;  slotT: MSIR.T): MSIR.Value =
  VAR vt: MSIR.T;  w: INTEGER;
  BEGIN
    IF v = NIL OR slotT = NIL THEN RETURN v END;
    vt := MSIR.ValueType(v);
    IF MSIR.Equal(vt, slotT) OR NOT IsIntLike(slotT)
       OR NOT IsIntLike(vt) OR MSIR.BitWidth(vt) <= 0
       OR MSIR.BitWidth(slotT) <= 0 THEN
      RETURN v;
    END;
    w := MSIR.BitWidth(slotT);
    IF MSIR.BitWidth(vt) # w THEN
      v := CoerceToMSIR(blk, v, MSIR.TI(w));
    END;
    IF NOT MSIR.Equal(MSIR.ValueType(v), slotT) THEN
      v := MSIR.RetypeValue(v, slotT);
    END;
    RETURN v;
  END FitToSlot;

PROCEDURE VarMapAdd(v: Variable.T;  val: MSIR.Value;  storageType: MSIR.T) =
  (* Register a local variable in the varMap.  storageType is the narrow MType
     (actual memory layout).  wideType (ZType) and signedWiden are computed
     here from the M3 type: ordinals narrower than word size get TI64; sign
     is determined by whether the M3 type's lower bound is negative. *)
  VAR wideType    := storageType;
      signedWiden := FALSE;
  BEGIN
    GrowVarMap ();
    IF storageType # NIL THEN
      VAR vType: Type.T;  vg, vi, vlhs: BOOLEAN;
          lo, hi: Target.Int;
      BEGIN
        Variable.Split(v, vType, vg, vi, vlhs);
        (* Widen all ordinal types to their computation width (ZWidth) —
           including Enums.  TryStmt's exception value binding uses
           CoerceToMSIR to ZExt the TEnum value to the wide alloca, so ORD(n)
           works correctly. *)
        IF Type.IsOrdinal(vType) THEN
          wideType := MSIR.TI(MSIRType.ZWidth(vType));
          (* SExt if lower bound is negative (signed subrange), ZExt otherwise.
             BOOLEAN: lo=0 → ZExt ✓.  Short=[-30..-12]: lo<0 → SExt ✓. *)
          signedWiden := Type.GetBounds(vType, lo, hi) AND TInt.LT(lo, TInt.Zero);
        END;
      END;
    END;
    varMap[varMapN].key         := v;
    varMap[varMapN].isBitField  := FALSE;  (* slot reused: clear stale flag *)
    varMap[varMapN].val         := val;
    varMap[varMapN].storageType := storageType;
    varMap[varMapN].wideType    := wideType;
    varMap[varMapN].signedWiden := signedWiden;
    varMap[varMapN].container   := NIL;
    INC(varMapN);
  END VarMapAdd;

PROCEDURE VarMapContains(v: Variable.T): BOOLEAN =
  BEGIN
    FOR i := 0 TO varMapN - 1 DO
      IF varMap[i].key = v THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END VarMapContains;

PROCEDURE NoteModuleSrcFile() =
  VAR mf: TEXT;  ml: INTEGER;
  BEGIN
    IF NOT MSIREmit.IsEnabled() THEN RETURN END;
    Scanner.Here(mf, ml);
    IF mf # NIL THEN MSIR.ModuleSetSrcFile(MSIREmit.CurrentModule(), mf) END;
    (* The module body's own location, as BeginProc gives a procedure's: a
       body without one has no DISubprogram, so code inlined into it loses
       its debug information. *)
    IF curProc # NIL AND mf # NIL AND ml > 0 THEN
      MSIR.ProcSetSrcLoc(curProc, mf, ml);
      MSIR.SetCurrentSrcLine(ml);
    END;
  END NoteModuleSrcFile;

PROCEDURE BeginModuleInit(name: TEXT): BOOLEAN =
  VAR resultT: MSIR.T;
  BEGIN
    IF NOT MSIREmit.IsEnabled() THEN RETURN FALSE END;
    <* ASSERT curProc = NIL *>
    abandoned := FALSE;
    varMapN   := 0;
    curScope  := NIL;
    blockSeq  := 0;
    resultT   := MSIR.TVoid();
    curProc  := MSIR.NewProc(name, ARRAY OF MSIR.Param{}, resultT);
    curBlock := MSIR.NewBlock("entry", ARRAY OF MSIR.BlockParam{});
    MSIR.ProcAddBlock(curProc, curBlock);
    RETURN TRUE;
  END BeginModuleInit;

PROCEDURE ExtractRawBits (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                          VAR wordBits: INTEGER): MSIR.Value =
  VAR
    b         := curBlock;
    byteStart := bitOff DIV 8;
    bitInByte := bitOff MOD 8;
    p0        := MSIR.BuildPtrAdd (b, "", base, byteStart);
    b0        := MSIR.BuildLoad (b, "", MSIR.TI (8), p0);
    word      : MSIR.Value;
  BEGIN
    IF bitInByte + bitWidth <= 8 THEN
      word     := b0;
      wordBits := 8;
    ELSIF bitInByte + bitWidth <= 16 THEN
      (* Field spans exactly two bytes: stitch b0 | (b1 << 8) as i16 *)
      VAR p1  := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
          b1  := MSIR.BuildLoad (b, "", MSIR.TI (8), p1);
          b0w := MSIR.BuildZExt (b, "", b0, MSIR.TI (16));
          b1w := MSIR.BuildZExt (b, "", b1, MSIR.TI (16));
      BEGIN
        word := MSIR.BuildIOr (b, "", b0w,
                    MSIR.BuildIShl (b, "", b1w, MSIR.ConstInt (MSIR.TI (16), 8)));
      END;
      wordBits := 16;
    ELSIF bitInByte + bitWidth <= 24 THEN
      (* Field spans three bytes: stitch b0 | (b1<<8) | (b2<<16) as i32 *)
      VAR p1  := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
          p2  := MSIR.BuildPtrAdd (b, "", base, byteStart + 2);
          b1  := MSIR.BuildLoad (b, "", MSIR.TI (8), p1);
          b2  := MSIR.BuildLoad (b, "", MSIR.TI (8), p2);
          i32 := MSIR.TI (32);
          b0w := MSIR.BuildZExt (b, "", b0, i32);
          b1w := MSIR.BuildZExt (b, "", b1, i32);
          b2w := MSIR.BuildZExt (b, "", b2, i32);
      BEGIN
        word := MSIR.BuildIOr (b, "",
                  MSIR.BuildIOr (b, "", b0w,
                    MSIR.BuildIShl (b, "", b1w, MSIR.ConstInt (i32, 8))),
                  MSIR.BuildIShl (b, "", b2w, MSIR.ConstInt (i32, 16)));
      END;
      wordBits := 32;
    ELSIF bitInByte + bitWidth > 32 THEN
      (* Field spans five to nine bytes (e.g. RTHeapRep.Desc.link, 46 bits at
         bit 10): stitch the first min(8, n) bytes as i64.  A ninth byte
         (a 64-bit field not starting on a byte boundary) supplies the bits
         above 64 - bitInByte, ORed in after the shift below. *)
      VAR i64 := MSIR.TI (64);
          n   := (bitInByte + bitWidth + 7) DIV 8;
      BEGIN
        word := MSIR.BuildZExt (b, "", b0, i64);
        FOR k := 1 TO MIN (n, 8) - 1 DO
          word := MSIR.BuildIOr (b, "", word,
                    MSIR.BuildIShl (b, "",
                      MSIR.BuildZExt (b, "",
                        MSIR.BuildLoad (b, "", MSIR.TI (8),
                          MSIR.BuildPtrAdd (b, "", base, byteStart + k)),
                        i64),
                      MSIR.ConstInt (i64, 8 * k)));
        END;
        IF n > 8 THEN
          word := MSIR.BuildIOr (b, "",
                    MSIR.BuildILShr (b, "", word,
                      MSIR.ConstInt (i64, bitInByte)),
                    MSIR.BuildIShl (b, "",
                      MSIR.BuildZExt (b, "",
                        MSIR.BuildLoad (b, "", MSIR.TI (8),
                          MSIR.BuildPtrAdd (b, "", base, byteStart + 8)),
                        i64),
                      MSIR.ConstInt (i64, 64 - bitInByte)));
          bitInByte := 0;  (* already shifted into place *)
        END;
      END;
      wordBits := 64;
    ELSE
      (* Field spans four bytes: stitch four bytes as i32 *)
      VAR p1  := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
          p2  := MSIR.BuildPtrAdd (b, "", base, byteStart + 2);
          p3  := MSIR.BuildPtrAdd (b, "", base, byteStart + 3);
          b1  := MSIR.BuildLoad (b, "", MSIR.TI (8), p1);
          b2  := MSIR.BuildLoad (b, "", MSIR.TI (8), p2);
          b3  := MSIR.BuildLoad (b, "", MSIR.TI (8), p3);
          i32 := MSIR.TI (32);
          b0w := MSIR.BuildZExt (b, "", b0, i32);
          b1w := MSIR.BuildZExt (b, "", b1, i32);
          b2w := MSIR.BuildZExt (b, "", b2, i32);
          b3w := MSIR.BuildZExt (b, "", b3, i32);
      BEGIN
        word := MSIR.BuildIOr (b, "",
                  MSIR.BuildIOr (b, "", b0w,
                    MSIR.BuildIShl (b, "", b1w, MSIR.ConstInt (i32, 8))),
                  MSIR.BuildIOr (b, "",
                    MSIR.BuildIShl (b, "", b2w, MSIR.ConstInt (i32, 16)),
                    MSIR.BuildIShl (b, "", b3w, MSIR.ConstInt (i32, 24))));
      END;
      wordBits := 32;
    END;
    VAR
      wordT    := MSIR.TI (wordBits);
      shifted  := MSIR.BuildILShr (b, "", word,
                      MSIR.ConstInt (wordT, bitInByte));
      maskVal  : INTEGER := 1;
      extracted: MSIR.Value;
    BEGIN
      IF bitWidth >= wordBits THEN
        maskVal := -1;
      ELSE
        FOR i := 1 TO bitWidth DO maskVal := maskVal * 2 END;
        maskVal := maskVal - 1;
      END;
      extracted := MSIR.BuildIAnd (b, "", shifted, MSIR.ConstInt (wordT, maskVal));
      RETURN extracted;
    END;
  END ExtractRawBits;

PROCEDURE ExtractBitField (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                            rawFieldType: Type.T): MSIR.Value =
  VAR
    wordBits  : INTEGER;
    extracted := ExtractRawBits (base, bitOff, bitWidth, wordBits);
  BEGIN
    RETURN BitsToValue (extracted, wordBits, bitWidth, rawFieldType);
  END ExtractBitField;

(* The value of type rawFieldType that the low bitWidth bits of extracted
   (an integer of wordBits bits, the rest of it zero) are. *)
PROCEDURE BitsToValue (extracted: MSIR.Value;  wordBits, bitWidth: INTEGER;
                       rawFieldType: Type.T): MSIR.Value =
  VAR
    b         := curBlock;
    wordT     := MSIR.TI (wordBits);
  BEGIN
    BEGIN
      (* Aggregate field (a misaligned {i8,i8}/[3 x i8] record/array field read
         via Misaligned.TheField): the extracted bits are not a scalar ordinal —
         write them out as the aggregate's byte image and return the aggregate
         value, not a widened integer (p280 TestRecord/TestSmallArray). *)
      VAR fieldMsir := MSIRType.Translate (rawFieldType);
      BEGIN
        IF fieldMsir # NIL
           AND (MSIR.Kind (fieldMsir) = MSIR.TypeKind.Struct
                OR MSIR.Kind (fieldMsir) = MSIR.TypeKind.FixedArray) THEN
          (* Clamp the byte count to the aggregate's NATURAL size: a BITS n
             FOR <agg> field may declare MORE bits than the aggregate holds
             (BITS 17 FOR a 16-bit record), and ceil(n/8) would then write
             one byte past the temp alloca (stack clobber, p280 short
             aggregate reads). *)
          VAR natInfo : Type.Info;
              nB      := (bitWidth + 7) DIV 8;
              tmp     := MSIR.BuildAlloca (b, "", fieldMsir);
          BEGIN
            EVAL Type.CheckInfo (Type.StripPacked (rawFieldType), natInfo);
            IF natInfo.size > 0 THEN
              nB := MIN (nB, (natInfo.size + 7) DIV 8);
            END;
            FOR j := 0 TO nB - 1 DO
              MSIR.BuildStore (b,
                MSIR.BuildINarrow (b, "",
                  MSIR.BuildILShr (b, "", extracted,
                    MSIR.ConstInt (wordT, j * 8)),
                  MSIR.TI (8)),
                MSIR.BuildPtrAdd (b, "", tmp, j));
            END;
            RETURN MSIR.BuildLoad (b, "", fieldMsir, tmp);
          END;
        END;
      END;
      VAR
        packedBase : Type.T;
        naturalT   : MSIR.T;
        lo, hi     : Target.Int;
        doSExt     : BOOLEAN;
      BEGIN
        packedBase := Type.StripPacked (rawFieldType);  (* need not be packed itself *)
        naturalT := MSIRType.Translate (packedBase);
        IF naturalT # NIL AND MSIR.IsFloat (MSIR.Kind (naturalT))
           AND MSIR.BitWidth (naturalT) = bitWidth THEN
          (* a REAL or a LONGREAL at a bit position: the bits are its
             representation, not an integer to convert *)
          RETURN BitsAsFloat (extracted, naturalT);
        END;
        (* Widen the extracted bitfield to the ZType (machine width) so a
           bitfield read is a uniform-width value like every other ordinal read
           (e.g. RealFloat.Logb's `LOOPHOLE(x,Rep.T).exponent - 127`). *)
        naturalT := MSIRType.ComputeType (packedBase);
        IF naturalT = NIL THEN naturalT := MSIR.TI (Target.Integer.size) END;
        doSExt := Type.GetBounds (packedBase, lo, hi) AND TInt.LT (lo, TInt.Zero);
        VAR srcBits := wordBits;
            dstBits := MSIR.BitWidth (naturalT);
            inNat   : MSIR.Value;
        BEGIN
          (* First widen or narrow extracted to naturalT width. *)
          IF srcBits > dstBits
            THEN inNat := MSIR.BuildINarrow (b, "", extracted, naturalT)
          ELSIF srcBits < dstBits
            THEN inNat := MSIR.BuildZExt  (b, "", extracted, naturalT)
          ELSE       inNat := extracted
          END;
          IF doSExt AND dstBits > bitWidth THEN
            (* Sign-extend from bitWidth bits to dstBits via shift trick. *)
            VAR shift := MSIR.ConstInt (naturalT, dstBits - bitWidth);
            BEGIN
              RETURN MSIR.BuildIAShr (b, "",
                       MSIR.BuildIShl (b, "", inNat, shift), shift)
            END
          ELSE
            RETURN inNat
          END
        END;
      END;
    END;
  END BitsToValue;

(*------------------------------------------- a field at a run-time position *)

(* The bytes that a field of width bits (64 at most) at bit position pos
   from base lies in.  first is the address of the first of them, odd the
   field's bit offset in it (0 .. 7), and last the number of the last
   (0 .. 8).  The result is the first eight as one 64-bit integer, least
   significant byte first, and ninth the ninth (NIL if width is too small
   for the field ever to reach one).  Only the bytes the field lies in are
   read; in place of one after the last, the last is read again, since a
   byte after the field may be past the end of what base addresses.  pos is
   of the target's INTEGER type. *)
PROCEDURE SpanAt (base, pos: MSIR.Value;  width: INTEGER;
                  VAR first, odd, last, ninth: MSIR.Value): MSIR.Value =
  VAR
    b    := curBlock;
    intT := MSIR.TI (Target.Integer.size);
    i64T := MSIR.TI (64);
    n    := MIN ((width + 14) DIV 8, 9);
    acc, byte: MSIR.Value;
  BEGIN
    odd   := MSIR.BuildIAnd (b, "", pos, MSIR.ConstInt (intT, 7));
    first := MSIR.BuildPtrAddDyn (b, "", base,
               MSIR.BuildIAShr (b, "", pos, MSIR.ConstInt (intT, 3)));
    last  := MSIR.BuildILShr (b, "",
               MSIR.BuildIAdd (b, "", odd, MSIR.ConstInt (intT, width - 1)),
               MSIR.ConstInt (intT, 3));
    acc := MSIR.ConstInt (i64T, 0);
    FOR k := 0 TO MIN (n, 8) - 1 DO
      byte := SpanLoad (first, SpanByte (k, last));
      IF k > 0 THEN
        byte := MSIR.BuildIShl (b, "", byte, MSIR.ConstInt (i64T, 8 * k));
      END;
      acc := MSIR.BuildIOr (b, "", acc, byte);
    END;
    ninth := NIL;
    IF n > 8 THEN ninth := SpanLoad (first, SpanByte (8, last)) END;
    RETURN acc;
  END SpanAt;

PROCEDURE SpanLoad (first, rel: MSIR.Value): MSIR.Value =
  VAR b := curBlock;
  BEGIN
    RETURN MSIR.BuildZExt (b, "",
             MSIR.BuildLoad (b, "", MSIR.TI (8),
                             MSIR.BuildPtrAddDyn (b, "", first, rel)),
             MSIR.TI (64));
  END SpanLoad;

(* MIN (k, last): the k'th byte of the span, or its last. *)
PROCEDURE SpanByte (k: INTEGER;  last: MSIR.Value): MSIR.Value =
  VAR b := curBlock;  kV := MSIR.ConstInt (MSIR.TI (Target.Integer.size), k);
  BEGIN
    IF k = 0 THEN RETURN kV END;
    RETURN MSIR.BuildSelect (b, "",
             MSIR.BuildICmp (b, "", MSIR.CmpPred.Ult, last, kV), last, kV);
  END SpanByte;

(* v, of the target's INTEGER type, as a 64-bit integer. *)
PROCEDURE To64 (v: MSIR.Value): MSIR.Value =
  BEGIN
    IF Target.Integer.size >= 64 THEN RETURN v END;
    RETURN MSIR.BuildZExt (curBlock, "", v, MSIR.TI (64));
  END To64;

(* A 64-bit integer whose low width bits are ones. *)
PROCEDURE WidthMask (width: INTEGER): MSIR.Value =
  VAR i64T := MSIR.TI (64);
  BEGIN
    IF width >= 64 THEN RETURN MSIR.ConstInt (i64T, -1) END;
    RETURN MSIR.BuildILShr (curBlock, "", MSIR.ConstInt (i64T, -1),
                            MSIR.ConstInt (i64T, 64 - width));
  END WidthMask;

(* The value of type rawType held in width bits at bit position pos (of
   the target's INTEGER type) from base. *)
PROCEDURE ExtractBitsAt (base, pos: MSIR.Value;  width: INTEGER;
                         rawType: Type.T): MSIR.Value =
  BEGIN
    IF width <= 0 OR width > 64 THEN
      Abandon ("a packed value of more than 64 bits at a bit position not "
               & "known until run time");
      RETURN NIL;
    END;
    RETURN BitsToValue (ExtractRawAt (base, pos, width), 64, width, rawType);
  END ExtractBitsAt;

(* Those bits (64 at most) as a 64-bit integer, the rest of it zero. *)
PROCEDURE ExtractRawAt (base, pos: MSIR.Value;  width: INTEGER): MSIR.Value =
  VAR first, odd, last, ninth, acc: MSIR.Value;  b: MSIR.Block;
      i64T := MSIR.TI (64);
  BEGIN
    acc := SpanAt (base, pos, width, first, odd, last, ninth);
    b := curBlock;
    odd := To64 (odd);
    acc := MSIR.BuildILShr (b, "", acc, odd);
    IF ninth # NIL THEN
      (* its bits from 64 - odd up: none of them if odd is 0.  When the
         field ends before a ninth byte, these are bits above the field. *)
      acc := MSIR.BuildIOr (b, "", acc,
               MSIR.BuildIShl (b, "",
                 MSIR.BuildIShl (b, "", ninth, MSIR.ConstInt (i64T, 1)),
                 MSIR.BuildISub (b, "", MSIR.ConstInt (i64T, 63), odd)));
    END;
    RETURN MSIR.BuildIAnd (b, "", acc, WidthMask (width));
  END ExtractRawAt;

(* Store rhs in the width bits at bit position pos from base, leaving the
   other bits of the bytes they lie in as they are. *)
PROCEDURE InsertBitsAt (base, pos: MSIR.Value;  width: INTEGER;
                        rhs: MSIR.Value) =
  VAR
    first, odd, last, ninth, acc, v, rel, mask, up, byte: MSIR.Value;
    b: MSIR.Block;  i64T := MSIR.TI (64);  i8T := MSIR.TI (8);
    intT := MSIR.TI (Target.Integer.size);
    vb: INTEGER;
  BEGIN
    IF width <= 0 OR width > 64 THEN
      Abandon ("a store to a packed value of more than 64 bits at a bit "
               & "position not known until run time");
      RETURN;
    END;
    rhs := RhsBits (rhs, width);
    acc := SpanAt (base, pos, width, first, odd, last, ninth);
    b := curBlock;
    odd := To64 (odd);
    vb := MSIR.BitWidth (MSIR.ValueType (rhs));
    IF vb < 64 THEN v := MSIR.BuildZExt (b, "", rhs, i64T);
    ELSIF vb > 64 THEN v := MSIR.BuildINarrow (b, "", rhs, i64T);
    ELSE v := rhs;
    END;
    mask := WidthMask (width);
    v := MSIR.BuildIAnd (b, "", v, mask);
    acc := MSIR.BuildIOr (b, "",
             MSIR.BuildIAnd (b, "", acc,
               MSIR.BuildIXor (b, "", MSIR.BuildIShl (b, "", mask, odd),
                               MSIR.ConstInt (i64T, -1))),
             MSIR.BuildIShl (b, "", v, odd));
    (* back to the bytes read: the k'th, or the last again *)
    FOR k := 0 TO MIN ((width + 14) DIV 8, 8) - 1 DO
      rel := SpanByte (k, last);
      MSIR.BuildStore (b, SpanPart (acc, rel),
                       MSIR.BuildPtrAddDyn (b, "", first, rel));
    END;
    IF ninth # NIL THEN
      (* the bits of the value from 64 - odd up, into the ninth byte; or,
         if the field ends before it, the last byte again *)
      up := MSIR.BuildISub (b, "", MSIR.ConstInt (i64T, 63), odd);
      ninth := MSIR.BuildIOr (b, "",
                 MSIR.BuildIAnd (b, "", ninth,
                   MSIR.BuildIXor (b, "",
                     MSIR.BuildILShr (b, "",
                       MSIR.BuildILShr (b, "", mask, MSIR.ConstInt (i64T, 1)),
                       up),
                     MSIR.ConstInt (i64T, -1))),
                 MSIR.BuildILShr (b, "",
                   MSIR.BuildILShr (b, "", v, MSIR.ConstInt (i64T, 1)), up));
      rel := SpanByte (8, last);
      byte := MSIR.BuildSelect (b, "",
                MSIR.BuildICmp (b, "", MSIR.CmpPred.Ult, last,
                                MSIR.ConstInt (intT, 8)),
                SpanPart (acc, MSIR.BuildIAnd (b, "", rel,
                                               MSIR.ConstInt (intT, 7))),
                MSIR.BuildINarrow (b, "", ninth, i8T));
      MSIR.BuildStore (b, byte, MSIR.BuildPtrAddDyn (b, "", first, rel));
    END;
  END InsertBitsAt;

(* Byte rel (0 .. 7) of the 64-bit acc. *)
PROCEDURE SpanPart (acc, rel: MSIR.Value): MSIR.Value =
  VAR b := curBlock;  i64T := MSIR.TI (64);
  BEGIN
    RETURN MSIR.BuildINarrow (b, "",
             MSIR.BuildILShr (b, "", acc,
               MSIR.BuildIShl (b, "", To64 (rel), MSIR.ConstInt (i64T, 3))),
             MSIR.TI (8));
  END SpanPart;

(*---------------------------------------- more than 64 bits at a bit location *)

(* A record or array value of more than 64 bits that is not at a byte
   address is read and written a byte at a time.  pos = NIL: it is at
   bitOff from base.  Otherwise it is at bit position pos + bitOff from
   base, pos of the target's INTEGER type. *)

PROCEDURE ExtractWide (base, pos: MSIR.Value;  bitOff, width: INTEGER;
                       rawType: Type.T): MSIR.Value =
  VAR
    b    := curBlock;
    t    := MSIRType.Translate (rawType);
    intT := MSIR.TI (Target.Integer.size);
    nB   := (width + 7) DIV 8;
    natInfo: Type.Info;  tmp, v: MSIR.Value;  w, wordBits: INTEGER;
  BEGIN
    IF t = NIL OR (MSIR.Kind (t) # MSIR.TypeKind.Struct
                   AND MSIR.Kind (t) # MSIR.TypeKind.FixedArray) THEN
      Abandon ("a packed value of more than 64 bits that is not a record "
               & "or an array");
      RETURN NIL;
    END;
    (* no more bytes than the value has: BITS n FOR T may be more than T's *)
    EVAL Type.CheckInfo (Type.StripPacked (rawType), natInfo);
    IF natInfo.size > 0 THEN nB := MIN (nB, (natInfo.size + 7) DIV 8) END;
    tmp := MSIR.BuildAlloca (b, "", t);
    FOR j := 0 TO nB - 1 DO
      w := MIN (8, width - 8 * j);
      IF pos = NIL THEN
        v := ExtractRawBits (base, bitOff + 8 * j, w, wordBits);
      ELSE
        v := ExtractRawAt (base,
               MSIR.BuildIAdd (curBlock, "", pos,
                               MSIR.ConstInt (intT, bitOff + 8 * j)), w);
        wordBits := 64;
      END;
      b := curBlock;
      IF wordBits > 8 THEN v := MSIR.BuildINarrow (b, "", v, MSIR.TI (8)) END;
      MSIR.BuildStore (b, v, MSIR.BuildPtrAdd (b, "", tmp, j));
    END;
    RETURN MSIR.BuildLoad (curBlock, "", t, tmp);
  END ExtractWide;

PROCEDURE InsertWide (base, pos: MSIR.Value;  bitOff, width: INTEGER;
                      rhs: MSIR.Value) =
  VAR
    b    := curBlock;
    aggT := MSIR.ValueType (rhs);
    kind := MSIR.Kind (aggT);
    intT := MSIR.TI (Target.Integer.size);
    nB   := (width + 7) DIV 8;
    aggB, w: INTEGER;  tmp, byte: MSIR.Value;
  BEGIN
    IF kind # MSIR.TypeKind.Struct AND kind # MSIR.TypeKind.FixedArray THEN
      Abandon ("a store to a packed value of more than 64 bits that is not "
               & "a record or an array");
      RETURN;
    END;
    aggB := AggByteSize (aggT);
    IF aggB > 0 THEN nB := MIN (nB, aggB) END;
    tmp := MSIR.BuildAlloca (b, "", aggT);
    MSIR.BuildStore (b, rhs, tmp);
    FOR j := 0 TO nB - 1 DO
      b := curBlock;
      w := MIN (8, width - 8 * j);
      byte := MSIR.BuildLoad (b, "", MSIR.TI (8),
                              MSIR.BuildPtrAdd (b, "", tmp, j));
      IF pos = NIL THEN
        InsertBitField (base, bitOff + 8 * j, w, byte);
      ELSE
        InsertBitsAt (base,
          MSIR.BuildIAdd (b, "", pos, MSIR.ConstInt (intT, bitOff + 8 * j)),
          w, byte);
      END;
    END;
  END InsertWide;

(* An aggregate to be stored in bitWidth bits (a small record or array
   value stored into a misaligned field, p280) as an integer of its bytes;
   any other value as it is. *)
PROCEDURE FloatAsBits (f: MSIR.Value): MSIR.Value =
  VAR fT := MSIR.ValueType (f);  slot := MSIR.BuildAlloca (curBlock, "", fT);
      iT := MSIR.TI (MSIR.BitWidth (fT));
  BEGIN
    MSIR.BuildStore (curBlock, f, slot);
    RETURN MSIR.BuildLoad (curBlock, "", iT,
                           MSIR.RetypeValue (slot, MSIR.TPtr (iT)));
  END FloatAsBits;

PROCEDURE BitsAsFloat (bits: MSIR.Value;  fT: MSIR.T): MSIR.Value =
  VAR w := MSIR.BitWidth (fT);  iT := MSIR.TI (w);
      have := MSIR.BitWidth (MSIR.ValueType (bits));  slot: MSIR.Value;
  BEGIN
    IF have > w THEN bits := MSIR.BuildINarrow (curBlock, "", bits, iT);
    ELSIF have < w THEN bits := MSIR.BuildZExt (curBlock, "", bits, iT);
    END;
    slot := MSIR.BuildAlloca (curBlock, "", iT);
    MSIR.BuildStore (curBlock, bits, slot);
    RETURN MSIR.BuildLoad (curBlock, "", fT,
                           MSIR.RetypeValue (slot, MSIR.TPtr (fT)));
  END BitsAsFloat;

PROCEDURE RhsBits (rhs: MSIR.Value;  bitWidth: INTEGER): MSIR.Value =
  VAR b := curBlock;  rhsK := MSIR.Kind (MSIR.ValueType (rhs));
  BEGIN
    IF MSIR.IsFloat (rhsK) THEN
      (* a REAL or a LONGREAL stored at a bit position: its representation,
         not its value converted to an integer *)
      RETURN FloatAsBits (rhs);
    END;
    IF rhsK = MSIR.TypeKind.Struct OR rhsK = MSIR.TypeKind.FixedArray THEN
      VAR aggT := MSIR.ValueType (rhs);
          nB   := (bitWidth + 7) DIV 8;
          intT := MSIR.TI (Target.Integer.size);
          tmp  := MSIR.BuildAlloca (b, "", aggT);
          acc  : MSIR.Value;
          aggB : INTEGER;
      BEGIN
        (* Clamp to the aggregate's own byte size: the declared field width
           (BITS n FOR <agg>) may exceed the aggregate's bits, and reading
           ceil(n/8) bytes would run past the spill temp. *)
        aggB := AggByteSize (aggT);
        IF aggB > 0 THEN nB := MIN (nB, aggB) END;
        (* an integer that holds them: of more than four bytes, 64 bits
           on a 32-bit target too *)
        IF nB * Target.Byte > Target.Integer.size THEN intT := MSIR.TI (64) END;
        acc := MSIR.ConstInt (intT, 0);
        MSIR.BuildStore (b, rhs, tmp);
        FOR j := 0 TO nB - 1 DO
          VAR bj := MSIR.BuildLoad (b, "", MSIR.TI (8),
                      MSIR.BuildPtrAdd (b, "", tmp, j));
          BEGIN
            acc := MSIR.BuildIOr (b, "", acc,
                     MSIR.BuildIShl (b, "", MSIR.BuildZExt (b, "", bj, intT),
                       MSIR.ConstInt (intT, j * 8)));
          END;
        END;
        RETURN acc;
      END;
    END;
    RETURN rhs;
  END RhsBits;

PROCEDURE AggByteSize (t: MSIR.T): INTEGER =
  (* Byte size of an MSIR value type; -1 when it cannot be determined. *)
  VAR w: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN -1 END;
    CASE MSIR.Kind (t) OF
    | MSIR.TypeKind.FixedArray =>
        VAR eb := AggByteSize (MSIR.FixedArrayElt (t));
        BEGIN
          IF eb <= 0 THEN RETURN -1 END;
          RETURN MSIR.FixedArrayLen (t) * eb;
        END;
    | MSIR.TypeKind.Struct =>
        VAR n := MSIR.StructFieldCount (t);
        BEGIN
          IF n = 0 THEN RETURN 0 END;
          VAR f  := MSIR.StructField (t, n - 1);
              eb := AggByteSize (f.type);
          BEGIN
            IF eb <= 0 THEN RETURN -1 END;
            (* f.offset is in bits (MSIR.Field) *)
            RETURN (f.offset + eb * Target.Byte + Target.Byte - 1) DIV Target.Byte;
          END;
        END;
    | MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot =>
        RETURN Target.Address.bytes;
    ELSE
        w := MSIR.BitWidth (t);
        IF w <= 0 THEN RETURN -1 END;
        RETURN (w + 7) DIV 8;
    END;
  END AggByteSize;

PROCEDURE InsertBitField (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                           rhs: MSIR.Value) =
  VAR
    b         := curBlock;
    byteStart := bitOff DIV 8;
    bitInByte := bitOff MOD 8;
    p0        : MSIR.Value;
    b0        : MSIR.Value;
    maskVal   : INTEGER := 1;
  BEGIN
    IF bitWidth > 64 THEN
      InsertWide (base, NIL, bitOff, bitWidth, rhs);
      RETURN;
    END;
    (* an aggregate (a small record or array value) as its bytes *)
    rhs := RhsBits (rhs, bitWidth);
    (* Wide field: > 16 bits (> 2 bytes).  Decompose into 8-bit chunks, each
       injected by a recursive single/two-byte InsertBitField call. *)
    IF bitInByte + bitWidth > 16 THEN
      VAR rhsBits  := MSIR.BitWidth (MSIR.ValueType (rhs));
          (* at least INTEGER width; a LONGINT field wider than INTEGER (on
             a 32-bit target) keeps its width, not truncated *)
          natBits  := MAX (Target.Integer.size, rhsBits);
          intT     : MSIR.T;
          rhsNat   : MSIR.Value;
          bitsLeft := bitWidth;
          boff     := bitOff;
      BEGIN
        (* A field wider than the value (more than 32 bits, with an INTEGER
           value, on a 32-bit target): the bytes are taken from the value
           at the field's width, an INTEGER being signed. *)
        IF bitWidth > natBits THEN natBits := 64 END;
        intT := MSIR.TI (natBits);
        IF rhsBits >= natBits THEN
          rhsNat := rhs;
        ELSIF rhsBits < Target.Integer.size THEN
          rhsNat := MSIR.BuildZExt (b, "", rhs, intT);
        ELSE
          rhsNat := MSIR.BuildSExt (b, "", rhs, intT);
        END;
        WHILE bitsLeft > 0 DO
          b := curBlock;
          VAR bitsNow := MIN (8, bitsLeft);
              jByte   := (boff - bitOff) DIV 8;
              shifted := MSIR.BuildILShr (b, "", rhsNat,
                             MSIR.ConstInt (intT, jByte * 8));
              byteJ   := MSIR.BuildIAnd (b, "", shifted,
                             MSIR.ConstInt (intT, 16_FF));
          BEGIN
            InsertBitField (base, boff, bitsNow, byteJ);
            INC (boff, bitsNow);
            DEC (bitsLeft, bitsNow);
          END;
        END;
      END;
      RETURN;
    END;
    p0 := MSIR.BuildPtrAdd (b, "", base, byteStart);
    b0 := MSIR.BuildLoad (b, "", MSIR.TI (8), p0);
    FOR i := 1 TO bitWidth DO maskVal := maskVal * 2 END;
    maskVal := maskVal - 1;   (* (1 << bitWidth) - 1 *)
    IF bitInByte + bitWidth <= 8 THEN
      VAR mk : INTEGER := maskVal;
      BEGIN
        FOR i := 1 TO bitInByte DO mk := mk * 2 END;
        mk := mk MOD 256;
        VAR i8T     := MSIR.TI (8);
            rhsBits := MSIR.BitWidth (MSIR.ValueType (rhs));
            notMask := MSIR.ConstInt (i8T, (256 - mk - 1) MOD 256);
            val8    : MSIR.Value;
            shifted : MSIR.Value;
          cleared : MSIR.Value;
          merged  : MSIR.Value;
        BEGIN
          IF rhsBits > 8
            THEN val8 := MSIR.BuildINarrow (b, "", rhs, i8T)
          ELSIF rhsBits < 8
            THEN val8 := MSIR.BuildZExt  (b, "", rhs, i8T)
          ELSIF MSIR.Equal (MSIR.ValueType (rhs), i8T)
            THEN val8 := rhs
          ELSE       val8 := MSIR.RetypeValue (rhs, i8T)
          END;
          (* only the field's bits: a negative value of a signed
             subrange is all ones above them *)
          shifted := MSIR.BuildIShl (b, "",
                       MSIR.BuildIAnd (b, "", val8, MSIR.ConstInt (i8T, maskVal)),
                       MSIR.ConstInt (i8T, bitInByte));
          cleared := MSIR.BuildIAnd (b, "", b0, notMask);
          merged  := MSIR.BuildIOr  (b, "", cleared, shifted);
          MSIR.BuildStore (b, merged, p0);
        END;
      END;
    ELSE
      VAR
        p1   := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
        b1   := MSIR.BuildLoad   (b, "", MSIR.TI (8), p1);
        b0w  := MSIR.BuildZExt   (b, "", b0, MSIR.TI (16));
        b1w  := MSIR.BuildZExt   (b, "", b1, MSIR.TI (16));
        word := MSIR.BuildIOr    (b, "", b0w,
                    MSIR.BuildIShl (b, "", b1w, MSIR.ConstInt (MSIR.TI (16), 8)));
        mk16 : INTEGER := maskVal;
      BEGIN
        FOR i := 1 TO bitInByte DO mk16 := mk16 * 2 END;
        VAR
          notMask16 := MSIR.ConstInt (MSIR.TI (16), (16_10000 - mk16 - 1) MOD 16_10000);
          rhsBitsX  := MSIR.BitWidth (MSIR.ValueType (rhs));
          bwT       := MSIR.TI (bitWidth);
          valTrunc  : MSIR.Value;
          val16     : MSIR.Value;
          shiftedV  : MSIR.Value;
          merged    : MSIR.Value;
        BEGIN
          IF rhsBitsX > bitWidth
            THEN valTrunc := MSIR.BuildINarrow (b, "", rhs, bwT)
          ELSIF rhsBitsX < bitWidth
            THEN valTrunc := MSIR.BuildZExt  (b, "", rhs, bwT)
          ELSE       valTrunc := rhs
          END;
          val16    := MSIR.BuildZExt  (b, "", valTrunc, MSIR.TI (16));
          shiftedV := MSIR.BuildIShl  (b, "", val16,
                          MSIR.ConstInt (MSIR.TI (16), bitInByte));
          merged   := MSIR.BuildIOr (b, "",
                          MSIR.BuildIAnd (b, "", word, notMask16), shiftedV);
          MSIR.BuildStore (b, MSIR.BuildINarrow (b, "", merged, MSIR.TI (8)), p0);
          MSIR.BuildStore (b, MSIR.BuildINarrow (b, "",
                                MSIR.BuildILShr (b, "", merged,
                                    MSIR.ConstInt (MSIR.TI (16), 8)),
                                MSIR.TI (8)), p1);
        END;
      END;
    END;
  END InsertBitField;

PROCEDURE ExtractBitFieldDyn (base: MSIR.Value;  eltPack: INTEGER;
                               containerBits: INTEGER;
                               idx: MSIR.Value;  rawEltType: Type.T): MSIR.Value =
  VAR b    := curBlock;
      intT := MSIR.TI (Target.Integer.size);
      i8T  := MSIR.TI (8);
  BEGIN
    IF 8 MOD eltPack # 0 THEN
      (* Non-power-of-2 eltPack (e.g. 6-bit SixBit in 16-bit TwelveBit array).
         Load the entire container as a wide integer, shift, and mask.
         BitOffset(i) = i * eltPack.  containerBits must be a multiple of 8
         and ≤ 64.  Returns NIL if containerBits is unknown or too large. *)
      IF containerBits <= 0 OR containerBits MOD 8 # 0 OR containerBits > 64 THEN
        RETURN NIL;
      END;
      VAR wideT    := MSIR.TI (containerBits);
          voidBase := MSIR.BuildPtrAddDyn (b, "", base, MSIR.ConstInt (intT, 0));
          loaded   := MSIR.BuildLoad (b, "", wideT, voidBase);
          idxW     := idx;
          maskV    : INTEGER := 1;
          idxBitsW := MSIR.BitWidth (MSIR.ValueType (idx));
      BEGIN
        IF idxBitsW # containerBits THEN
          IF idxBitsW > containerBits
            THEN idxW := MSIR.BuildINarrow (b, "", idx, wideT)  (* e.g. i64→i32 *)
            ELSE idxW := MSIR.BuildZExt  (b, "", idx, wideT)  (* e.g. i8→i32  *)
          END;
        END;
        (* shift = idx * eltPack *)
        VAR shift := MSIR.BuildIMul (b, "", idxW,
                       MSIR.ConstInt (wideT, eltPack));
            shiftedW := MSIR.BuildILShr (b, "", loaded, shift);
        BEGIN
          FOR i := 1 TO eltPack DO maskV := maskV * 2 END;
          maskV := maskV - 1;
          RETURN BitsToValue (
                   MSIR.BuildIAnd (b, "", shiftedW, MSIR.ConstInt (wideT, maskV)),
                   containerBits, eltPack, rawEltType);
        END;
      END;
    END;
    VAR idxW := idx;
    BEGIN
      IF MSIR.BitWidth (MSIR.ValueType (idx)) # Target.Integer.size THEN
        idxW := MSIR.BuildZExt (b, "", idx, intT);
      END;
      VAR elemsPerByte := 8 DIV eltPack;
          logEPB       := 0;
          tmp          := elemsPerByte;
      BEGIN
        WHILE tmp > 1 DO logEPB := logEPB + 1; tmp := tmp DIV 2 END;
        (* byteOff = idx >> logEPB  (byte containing element idx) *)
        VAR byteOff    := MSIR.BuildILShr (b, "", idxW,
                              MSIR.ConstInt (intT, logEPB));
            bytePtr    := MSIR.BuildPtrAddDyn (b, "", base, byteOff);
            loaded     := MSIR.BuildLoad (b, "", i8T, bytePtr);
            (* bitInByte = (idx AND (elemsPerByte-1)) * eltPack *)
            modMask    := MSIR.ConstInt (intT, elemsPerByte - 1);
            bitInByteW := MSIR.BuildIMul (b, "",
                              MSIR.BuildIAnd (b, "", idxW, modMask),
                              MSIR.ConstInt (intT, eltPack));
            bitInByte8 := MSIR.BuildINarrow (b, "", bitInByteW, i8T);
            shifted    := MSIR.BuildILShr (b, "", loaded, bitInByte8);
            maskVal    : INTEGER := 1;
            extracted  : MSIR.Value;
        BEGIN
          FOR i := 1 TO eltPack DO maskVal := maskVal * 2 END;
          maskVal := maskVal - 1;   (* (1 << eltPack) - 1 *)
          extracted := MSIR.BuildIAnd (b, "", shifted,
                           MSIR.ConstInt (i8T, maskVal));
          RETURN BitsToValue (extracted, 8, eltPack, rawEltType);
        END;
      END;
    END;
  END ExtractBitFieldDyn;

PROCEDURE InsertBitFieldDyn (base: MSIR.Value;  eltPack: INTEGER;
                              containerBits: INTEGER := 0;
                              idx: MSIR.Value;  rhs: MSIR.Value) =
  VAR b    := curBlock;
      intT := MSIR.TI (Target.Integer.size);
      i8T  := MSIR.TI (8);
  BEGIN
    (* an aggregate (a small record or array value) as its bytes *)
    rhs := RhsBits (rhs, eltPack);
    b := curBlock;
    IF 8 MOD eltPack # 0 THEN
      (* Non-power-of-2 eltPack: an element may cross a byte, so read-modify-
         write the whole container, as ExtractBitFieldDyn reads it (and as the
         C backend sizes the container from the base, #1328).  BitOffset(i) =
         i * eltPack.  As there, containerBits must be a multiple of 8 and
         <= 64. *)
      IF containerBits <= 0 OR containerBits MOD 8 # 0 OR containerBits > 64 THEN
        Abandon ("store into a packed element whose container is not 8..64 bits");
        RETURN;
      END;
      VAR wideT    := MSIR.TI (containerBits);
          voidBase := MSIR.BuildPtrAddDyn (b, "", base, MSIR.ConstInt (intT, 0));
          loaded   := MSIR.BuildLoad (b, "", wideT, voidBase);
          idxW     := idx;
          rhsW     := rhs;
          maskV    : INTEGER := 1;
          idxBitsW := MSIR.BitWidth (MSIR.ValueType (idx));
          rhsBitsW := MSIR.BitWidth (MSIR.ValueType (rhs));
      BEGIN
        IF idxBitsW > containerBits THEN
          idxW := MSIR.BuildINarrow (b, "", idx, wideT);
        ELSIF idxBitsW < containerBits THEN
          idxW := MSIR.BuildZExt (b, "", idx, wideT);
        END;
        IF rhsBitsW > containerBits THEN
          rhsW := MSIR.BuildINarrow (b, "", rhs, wideT);
        ELSIF rhsBitsW < containerBits THEN
          rhsW := MSIR.BuildZExt (b, "", rhs, wideT);
        END;
        FOR i := 1 TO eltPack DO maskV := maskV * 2 END;
        maskV := maskV - 1;   (* (1 << eltPack) - 1 *)
        VAR shift   := MSIR.BuildIMul (b, "", idxW,
                         MSIR.ConstInt (wideT, eltPack));
            maskW   := MSIR.ConstInt (wideT, maskV);
            notMask := MSIR.BuildIXor (b, "",
                         MSIR.BuildIShl (b, "", maskW, shift),
                         MSIR.ConstInt (wideT, -1));
            valW    := MSIR.BuildIShl (b, "",
                         MSIR.BuildIAnd (b, "", rhsW, maskW), shift);
            merged  := MSIR.BuildIOr (b, "",
                         MSIR.BuildIAnd (b, "", loaded, notMask), valW);
        BEGIN
          MSIR.BuildStore (b, merged, voidBase);
        END;
      END;
      RETURN;
    END;
    VAR idxW := idx;
    BEGIN
      IF MSIR.BitWidth (MSIR.ValueType (idx)) # Target.Integer.size THEN
        idxW := MSIR.BuildZExt (b, "", idx, intT);
      END;
      VAR elemsPerByte := 8 DIV eltPack;
          logEPB       := 0;
          tmp          := elemsPerByte;
      BEGIN
        WHILE tmp > 1 DO logEPB := logEPB + 1; tmp := tmp DIV 2 END;
        VAR byteOff    := MSIR.BuildILShr (b, "", idxW,
                              MSIR.ConstInt (intT, logEPB));
            bytePtr    := MSIR.BuildPtrAddDyn (b, "", base, byteOff);
            b0         := MSIR.BuildLoad (b, "", i8T, bytePtr);
            modMask    := MSIR.ConstInt (intT, elemsPerByte - 1);
            bitInByteW := MSIR.BuildIMul (b, "",
                              MSIR.BuildIAnd (b, "", idxW, modMask),
                              MSIR.ConstInt (intT, eltPack));
            bitInByte8 := MSIR.BuildINarrow (b, "", bitInByteW, i8T);
            maskVal    : INTEGER := 1;
        BEGIN
          FOR i := 1 TO eltPack DO maskVal := maskVal * 2 END;
          maskVal := maskVal - 1;   (* (1 << eltPack) - 1 *)
          VAR
            mask8       := MSIR.ConstInt (i8T, maskVal);
            shiftedMask := MSIR.BuildIShl  (b, "", mask8, bitInByte8);
            notMask8    := MSIR.BuildIXor  (b, "", shiftedMask,
                               MSIR.ConstInt (i8T, 255));
            val8        := MSIR.BuildINarrow (b, "", rhs, i8T);
            (* only the element's bits (a negative value is all ones) *)
            positioned  := MSIR.BuildIShl  (b, "",
                             MSIR.BuildIAnd (b, "", val8, mask8), bitInByte8);
            cleared     := MSIR.BuildIAnd  (b, "", b0, notMask8);
            merged      := MSIR.BuildIOr   (b, "", cleared, positioned);
          BEGIN
            MSIR.BuildStore (b, merged, bytePtr);
          END;
        END;
      END;
    END;
  END InsertBitFieldDyn;

PROCEDURE ExtractBitLoc (READONLY loc: MSIRBitLoc.T): MSIR.Value =
  VAR at: MSIR.Value;
  BEGIN
    IF loc.width > 64 THEN
      IF loc.idx = NIL THEN
        RETURN ExtractWide (loc.base, NIL, loc.bitOff, loc.width, loc.type);
      ELSIF ByteStride (loc, at) THEN
        RETURN ExtractWide (at, NIL, loc.bitOff, loc.width, loc.type);
      ELSE
        RETURN ExtractWide (loc.base, BitPosition (loc), 0, loc.width, loc.type);
      END;
    ELSIF loc.idx = NIL THEN
      RETURN ExtractBitField (loc.base, loc.bitOff, loc.width, loc.type);
    ELSIF IsElementLoc (loc) THEN
      RETURN ExtractBitFieldDyn (loc.base, loc.width, loc.containerBits,
                                 loc.idx, loc.type);
    ELSIF ByteStride (loc, at) THEN
      RETURN ExtractBitField (at, loc.bitOff, loc.width, loc.type);
    ELSE
      RETURN ExtractBitsAt (loc.base, BitPosition (loc), loc.width, loc.type);
    END;
  END ExtractBitLoc;

(* loc is an element of a packed array at its base, located by its index
   alone, in a way Extract/InsertBitFieldDyn handle: a pack that divides a
   byte, or an array of 64 bits or fewer loaded whole. *)
PROCEDURE IsElementLoc (READONLY loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN loc.idx # NIL AND loc.bitOff = 0
       AND (loc.scale = 0 OR loc.scale = loc.width)
       AND loc.width > 0
       AND (8 MOD loc.width = 0
            OR (loc.containerBits > 0 AND loc.containerBits MOD 8 = 0
                AND loc.containerBits <= 64));
  END IsElementLoc;

(* The run-time part of loc's position, as an integer of the target's
   INTEGER type.  An index is not negative. *)
PROCEDURE LocIndex (READONLY loc: MSIRBitLoc.T): MSIR.Value =
  VAR b := curBlock;  intT := MSIR.TI (Target.Integer.size);
      bits := MSIR.BitWidth (MSIR.ValueType (loc.idx));
  BEGIN
    IF bits < Target.Integer.size THEN
      RETURN MSIR.BuildZExt (b, "", loc.idx, intT);
    ELSIF bits > Target.Integer.size THEN
      RETURN MSIR.BuildINarrow (b, "", loc.idx, intT);
    ELSE
      RETURN loc.idx;
    END;
  END LocIndex;

(* The bits one unit of loc.idx is. *)
PROCEDURE LocScale (READONLY loc: MSIRBitLoc.T): INTEGER =
  BEGIN
    IF loc.scale # 0 THEN RETURN loc.scale END;
    RETURN loc.width;
  END LocScale;

(* The bit position of loc from its base: bitOff + idx * scale. *)
PROCEDURE BitPosition (READONLY loc: MSIRBitLoc.T): MSIR.Value =
  VAR b := curBlock;  intT := MSIR.TI (Target.Integer.size);
      pos := LocIndex (loc);  scale := LocScale (loc);
  BEGIN
    IF scale # 1 THEN
      pos := MSIR.BuildIMul (b, "", pos, MSIR.ConstInt (intT, scale));
    END;
    IF loc.bitOff # 0 THEN
      pos := MSIR.BuildIAdd (b, "", pos, MSIR.ConstInt (intT, loc.bitOff));
    END;
    RETURN pos;
  END BitPosition;

(* The run-time part of loc's position is a whole number of bytes: at is
   the address it is at, which loc.bitOff is then from. *)
PROCEDURE ByteStride (READONLY loc: MSIRBitLoc.T;  VAR at: MSIR.Value): BOOLEAN =
  VAR b := curBlock;  intT := MSIR.TI (Target.Integer.size);
      scale := LocScale (loc);  off: MSIR.Value;
  BEGIN
    IF loc.idx = NIL OR scale MOD 8 # 0 THEN RETURN FALSE END;
    off := LocIndex (loc);
    IF scale # 8 THEN
      off := MSIR.BuildIMul (b, "", off, MSIR.ConstInt (intT, scale DIV 8));
    END;
    at := MSIR.BuildPtrAddDyn (b, "", loc.base, off);
    RETURN TRUE;
  END ByteStride;

PROCEDURE BitLocAddr (READONLY loc: MSIRBitLoc.T;  errCode: INTEGER): MSIR.Value =
  VAR b := curBlock;  intT := MSIR.TI (Target.Integer.size);
      at, pos: MSIR.Value;
  BEGIN
    IF loc.readOnly THEN RETURN NIL END;
    IF loc.idx = NIL OR LocScale (loc) MOD 8 = 0 THEN
      IF loc.bitOff MOD 8 # 0 THEN RETURN NIL END;
      at := loc.base;
      IF loc.idx # NIL THEN EVAL ByteStride (loc, at) END;
      RETURN BuildPtrByteOff (curBlock, "", at, loc.bitOff DIV 8);
    END;
    pos := BitPosition (loc);
    EmitShapeCheck (MSIR.BuildIAnd (b, "", pos, MSIR.ConstInt (intT, 7)),
                    MSIR.ConstInt (intT, 0), errCode);
    b := curBlock;
    RETURN MSIR.BuildPtrAddDyn (b, "", loc.base,
             MSIR.BuildILShr (b, "", pos, MSIR.ConstInt (intT, 3)));
  END BitLocAddr;

PROCEDURE InsertBitLoc (READONLY loc: MSIRBitLoc.T;  rhs: MSIR.Value) =
  VAR at: MSIR.Value;
  BEGIN
    IF loc.readOnly THEN
      Abandon ("store into a bit field of a value with no address");
    ELSIF loc.idx = NIL THEN
      InsertBitField (loc.base, loc.bitOff, loc.width, rhs);
    ELSIF IsElementLoc (loc) THEN
      InsertBitFieldDyn (loc.base, loc.width, loc.containerBits, loc.idx, rhs);
    ELSIF ByteStride (loc, at) THEN
      InsertBitField (at, loc.bitOff, loc.width, rhs);
    ELSIF loc.width > 64 THEN
      InsertWide (loc.base, BitPosition (loc), 0, loc.width, rhs);
    ELSE
      InsertBitsAt (loc.base, BitPosition (loc), loc.width, rhs);
    END;
  END InsertBitLoc;

PROCEDURE GenLocation() =
  VAR f: TEXT;  l: INTEGER;
  BEGIN
    IF NOT InProc() THEN RETURN END;
    Scanner.Here(f, l);
    IF l > 0 THEN MSIR.SetCurrentSrcLine(l) END;
  END GenLocation;


(*------------------------------------------------- atomic operands *)

PROCEDURE AtomicWordType (elemT: MSIR.T;  arith: BOOLEAN): MSIR.T =
  BEGIN
    CASE MSIR.Kind (elemT) OF
    | MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot =>
        IF NOT arith THEN RETURN elemT END;
        RETURN MSIR.TI (Target.Address.size);
    ELSE
      IF MSIR.BitWidth (elemT) > 0 AND MSIR.BitWidth (elemT) < 8 THEN
        RETURN MSIR.TW (8);
      END;
      RETURN elemT;
    END;
  END AtomicWordType;

PROCEDURE AtomicWord (b: MSIR.Block;  v: MSIR.Value;  wordT: MSIR.T): MSIR.Value =
  VAR vt := MSIR.ValueType (v);
  BEGIN
    IF MSIR.Equal (vt, wordT) THEN RETURN v END;
    IF IsAddressKind (vt) AND IsAddressKind (wordT) THEN
      RETURN MSIR.RetypeValue (v, wordT);  (* NIL, or a reference *)
    ELSIF IsAddressKind (vt) OR IsAddressKind (wordT) THEN
      RETURN MSIR.BuildConvert (b, "", v, wordT);
    ELSIF MSIR.BitWidth (vt) > MSIR.BitWidth (wordT) THEN
      RETURN MSIR.BuildINarrow (b, "", v, wordT);
    ELSE
      RETURN MSIR.BuildZExt (b, "", v, wordT);
    END;
  END AtomicWord;

PROCEDURE AtomicUnword (b: MSIR.Block;  old: MSIR.Value;  repT: Type.T): MSIR.Value =
  VAR elemT := MSIRType.TranslateResult (repT);
  BEGIN
    IF IsAddressKind (elemT) THEN
      IF MSIR.Equal (MSIR.ValueType (old), elemT) THEN RETURN old END;
      IF IsAddressKind (MSIR.ValueType (old)) THEN
        RETURN MSIR.RetypeValue (old, elemT);
      END;
      RETURN MSIR.BuildConvert (b, "", old, elemT);
    END;
    RETURN CoerceToMSIR (b, old, MSIRType.ComputeType (repT));
  END AtomicUnword;

PROCEDURE IsAddressKind (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIR.Kind (t) IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot };
  END IsAddressKind;

BEGIN
END MSIRBuilder.
