(* MSIRBuilder; the interface has the overview.  Sections, in order:
   state and context save/restore; CaptureParams and BeginProc; variable
   access (Load, LoadBlock, LoadTracedRef, LoadAddr); local bindings; procedure lifecycle and the block cursor (EndProc,
   Abandon, CurrentBlock, helper procedures); EH scopes, goto and return;
   calls (nested, closures, direct, indirect, CheckCallee); the runtime-op
   emitters (D32-D36) and ASSERT; method calls; exception descriptors;
   type links and revelations; the procedure registry (ImportProc);
   BeginModule; libc stubs, block copies and the GC block maps; value and
   type utilities; global bindings and import chains; module init; bit
   fields. *)

MODULE MSIRBuilder;

IMPORT MSIR, MSIRType, MSIREmit, MSIRBitLoc, MSIRWhole;
IMPORT Fmt, Target, Text, Word;
IMPORT Error;
IMPORT RunTyme, M3RT;
IMPORT Scanner;
IMPORT Host, M3CG;

CONST InitTrail    = 64;   (* initial trail size; it grows (B55) *)
(* Initial sizes of the module-wide maps, which grow on demand: a module has
   no procedure to abandon, so an entry must never be dropped. *)
CONST InitProcMap   = 256;
CONST InitShimMap   = 64;
CONST InitNestDepth = 16;  (* nested procedures' contexts, to begin with *)

(* A variable's local binding, in one procedure context: a formal's Param
   SSA value (storageType = NIL), or an address (an alloca, a capture's
   pointer, a WITH designator's) with the type it holds. *)
TYPE Local = RECORD
  val:         MSIR.Value := NIL;
  storageType: MSIR.T := NIL;  (* MType: narrow memory type; NIL => by-value formal *)
  wideType:    MSIR.T := NIL;  (* ZType: computation type; = TI64 for narrow ordinals *)
  signedWiden: BOOLEAN := FALSE;  (* TRUE → SExt on widen; FALSE → ZExt (lo >= 0 or BOOLEAN) *)
  (* Bit-field VIEW binding: a WITH alias over a designator with no byte
     address (`WITH s = rec.bitfield`, `WITH e = packed[i]`).  bfLoc holds
     its location, the base captured once at WITH entry; reads go through
     ExtractBitLoc and writes through InsertBitLoc, matching the C backend's
     by-reference alias. *)
  isBitField:  BOOLEAN := FALSE;
  bfLoc:       MSIRBitLoc.T;
  (* WITH designator alias over a HEAP lvalue: the containing heap object,
     the designator's container at bind time (Expr.HeapLValue).  Returned
     by Container so a store THROUGH the alias carries the
     generational/incremental write barrier — Table.mg Put's
     `WITH first = tbl.buckets[h] DO ... first := NEW(...)` emitted gc.store
     with no container, the young EntryList was missed by the minor GC, and
     the stage-2 driver crashed on stale TextIntTbl keys. *)
  container:   MSIR.Value := NIL;
END;

(* A variable's binding, as master's CG.Var: Variable.T's cg_var, made once
   per unit (NewVar) and dropped by Variable.Reset.  Its local binding is
   the one made in procedure context ctx, and counts only while that is
   the current context; a nested procedure's binding of a variable (its
   capture) saves the enclosing one on the trail, which the end of the
   nested procedure's context restores.  Its global binding is the unit's
   (BindGlobal, BindGlobalStruct, BindImport). *)
REVEAL Var = BRANDED "MSIRBuilder.Var" REF RECORD
  unit:        INTEGER;  (* the unit that made it (Unit) *)
  name:        TEXT;     (* the variable's, for an abandon *)
  local:       Local;
  ctx:         INTEGER := 0;  (* the context of local; 0: none *)
  global:      BOOLEAN := FALSE;
  g:           MSIR.Global;
  needsLoad:   BOOLEAN := FALSE;  (* TRUE for large indirect globals: struct holds ptr-to-data *)
  dataType:    MSIR.T  := NIL;   (* actual element type for indirect globals; used for typed ptr *)
  importBind:  TEXT    := NIL;   (* non-NIL for import chain entries: owning module binder name *)
  varByteOff:  INTEGER := 0;     (* byte offset of variable in imported module's interface struct *)
  varMSIRType: MSIR.T  := NIL;  (* stored element type for import chain entries *)
  (* a bit-field WITH alias that nested procedures capture through a view
     (B50): its static parts *)
  capturedBF:  BOOLEAN := FALSE;
  capturedLoc: MSIRBitLoc.T;
END;

(* A local binding replaced in the current context, for its restoration
   at the context's end; the entries from trailBase are the current
   context's bindings. *)
TYPE TrailEntry = RECORD var: Var;  local: Local;  ctx: INTEGER END;

(* Saved state for one level of proc context (for nested proc compilation). *)
TYPE ProcContext = RECORD
  proc:          MSIR.Proc;
  block:         MSIR.Block;
  abandoned:     BOOLEAN;
  blockSeq:      INTEGER;
  trailN:        INTEGER;      (* the outer proc's trail, *)
  trailBase:     INTEGER;
  ctx:           INTEGER;      (* and its context, handed back on pop *)
  scope:         MSIR.Scope;   (* curScope *)
END;

VAR
  curProc:          MSIR.Proc  := NIL;
  curBlock:         MSIR.Block := NIL;
  abandoned:        BOOLEAN    := FALSE;
  blockSeq:         INTEGER    := 0;

  (* Saved contexts for nested proc compilation. *)
  procContextStack := NEW (REF ARRAY OF ProcContext, InitNestDepth);
  procContextDepth: INTEGER := 0;

  (* The local bindings replaced, in order (TrailEntry); grows with
     GrowTrail.  The current context, which a binding counts in, is curCtx,
     ctxSeq's latest or a saved one. *)
  trail     := NEW (REF ARRAY OF TrailEntry, InitTrail);
  trailN    := 0;
  trailBase := 0;
  curCtx    := 0;
  ctxSeq    := 0;


  (* The EH scope new blocks go in (D26); NIL: the proc's root. *)
  curScope: MSIR.Scope := NIL;

  (* The unit's procedures, definitions and stubs (ImportProc), in the
     order they were made, for BeginProc's name scans; not shims or helper
     procedures. *)
  procs:  REF ARRAY OF MSIR.Proc := NEW (REF ARRAY OF MSIR.Proc, InitProcMap);
  procsN: INTEGER := 0;
  unit:   INTEGER := 0;  (* the number of the unit, BeginModule's count *)


TYPE ShimEntry = RECORD key: MSIR.Proc; val: MSIR.Proc END;
VAR
  shimMap:  REF ARRAY OF ShimEntry := NEW (REF ARRAY OF ShimEntry, InitShimMap);
  shimMapN: INTEGER := 0;

VAR
  constArraySeq:  INTEGER := 0;

  memcpyProc: MSIR.Proc := NIL;  (* lazy C memcpy stub *)
  (* the value of the last call with a hidden result, and the temporary it
     was loaded from (CallResultAddr) *)
  lastResultLoad, lastResultTemp: MSIR.Value := NIL;
  memmoveProc: MSIR.Proc := NIL; (* lazy C memmove stub *)
  memcmpProc: MSIR.Proc := NIL;  (* lazy C memcmp stub *)
  copyEltsProc: MSIR.Proc := NIL;  (* lazy RTMisc.CopyElements stub *)
  zeroEltsProc: MSIR.Proc := NIL;  (* lazy RTMisc.CopyElements stub *)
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
      curScope         := ctx.scope;
      RestoreContext (ctx);
    END;
  END PopBeginContext;

(* The current context's bindings, saved in ctx when a nested procedure's
   context is pushed. *)
PROCEDURE SaveContext (VAR ctx: ProcContext) =
  BEGIN
    ctx.trailN    := trailN;
    ctx.trailBase := trailBase;
    ctx.ctx       := curCtx;
  END SaveContext;

(* Back to the context saved in ctx: the bindings the nested procedure's
   context replaced are restored. *)
PROCEDURE RestoreContext (READONLY ctx: ProcContext) =
  BEGIN
    Unwind (ctx.trailN);
    trailBase := ctx.trailBase;
    curCtx    := ctx.ctx;
  END RestoreContext;

(* A fresh context, with no local bindings: pushed, if the outer one was
   saved (SaveContext); else in place of the current one, whose bindings
   go. *)
PROCEDURE NewContext (pushed: BOOLEAN) =
  BEGIN
    IF NOT pushed THEN Unwind (trailBase) END;
    trailBase := trailN;
    INC (ctxSeq);
    curCtx := ctxSeq;
  END NewContext;

PROCEDURE Unwind (n: INTEGER) =
  BEGIN
    WHILE trailN > n DO
      DEC (trailN);
      WITH e = trail[trailN] DO
        e.var.local := e.local;
        e.var.ctx   := e.ctx;
        e.var := NIL;
      END;
    END;
  END Unwind;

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

(* The lambda-lifted capture parameters of a nested procedure with the
   captures caps, in order: a read-only scalar capture by value, at its
   ZType (its value); any other by a pointer to its storage; a bit-field
   WITH alias by the address of its view slot. *)
PROCEDURE CaptureParams(caps: REF ARRAY OF Capture): REF ARRAY OF MSIR.Param =
  VAR nCaptures := 0;
      r: REF ARRAY OF MSIR.Param;
  BEGIN
    IF caps # NIL THEN nCaptures := NUMBER(caps^) END;
    r := NEW(REF ARRAY OF MSIR.Param, nCaptures);
    (* Lambda-lifted capture params.
       Read-only scalar captures pass by value (Integer, Float, Ptr).
       Written or aggregate captures pass a typed ptr so callers can do
       typed GEP/subscript without needing a fallback retype heuristic. *)
    FOR i := 0 TO nCaptures - 1 DO
      WITH c = caps[i] DO
        (* "c.x": the captured variable's name, for debuggers (MSIRToLLVM,
           MSIRToM3CG show it as x); unique among the captures *)
        r[i].name := c.name;
        FOR j := 0 TO i - 1 DO
          IF Text.Equal(r[j].name, r[i].name) THEN
            r[i].name := r[i].name & "_" & Fmt.Int(i);  EXIT;
          END;
        END;
        r[i].mode := MSIR.ParamMode.ByValue;
        IF CapturedBitField(c.var) THEN
          (* a bit-field WITH alias: the address of its view slot (B50) *)
          r[i].type := MSIR.TPtr(MSIR.TVoid());
        ELSIF c.value # NIL THEN
          (* By-value scalar capture: use ZType (computation width), not MType.
             The value passed in is always ZType (Variable.Load widens; the
             outer var's own slot is ZType), so the param, the closure-env
             spill slot, and the shim's reload must all be ZType to match
             (p048). *)
          r[i].type := c.value;  (* by value *)
        ELSIF c.storage # NIL THEN
          r[i].type := MSIR.TPtr(c.storage); (* typed ptr to storage *)
        ELSE
          r[i].type := MSIR.TPtr(MSIR.TVoid()); (* unknown type *)
        END;
      END;
    END;
    RETURN r;
  END CaptureParams;

(* A capture passed by address is the captured variable, to a debugger as
   to the code: its parameter p is described as a VAR formal is
   (Capture.dbg). *)
PROCEDURE CaptureHasDbg(READONLY c: Capture;  READONLY p: MSIR.Param): BOOLEAN =
  BEGIN
    RETURN MSIR.Kind(p.type) = MSIR.TypeKind.Ptr
           AND MSIR.Kind(MSIR.EltType(p.type)) # MSIR.TypeKind.Void
           AND NOT CapturedBitField(c.var);
  END CaptureHasDbg;


PROCEDURE BeginProc(name: TEXT;
                    resultT: MSIR.T;
                    resultDbg: MSIR.DbgT;
                    capParams: REF ARRAY OF MSIR.Param;
                    READONLY formals: ARRAY OF MSIR.Param;
                    isExternal: BOOLEAN;
                    caps: REF ARRAY OF Capture := NIL): BOOLEAN =
  VAR
    nFormals:      INTEGER := NUMBER(formals);
    nCaptures:     INTEGER := 0;
    pBase:         INTEGER;  (* param index of the first formal *)
    nRes:          INTEGER;  (* 1 if there is a hidden Result parameter *)
    reuseProc:     MSIR.Proc;
    pushed         := FALSE;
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
        ctx.scope      := curScope;
        SaveContext (ctx);   (* the inner proc gets its own *)
      END;
      INC(procContextDepth);
      pushed := TRUE;
      (* The caller (Procedure.GenBody) now passes the canonical
         Value.GlobalName — already fully qualified (module + enclosing procs +
         a scope number for shadowed siblings), matching the call site's
         Procedure.CGName name.  So no parent-prefix reconstruction here; doing
         it would double-qualify and (for shadowed procs) still diverge from the
         call site. *)
    END;
    abandoned      := FALSE;
    NewContext (pushed);
    curScope       := NIL;
    blockSeq       := 0;

    (* A large result goes through the hidden Result parameter, first:
       the parameters are [result, captures…, formals…], and the procedure
       returns void (MSIR.ParamMode). *)
    nRes := ORD(MSIRType.ResultByRef(resultT));

    IF caps = NIL THEN nCaptures := 0
    ELSE nCaptures := NUMBER(caps^)
    END;
    pBase := nRes + nCaptures;

    VAR params := NEW(REF ARRAY OF MSIR.Param, pBase + nFormals);
    BEGIN
      IF nRes = 1 THEN
        params[0] := ResultParam(resultT);
        resultT := MSIR.TVoid();
      END;
      (* Lambda-lifted capture params (CaptureParams). *)
      FOR i := 0 TO nCaptures - 1 DO params[nRes + i] := capParams[i] END;
      (* Regular explicit formals, shifted past capture params. *)
      FOR i := 0 TO nFormals - 1 DO params[i + pBase] := formals[i] END;

      (* If Procedure.CGName already built a bodyless stub with this name
         (because the proc was called before its body was compiled), reuse
         that stub as curProc so the definition and the call-site reference
         the same MSIR.Proc object and end up at the same LLVM symbol.
         Only fall through to the uniqueness rename when no bodyless stub
         exists — that path handles genuinely duplicate proc names (e.g.
         sequential BEGIN...END blocks that happen to share a generated name). *)
      reuseProc := NIL;
      FOR i := 0 TO procsN - 1 DO
        VAR pn := MSIR.ProcName(procs[i]); BEGIN
          IF pn # NIL AND Text.Equal(pn, name)
             AND MSIR.ProcBlockCount(procs[i]) = 0 THEN
            reuseProc := procs[i];
            EXIT;
          END;
        END;
      END;
      IF reuseProc # NIL THEN
        curProc := reuseProc;
        (* The stub was built by Procedure.CGName from the source formals only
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
              FOR i := 0 TO procsN - 1 DO
                VAR pn := MSIR.ProcName(procs[i]); BEGIN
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
        NoteProc(curProc);
      END;
      (* The hidden result parameter's record, for a debugger. *)
      IF nRes = 1 THEN
        MSIR.ProcSetResultDbg(curProc, resultDbg);
      END;
      (* A capture passed by address is the captured variable, to a
         debugger as to the code: describe it as a VAR formal is. *)
      FOR i := 0 TO nCaptures - 1 DO
        IF caps[i].value # NIL THEN
          MSIR.SetParamDbgValue(curProc, nRes + i, caps[i].dbg);
        ELSIF CaptureHasDbg(caps[i], params[nRes + i]) THEN
          MSIR.SetParamDbgType(curProc, nRes + i, caps[i].dbg);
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

      (* For nested procs: bind capture params in the inner proc's context.
         Read-only scalar captures: param holds the value directly (elemType=NIL).
         Written or aggregate captures: param holds a ptr; loads go through it.
         Use nCaptures > 0 (not isNested) because GenBody may call BeginProc
         at procContextDepth=0 — after the outer proc's EndProc — even for
         genuinely nested procs that have capture params. *)
      IF nCaptures > 0 THEN
        FOR i := 0 TO nCaptures - 1 DO
          VAR v  := caps[i].var;
              mt := caps[i].storage;
              l  : Local;
          BEGIN
            IF CapturedBitField(v) THEN
              BindCapturedBitField(v, MSIR.ProcParam(curProc, nRes + i),
                                   v.capturedLoc);
            ELSIF mt # NIL THEN
              l.val := MSIR.ProcParam(curProc, nRes + i);
              IF NOT caps[i].written AND IsScalarType(mt) THEN
                l.storageType := NIL;  (* by-value: return param directly *)
                l.wideType    := NIL;
              ELSE
                l.storageType := mt;   (* ptr: load through it *)
                l.wideType    := mt;
              END;
              BindLocal(v, l);
            END;
          END;
        END;
      END;
    END;
    RETURN TRUE;
  END BeginProc;

(* v's value at its computation type zt (ZType), as Variable.Load widens
   it: a by-value scalar capture's (Capture.value). *)
PROCEDURE LoadWide(v: Var;  zt: MSIR.T): MSIR.Value =
  VAR res := Load(v);
  BEGIN
    IF res = NIL THEN RETURN res END;
    IF zt # NIL AND MSIR.BitWidth(zt) > 0
       AND MSIR.BitWidth(MSIR.ValueType(res)) > 0
       AND NOT MSIR.Equal(zt, MSIR.ValueType(res)) THEN
      res := CoerceToMSIR(CurrentBlock(), res, zt);
    END;
    RETURN res;
  END LoadWide;

PROCEDURE Load(v: Var): MSIR.Value =
  VAR gv: MSIR.Value;  gt: MSIR.T;
  BEGIN
    IF v = NIL THEN RETURN NIL END;
    CheckUnit(v);
    IF v.ctx = curCtx THEN
      WITH l = v.local DO
        IF l.isBitField THEN
          (* A bit-field WITH alias: Variable.Load extracts it from its
             location (BitLoc), as it reads (ExtractBitLoc). *)
          Abandon("a bit-field alias read without its location");
          RETURN NIL;
        ELSIF l.storageType = NIL THEN
          RETURN l.val;   (* by-value formal: return param directly *)
        ELSE
          (* Local alloca: load as storageType (MType), widen to wideType (ZType).
             A traced reference is loaded plainly: the read barrier on a
             global or indirect variable (D30) is the expression's, which
             loads it through LoadAddr and LoadTracedRef, as master's
             Prep does (NamedExpr, QualifyExpr). *)
          VAR slotT := MSIR.ValueType(l.val);
          BEGIN
            IF MSIR.Kind(slotT) = MSIR.TypeKind.GcSlot THEN
              RETURN LoadTracedRef(l.val,
                                   MSIR.TGcRef(MSIR.EltType(slotT)),
                                   FALSE);
            ELSIF MSIR.Kind(l.storageType) = MSIR.TypeKind.GcRef THEN
              RETURN LoadTracedRef(l.val, l.storageType,
                                   FALSE);
            END;
          END;
          (* A WITH alias of a packed element (WITH d = a[i], a: ARRAY OF
             BITS 8 FOR BOOLEAN): the address's element type is the storage
             (i8), narrower or wider than the alias type's (i1).  Load at
             the storage width and fit to the alias's value type (B47). *)
          VAR pt := MSIR.ValueType(l.val);
              st := l.storageType;
              et: MSIR.T := NIL;
          BEGIN
            IF MSIR.Kind(pt) = MSIR.TypeKind.Ptr THEN et := MSIR.EltType(pt) END;
            IF et # NIL AND st # NIL
               AND MSIR.Kind(et) >= MSIR.TypeKind.I1
               AND MSIR.Kind(et) <= MSIR.TypeKind.W64
               AND MSIR.Kind(st) >= MSIR.TypeKind.I1
               AND MSIR.Kind(st) <= MSIR.TypeKind.W64
               AND MSIR.BitWidth(et) # MSIR.BitWidth(st) THEN
              VAR raw := MSIR.BuildLoad(CurrentBlock(), "", et, l.val);
                  tgt := l.wideType;
              BEGIN
                IF tgt = NIL THEN tgt := st END;
                RETURN CoerceToMSIR(CurrentBlock(), raw, tgt);
              END;
            END;
          END;
          VAR loaded := MSIR.BuildLoad(CurrentBlock(), "", l.storageType, l.val);
          BEGIN
            IF NOT MSIR.Equal(l.storageType, l.wideType) THEN
              IF l.signedWiden
                THEN RETURN MSIR.BuildSExt(CurrentBlock(), "", loaded, l.wideType)
                ELSE RETURN MSIR.BuildZExt(CurrentBlock(), "", loaded, l.wideType)
              END;
            END;
            RETURN loaded;
          END;
        END;
      END;
    ELSIF v.global THEN
      BEGIN
        IF v.importBind # NIL THEN
          (* Import chain: load the import ptr, GEP to the var, load the value. *)
          VAR addr := ImportChainAddr(v.importBind, v.varByteOff);
          VAR mt   := v.varMSIRType;
          BEGIN
            IF addr = NIL THEN RETURN NIL END;
            IF v.needsLoad THEN
              (* Large indirect imported global: the slot holds a ptr to the
                 storage; load the ptr, then load the value through it. *)
              VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
              BEGIN
                IF v.dataType # NIL THEN
                  VAR typedPtr := MSIR.RetypeValue(dataPtr,
                                    MSIR.TPtr(v.dataType));
                  BEGIN
                    RETURN MSIR.BuildLoad(CurrentBlock(), "", v.dataType, typedPtr);
                  END;
                END;
                RETURN dataPtr;
              END;
            END;
            IF mt = NIL THEN RETURN NIL END;
            (* Traced ref imported global: the barrier is the expression's. *)
            IF MSIR.Kind(mt) = MSIR.TypeKind.GcRef THEN
              RETURN LoadTracedRef(addr, mt, FALSE);
            END;
            RETURN MSIR.BuildLoad(CurrentBlock(), "", mt, addr);
          END;
        END;
        gv := MSIR.GlobalValue(v.g);
        IF v.needsLoad THEN
          (* Large indirect global: struct field holds ptr-to-data.
             Load the ptr, then load the value through it. *)
          VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), gv);
          BEGIN
            IF v.dataType # NIL THEN
              VAR typedPtr := MSIR.RetypeValue(dataPtr,
                                MSIR.TPtr(v.dataType));
              BEGIN
                RETURN MSIR.BuildLoad(CurrentBlock(), "", v.dataType, typedPtr);
              END;
            END;
            gt := MSIR.GlobalType(v.g);
            RETURN MSIR.BuildLoad(CurrentBlock(), "", gt, dataPtr);
          END;
        ELSIF MSIR.Kind(MSIR.ValueType(gv)) = MSIR.TypeKind.GcSlot THEN
          RETURN LoadTracedRef(gv, MSIR.TGcRef(MSIR.EltType(MSIR.ValueType(gv))),
                               FALSE);
        ELSE
          gt := MSIR.GlobalType(v.g);
          (* Traced ref in the module's own globals: the barrier is the
             expression's. *)
          IF MSIR.Kind(gt) = MSIR.TypeKind.GcRef THEN
            RETURN LoadTracedRef(gv, gt, FALSE);
          END;
          RETURN MSIR.BuildLoad(CurrentBlock(), "", gt, gv);
        END;
      END;
    END;
    RETURN NIL;
  END Load;

PROCEDURE LoadBlock(addr: MSIR.Value;  ty: MSIR.T;  map: MSIR.GcMapBytes;
                    bytes: INTEGER): MSIR.Value =
  VAR tmp: MSIR.Value;
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN NIL END;
    IF map # NIL THEN
      tmp := MSIR.BuildAlloca(CurrentBlock(), "", ty);
      (* it holds references *)
      EmitMemcpy(tmp, addr, bytes,
                 MAX(1, MIN(MSIR.TypeAlign(ty), Target.Word.size) DIV Target.Byte));
      EmitLoadBlock(tmp, map);
      RETURN MSIR.BuildLoad(CurrentBlock(), "", ty, tmp);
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

PROCEDURE LoadAddr(v: Var): MSIR.Value =
  BEGIN
    IF v = NIL THEN RETURN NIL END;
    CheckUnit(v);
    IF v.ctx = curCtx THEN
      WITH l = v.local DO
        IF l.isBitField THEN
          (* Bit-field WITH alias has no plain lvalue; writes go through
             BitLoc (Variable.BitLoc) and InsertBitLoc. *)
          RETURN NIL;
        END;
        IF l.storageType = NIL THEN
          Abandon("cannot store to by-value formal in MSIR v0: "
                  & v.name);
          RETURN NIL;
        END;
        RETURN l.val;   (* alloca ptr (typed as ptr(storageType)) *)
      END;
    ELSIF v.global THEN
      BEGIN
        IF v.importBind # NIL THEN
          (* Import chain: load the import ptr, GEP to the var's address.
             Retype to Ptr(varMSIRType) so subscript/field accesses get a
             typed pointer instead of ptr void. *)
          VAR addr := ImportChainAddr(v.importBind, v.varByteOff);
              mt   := v.varMSIRType;
          BEGIN
            IF addr = NIL THEN RETURN NIL END;
            IF v.needsLoad THEN
              (* Large indirect imported global: the import-chain slot holds a
                 POINTER to the separately-allocated storage; load through it. *)
              VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
              BEGIN
                IF v.dataType # NIL THEN
                  RETURN MSIR.RetypeValue(dataPtr, MSIR.TPtr(v.dataType));
                END;
                RETURN dataPtr;
              END;
            END;
            IF mt # NIL THEN RETURN MSIR.RetypeValue(addr, MSIR.TPtr(mt)) END;
            RETURN addr;
          END;
        END;
        VAR ref := MSIR.GlobalValue(v.g);
        BEGIN
          IF v.needsLoad THEN
            (* Large indirect global: the struct field holds a ptr-to-data.
               Load it to get the address of the actual variable storage.
               Retype to a typed pointer when we know the actual element type. *)
            VAR dataPtr := MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), ref);
            BEGIN
              IF v.dataType # NIL THEN
                RETURN MSIR.RetypeValue(dataPtr, MSIR.TPtr(v.dataType));
              END;
              RETURN dataPtr;
            END;
          END;
          RETURN ref;
        END;
      END;
    END;
    RETURN NIL;
  END LoadAddr;

PROCEDURE UniqueLocalName(rawName: TEXT): TEXT =
  (* Return rawName if no local binding of the current context resolves to the same LLVM SSA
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
      FOR i := trailBase TO trailN - 1 DO
        vn := MSIR.ValueName(trail[i].var.local.val);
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
   names (a WITH alias), which no binding holds; or a parameter of that name
   (a formal slot's is "a.slot", as a local a's slot is), whose binding may
   be its own slot.  An LLVM function's local names are one namespace. *)
PROCEDURE ProcHasSlot(name: TEXT): BOOLEAN =
  VAR b: MSIR.Block;  i: MSIR.Insn;  want := "%" & name;
  BEGIN
    IF curProc = NIL THEN RETURN FALSE END;
    FOR k := 0 TO MSIR.ProcParamCount(curProc) - 1 DO
      IF Text.Equal(MSIR.ValueName(MSIR.ProcParam(curProc, k)), name) THEN
        RETURN TRUE;
      END;
    END;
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

PROCEDURE BindAddr(v: Var; addr: MSIR.Value; elemType: MSIR.T;
                   container: MSIR.Value := NIL) =
  (* WITH designator: addr is already a pointer to the target; no alloca widening. *)
  VAR l: Local;
  BEGIN
    l.val         := addr;
    l.storageType := elemType;
    l.wideType    := elemType;  (* WITH aliases keep natural type *)
    l.container   := container;
    BindLocal(v, l);
  END BindAddr;

(* v's local binding in the current context is l.  A variable is bound
   once in a context (#72's probe found no second binding). *)
PROCEDURE BindLocal(v: Var;  READONLY l: Local) =
  BEGIN
    CheckUnit(v);
    <*ASSERT v.ctx # curCtx*>
    GrowTrail ();
    WITH e = trail[trailN] DO
      e.var   := v;
      e.local := v.local;
      e.ctx   := v.ctx;
    END;
    INC(trailN);
    v.local := l;
    v.ctx   := curCtx;
  END BindLocal;

(* v was made in this unit: a binding is dropped with its unit. *)
PROCEDURE CheckUnit(v: Var) =
  BEGIN
    <*ASSERT v.unit = unit*>
  END CheckUnit;

PROCEDURE NewVar(name: TEXT): Var =
  BEGIN
    RETURN NEW(Var, unit := unit, name := name);
  END NewVar;

(* Captured bit-field aliases (B50).  A WITH alias of a designator with no
   byte address is a bit location (base, bitOff, width, type, and for a
   packed array element idx and containerBits).  When a nested procedure
   captures it, the enclosing procedure stores the run-time parts, base and
   idx, in a two-word view slot and passes the slot's address as the
   capture; the nested procedure loads them and rebinds the alias with the
   static parts, which it finds here: it may be compiled when the enclosing
   procedure's context has already gone (see BeginProc): its handle keeps
   them (capturedBF, capturedLoc). *)
PROCEDURE CapturedBitField(v: Var): BOOLEAN =
  (* TRUE if v is a bit-field alias that nested procedures capture through
     a view; its capturedLoc has its static parts. *)
  BEGIN
    RETURN v # NIL AND v.capturedBF;
  END CapturedBitField;

PROCEDURE BitFieldView(v: Var): MSIR.Value =
  (* The view slot of v in the current procedure, if v is a captured
     bit-field alias here; NIL otherwise. *)
  BEGIN
    IF v # NIL AND v.ctx = curCtx THEN
      CheckUnit(v);
      IF v.local.isBitField THEN RETURN v.local.bfLoc.view END;
    END;
    RETURN NIL;
  END BitFieldView;

PROCEDURE BindBitField(v: Var;  READONLY loc: MSIRBitLoc.T;
                       captured := FALSE) =
  VAR l := loc;  lb: Local;
  BEGIN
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
        v.capturedBF  := TRUE;
        v.capturedLoc := l;
      END;
    END;
    lb.val        := l.base;
    lb.isBitField := TRUE;
    lb.bfLoc      := l;
    BindLocal(v, lb);
  END BindBitField;

PROCEDURE BindCapturedBitField(v: Var;  view: MSIR.Value;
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
    BindBitField(v, l);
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

PROCEDURE IsBitField(v: Var): BOOLEAN =
  BEGIN
    IF v # NIL AND v.ctx = curCtx THEN
      CheckUnit(v);
      RETURN v.local.isBitField;
    END;
    RETURN FALSE;
  END IsBitField;

PROCEDURE BitLoc(v: Var;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    IF v # NIL AND v.ctx = curCtx THEN
      CheckUnit(v);
      IF NOT v.local.isBitField THEN RETURN FALSE END;
      loc := v.local.bfLoc;
      RETURN TRUE;
    END;
    RETURN FALSE;
  END BitLoc;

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
      (* It stays the procedure's (Procedure.T's cg_proc), so callers in
         this module find the stub definition rather than creating a fresh
         external reference. *)
    END;
    (* Pop saved outer proc context if we're returning from a nested proc. *)
    IF procContextDepth > 0 THEN
      DEC(procContextDepth);
      WITH ctx = procContextStack[procContextDepth] DO
        curProc          := ctx.proc;
        curBlock         := ctx.block;
        abandoned        := ctx.abandoned;
        blockSeq         := ctx.blockSeq;
        curScope         := ctx.scope;
        RestoreContext (ctx);
      END;
    ELSE
      curProc          := NIL;
      curBlock         := NIL;
      abandoned        := FALSE;
      NewContext (pushed := FALSE);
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


PROCEDURE Container(v: Var): MSIR.Value =
  BEGIN
    IF v # NIL AND v.ctx = curCtx THEN
      CheckUnit(v);
      RETURN v.local.container;
    END;
    RETURN NIL;
  END Container;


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
      ctx.scope      := curScope;
      SaveContext (ctx);   (* the inner proc gets its own *)
    END;
    INC(procContextDepth);
    curProc   := p;
    curBlock  := entry;
    curScope  := NIL;
    abandoned := FALSE;
    NewContext (pushed := TRUE);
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
                         caps: REF ARRAY OF Capture;
                         READONLY args: ARRAY OF MSIR.Value): MSIR.Value =
  (* Build capture args from the outer proc's bindings, then call.
     Read-only scalar captures are passed by value; others by pointer. *)
  VAR
    nCaps   : INTEGER;
    allArgs : REF ARRAY OF MSIR.Value;
    v       : Var;
  BEGIN
    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;
    allArgs := NEW(REF ARRAY OF MSIR.Value, nCaps + NUMBER(args));
    FOR i := 0 TO nCaps - 1 DO
      v := caps[i].var;
      IF CapturedBitField(v) THEN
        allArgs[i] := BitFieldView(v);   (* the alias's view slot (B50) *)
      ELSIF caps[i].value # NIL THEN
        allArgs[i] := LoadWide(v, caps[i].value);   (* pass the current value *)
      ELSE
        allArgs[i] := LoadAddr(v);  (* pass the alloca address *)
      END;
      IF allArgs[i] = NIL THEN
        Abandon("capture var not bound in the outer procedure");
        RETURN NIL;
      END;
    END;
    FOR i := 0 TO NUMBER(args) - 1 DO allArgs[nCaps + i] := args[i] END;
    RETURN EmitCall(name, callee, allArgs^);
  END EmitNestedCall;

PROCEDURE GetOrCreateClosureShim(nested: MSIR.Proc;
                                   caps: REF ARRAY OF Capture;
                                   resultT: MSIR.T;
                                   READONLY formals: ARRAY OF MSIR.Param): MSIR.Proc =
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
    params  : REF ARRAY OF MSIR.Param;
    shimProc: MSIR.Proc;
    shimBlk : MSIR.Block;
    shimName: TEXT;
    envP    : MSIR.Value;
    capArgs : REF ARRAY OF MSIR.Value;
    allArgs : REF ARRAY OF MSIR.Value;
    pushed  := FALSE;
  BEGIN
    FOR i := 0 TO shimMapN - 1 DO
      IF shimMap[i].key = nested THEN RETURN shimMap[i].val END;
    END;

    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;
    nRes := ORD(MSIRType.ResultByRef(resultT));
    nFormals := NUMBER(formals);

    (* params: [result,] [ptr %__env, explicit_formals…] *)
    params := NEW(REF ARRAY OF MSIR.Param, nRes + 1 + nFormals);
    IF nRes = 1 THEN
      params[0] := ResultParam(resultT);
      resultT := MSIR.TVoid();
    END;
    params[nRes].name := "__env";
    params[nRes].type := ptrT;
    params[nRes].mode := MSIR.ParamMode.ByValue;
    FOR i := 0 TO nFormals - 1 DO params[nRes + 1 + i] := formals[i] END;

    shimName := MSIR.ProcName(nested) & "__shim";

    (* Save outer proc context. *)
    IF curProc # NIL THEN
      GrowContextStack ();
      WITH ctx = procContextStack[procContextDepth] DO
        ctx.proc       := curProc;
        ctx.block      := curBlock;
        ctx.abandoned  := abandoned;
        ctx.blockSeq   := blockSeq;
        ctx.scope      := curScope;
        SaveContext (ctx);   (* the inner proc gets its own *)
      END;
      INC(procContextDepth);
      pushed := TRUE;
    END;

    abandoned      := FALSE;
    NewContext (pushed);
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
      VAR slot : MSIR.Value;
          ptr  : MSIR.Value;
      BEGIN
        (* slot 0 is the frame variable's address (BuildClosureValue) *)
        slot := MSIR.BuildPtrAdd(CurrentBlock(), "", envP, (k + 1) * AP);
        ptr  := MSIR.BuildLoad(CurrentBlock(), "", ptrT, slot);
        IF CapturedBitField(caps[k].var) THEN
          capArgs[k] := ptr;   (* the alias's view slot (B50) *)
        ELSIF caps[k].value # NIL THEN
          (* Reload the by-value scalar capture at ZType to match the env slot
             and the nested proc's (now ZType) capture param (p048). *)
          capArgs[k] := MSIR.BuildLoad(CurrentBlock(), "", caps[k].value, ptr);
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
        curScope         := ctx.scope;
        RestoreContext (ctx);
      END;
    ELSE
      curProc  := NIL;
      curBlock := NIL;
    END;

    IF shimMapN >= NUMBER (shimMap^) THEN
      VAR n := NEW (REF ARRAY OF ShimEntry, 2 * shimMapN);
      BEGIN SUBARRAY (n^, 0, shimMapN) := shimMap^;  shimMap := n END;
    END;
    shimMap[shimMapN].key := nested;
    shimMap[shimMapN].val := shimProc;
    INC(shimMapN);
    RETURN shimProc;
  END GetOrCreateClosureShim;

PROCEDURE BuildClosureValue(msirProc: MSIR.Proc;
                            resultT: MSIR.T;
                            READONLY formals: ARRAY OF MSIR.Param;
                            caps: REF ARRAY OF Capture;
                            frame: Var): MSIR.Value =
  VAR
    ptrT     := MSIR.TPtr(MSIR.TVoid());
    intT     := MSIR.TI(Target.Integer.size);
    IP       := Target.Integer.bytes;
    AP       := Target.Address.bytes;
    clSize   := M3RT.CL_SIZE DIV Target.Byte;
    b        : MSIR.Block;
    nCaps    : INTEGER;
    shim     : MSIR.Proc;
    envAlloca: MSIR.Value;
    clAlloca : MSIR.Value;
    markerV  : MSIR.Value;
  BEGIN
    IF NOT InProc() OR msirProc = NIL THEN RETURN NIL END;
    IF caps = NIL THEN nCaps := 0 ELSE nCaps := NUMBER(caps^) END;

    shim := GetOrCreateClosureShim(msirProc, caps, resultT, formals);
    IF shim = NIL THEN
      Abandon("BuildClosureValue: shim creation failed");
      RETURN NIL;
    END;
    IF abandoned THEN RETURN NIL END;

    b := CurrentBlock();

    (* The environment: the address of the frame variable of the scope the
       procedure is declared in (frame, its frameVar), which stands for the
       activation the closure is of, then a slot for each capture.  Two
       closures of one procedure are equal if they are of one activation
       (EqualExpr reads slot 0); the capture slots say nothing of that, a
       scalar captured by value being in a temporary of its own at each
       place a closure is built. *)
    envAlloca := MSIR.BuildAlloca(b, "", TFixedArrayI(nCaps + 1, ptrT));
    VAR tok: MSIR.Value := NIL;
    BEGIN
      IF frame # NIL THEN
        tok := LoadAddr(frame);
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
            capAddr : MSIR.Value;
        BEGIN
          IF CapturedBitField(capVar) THEN
            capAddr := BitFieldView(capVar);   (* the alias's view slot (B50) *)
            IF capAddr = NIL THEN
              Abandon("BuildClosureValue: bit-field alias has no view");
              RETURN NIL;
            END;
          ELSIF caps[k].value # NIL THEN
            (* Scalar read-only capture: no alloca exists for it (it was passed
               by value).  Spill the current value to a fresh stack slot so the
               closure env can hold a stable pointer.  The shim will reload the
               value through this pointer when invoking the nested proc. *)
            VAR tmp := MSIR.BuildAlloca(b, "", caps[k].value);
                val := LoadWide(capVar, caps[k].value);   (* ZType; slot must match (p048) *)
            BEGIN
              IF val = NIL THEN
                Abandon("BuildClosureValue: scalar cap var not found");
                RETURN NIL;
              END;
              MSIR.BuildStore(b, val, tmp);
              capAddr := tmp;
            END;
          ELSE
            capAddr := LoadAddr(capVar);
            IF capAddr = NIL THEN
              Abandon("BuildClosureValue: cap var not bound in the outer procedure");
              RETURN NIL;
            END;
          END;
          MSIR.BuildStore(b, capAddr,
                          MSIR.BuildPtrAdd(b, "", envAlloca, (k + 1) * AP));
        END;
      END;
    END;

    (* Allocate the closure record as words, [n x iIP], so that it is
       aligned to INTEGER's alignment: a tag or the marker test depends on
       it (O18).  As bytes it was aligned to 1. *)
    <* ASSERT clSize MOD IP = 0 *>
    clAlloca := MSIR.BuildAlloca(b, "", TFixedArrayI(clSize DIV IP, intT));

    (* Store CL_marker = -1. Use BuildPtrAdd(…) to get a TPtr(TVoid())
       destination so the verifier's type-match check is skipped. *)
    markerV := MSIR.ConstInt(intT, M3RT.CL_marker_value);
    MSIR.BuildStore(b, markerV, MSIR.BuildPtrAdd(b, "", clAlloca,
                                  M3RT.CL_marker DIV Target.Byte));

    (* Store CL_proc = shim. *)
    MSIR.BuildStore(b, MSIR.ConstProcRef(shim),
                    MSIR.BuildPtrAdd(b, "", clAlloca,
                                     M3RT.CL_proc DIV Target.Byte));

    (* Store CL_frame = envAlloca. *)
    MSIR.BuildStore(b, envAlloca,
                    MSIR.BuildPtrAdd(b, "", clAlloca,
                                     M3RT.CL_frame DIV Target.Byte));

    RETURN ClosureValue(b, clAlloca);
  END BuildClosureValue;

(*----------------------------------------- closure encoding (O18) *)

(* A closure is a record, M3RT's CL_* layout (marker word, procedure,
   frame), and a procedure value that is one is that record's address
   encoded as Target.Closure_encoding says: plus 1 (LowBit), with its top
   bit set (TopBit), or as it is (Marker).  These are the only places that
   make or take one apart; ClosureValue's inverse is ClosureRecord, and
   BranchIfClosure tells one from a plain procedure. *)

PROCEDURE TopBit(b: MSIR.Block;  intT: MSIR.T): MSIR.Value =
  (* INTEGER with only its top bit set, made by a shift so that no
     constant wider than the host's INTEGER is needed *)
  BEGIN
    RETURN MSIR.BuildIShl(b, "", MSIR.ConstInt(intT, 1),
                          MSIR.ConstInt(intT, Target.Integer.size - 1));
  END TopBit;

PROCEDURE ClosureValue(b: MSIR.Block;  rec: MSIR.Value): MSIR.Value =
  (* the procedure value of the closure record at rec *)
  VAR ptrT := MSIR.TPtr(MSIR.TVoid());
      intT := MSIR.TI(Target.Integer.size);
  BEGIN
    CASE Target.Closure_encoding OF
    | Target.ClosureEncoding.Marker =>
        RETURN rec;
    | Target.ClosureEncoding.LowBit =>
        (* within the record, so it keeps the record's provenance *)
        RETURN MSIR.BuildPtrAdd(b, "", rec, 1);
    | Target.ClosureEncoding.TopBit =>
        RETURN MSIR.BuildConvert(b, "",
                 MSIR.BuildIOr(b, "", MSIR.BuildConvert(b, "", rec, intT),
                               TopBit(b, intT)),
                 ptrT);
    END;
  END ClosureValue;

PROCEDURE ClosureRecord(b: MSIR.Block;  fn: MSIR.Value): MSIR.Value =
  (* the address of the closure record of fn, a procedure value known to
     be a closure (BranchIfClosure) *)
  VAR ptrT := MSIR.TPtr(MSIR.TVoid());
      intT := MSIR.TI(Target.Integer.size);
  BEGIN
    CASE Target.Closure_encoding OF
    | Target.ClosureEncoding.Marker =>
        RETURN fn;
    | Target.ClosureEncoding.LowBit =>
        RETURN MSIR.BuildPtrAdd(b, "", fn, -1);
    | Target.ClosureEncoding.TopBit =>
        (* the top bit is set: clear it *)
        RETURN MSIR.BuildConvert(b, "",
                 MSIR.BuildIXor(b, "", MSIR.BuildConvert(b, "", fn, intT),
                                TopBit(b, intT)),
                 ptrT);
    END;
  END ClosureRecord;

PROCEDURE BranchIfClosure(fn: MSIR.Value;  closure, other: MSIR.Block) =
  (* End the current block with a branch to closure if the procedure
     value fn is a closure, else to other.  NIL is no closure.  With a tag
     the test is on fn as an integer: no memory is read, and nothing in it
     is undefined in C.  With the marker it is master's CG.If_closure: a
     value that is not aligned to INTEGER's alignment, or is NIL, is a
     plain procedure; otherwise its first word is read and compared with
     the marker. *)
  VAR intT  := MSIR.TI(Target.Integer.size);
      none  := ARRAY [0 .. -1] OF MSIR.Value {};
      b     := CurrentBlock();
      bits, isClosure: MSIR.Value;
      aligned, notNil: MSIR.Block;
  BEGIN
    IF NOT MSIR.Equal(MSIR.ValueType(fn), MSIR.TPtr(MSIR.TVoid())) THEN
      fn := MSIR.RetypeValue(fn, MSIR.TPtr(MSIR.TVoid()));
    END;
    bits := MSIR.BuildConvert(b, "", fn, intT);
    CASE Target.Closure_encoding OF
    | Target.ClosureEncoding.LowBit =>
        isClosure := MSIR.BuildICmp(b, "", MSIR.CmpPred.Ne,
                       MSIR.BuildIAnd(b, "", bits, MSIR.ConstInt(intT, 1)),
                       MSIR.ConstInt(intT, 0));
    | Target.ClosureEncoding.TopBit =>
        isClosure := MSIR.BuildICmp(b, "", MSIR.CmpPred.Slt, bits,
                                    MSIR.ConstInt(intT, 0));
    | Target.ClosureEncoding.Marker =>
        aligned := NewBlock("cl.aligned");
        notNil  := NewBlock("cl.notnil");
        MSIR.BuildCondBr(b,
          MSIR.BuildICmp(b, "", MSIR.CmpPred.Ne,
            MSIR.BuildIAnd(b, "", bits,
              MSIR.ConstInt(intT, Target.Integer.align DIV Target.Byte - 1)),
            MSIR.ConstInt(intT, 0)),
          other, none, aligned, none);
        SetCurrentBlock(aligned);
        b := CurrentBlock();
        MSIR.BuildCondBr(b,
          MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq, fn,
                         MSIR.ConstNil(MSIR.ValueType(fn))),
          other, none, notNil, none);
        SetCurrentBlock(notNil);
        b := CurrentBlock();
        isClosure := MSIR.BuildICmp(b, "", MSIR.CmpPred.Eq,
                       MSIR.BuildLoad(b, "", intT,
                         MSIR.BuildPtrAdd(b, "", fn,
                                          M3RT.CL_marker DIV Target.Byte)),
                       MSIR.ConstInt(intT, M3RT.CL_marker_value));
    END;
    MSIR.BuildCondBr(b, isClosure, closure, none, other, none);
  END BranchIfClosure;

PROCEDURE ProcIdentity(v: MSIR.Value;  VAR code, frame: MSIR.Value) =
  VAR
    ptrT  := MSIR.TPtr(MSIR.TVoid());
    none  := ARRAY [0 .. -1] OF MSIR.Value {};
    b     : MSIR.Block;
    codeSlot, frameSlot, frameAt, shim, env, rec: MSIR.Value;
    cl, join: MSIR.Block;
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
    cl   := NewBlock("pid.closure");
    join := NewBlock("pid.join");
    (* as a call tells (EmitClosureCall); NIL is no closure *)
    BranchIfClosure(v, cl, join);
    SetCurrentBlock(cl);
    b := CurrentBlock();
    rec  := ClosureRecord(b, v);
    shim := MSIR.BuildLoad(b, "", ptrT,
              MSIR.BuildPtrAdd(b, "", rec, M3RT.CL_proc DIV Target.Byte));
    env  := MSIR.BuildLoad(b, "", ptrT,
              MSIR.BuildPtrAdd(b, "", rec, M3RT.CL_frame DIV Target.Byte));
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
         AND NOT (cabi AND MSIRType.CRecord(MSIR.ValueType(args[k]))) THEN
        ca.args[k] := Spill(args[k]);
      END;
    END;
    IF HasResultParam(callee) THEN
      ca.tmp := MSIR.BuildAlloca(CurrentBlock(), "", ca.rt);
    END;
    RETURN ca;
  END DirectArgs;

(* The arguments of an indirect call with result type rtype (the source's,
   NIL for none) and argument modes (MSIRType.ArgModes; NIL if unknown, when an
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
    IF rtype # NIL AND MSIRType.ResultByRef(rtype) THEN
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
  (* A run-time test (BranchIfClosure, by Target.Closure_encoding): a
     closure is called through its shim with its environment, anything
     else directly.  Uses an alloca slot to merge a small result across the
     two paths, since MSIRToLLVM does not yet lower block-param values to phi nodes.  A large
     result goes to one temporary from either path: the shim passes its
     result pointer on to the lifted procedure. *)
  VAR
    ptrT       := MSIR.TPtr(MSIR.TVoid());
    b          := CurrentBlock();
    rec        : MSIR.Value;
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
       CG.Gen_Call_indirect's check).  Check before the closure test. *)
    CheckCallee(fn);
    ca := IndirectArgs(rtype, args, modes);
    b := CurrentBlock();
    isVoid := (rtype = NIL) OR (MSIR.Kind(rtype) = MSIR.TypeKind.Void)
              OR (ca.tmp # NIL);
    IF NOT isVoid THEN
      resultSlot := MSIR.BuildAlloca(b, "", rtype);
    END;

    closureBlk := NewBlock("cl.closure");
    directBlk  := NewBlock("cl.direct");
    mergeBlk   := NewBlock("cl.merge");

    BranchIfClosure(fn, closureBlk, directBlk);

    (* Closure path: unpack CL_proc (shim) and CL_frame (env), call
       shim([result,] env, formals…). *)
    SetCurrentBlock(closureBlk);
    rec     := ClosureRecord(CurrentBlock(), fn);
    shimPtr := MSIR.BuildLoad(CurrentBlock(), "", ptrT,
                 MSIR.BuildPtrAdd(CurrentBlock(), "", rec,
                                  M3RT.CL_proc DIV Target.Byte));
    envPtr  := MSIR.BuildLoad(CurrentBlock(), "", ptrT,
                 MSIR.BuildPtrAdd(CurrentBlock(), "", rec,
                                  M3RT.CL_frame DIV Target.Byte));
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

PROCEDURE EmitNilCheck(ref: MSIR.Value;  errCode: INTEGER;
                       need := MSIR.NilNeed.Always) =
  VAR f: TEXT;  line: INTEGER;
  BEGIN
    IF NOT InProc() OR ref = NIL THEN RETURN END;
    Scanner.Here(f, line);
    MSIR.BuildNilCheck(CurrentBlock(), ref, errCode, line, need);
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
    IF MSIR.GetValueKind(n) = MSIR.ValueKind.ConstInt
       AND MSIR.GetValueKind(m) = MSIR.ValueKind.ConstInt
       AND MSIR.GetIntVal(n) = MSIR.GetIntVal(m) THEN
      RETURN;  (* known to hold *)
    END;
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
  VAR fail, ok: MSIR.Block;
      k: MSIR.TypeKind;
  BEGIN
    IF NOT InProc() OR fn = NIL THEN RETURN END;
    k := MSIR.Kind(MSIR.ValueType(fn));
    IF k # MSIR.TypeKind.Ptr AND k # MSIR.TypeKind.GcRef THEN RETURN END;
    IF MSIR.GetValueKind(fn) = MSIR.ValueKind.ConstNil THEN RETURN END;
    fail := NewBlock("clchk.fail");
    ok   := NewBlock("clchk.ok");
    (* as EmitClosureCall tells; NIL is no closure *)
    BranchIfClosure(fn, fail, ok);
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

PROCEDURE WidenCallResult(v: MSIR.Value;  zt: MSIR.T): MSIR.Value =
  BEGIN
    IF v = NIL OR zt = NIL THEN RETURN v END;
    RETURN CoerceToMSIR(CurrentBlock(), v, zt);
  END WidenCallResult;

TYPE
  ConstAddr = RECORD byteOff: INTEGER;  type: MSIR.T;  val: MSIR.Value END;

REVEAL
  ConstImage = BRANDED "MSIRBuilder.ConstImage" REF RECORD
    nBytes : INTEGER;
    bytes  : REF ARRAY OF INTEGER;     (* one byte an element *)
    keeps  : BOOLEAN;                  (* keeps addresses *)
    addrs  : REF ARRAY OF ConstAddr := NIL;
    nAddrs : INTEGER := 0;
  END;

PROCEDURE NewConstImage (nBytes: INTEGER;  addrs: BOOLEAN): ConstImage =
  VAR image := NEW (ConstImage, nBytes := nBytes, keeps := addrs,
                    bytes := NEW (REF ARRAY OF INTEGER, MAX (nBytes, 1)));
  BEGIN
    FOR j := 0 TO LAST (image.bytes^) DO image.bytes[j] := 0 END;
    RETURN image;
  END NewConstImage;

PROCEDURE PackConstBits (image: ConstImage;  bitOff, bitWidth, value: INTEGER) =
  (* value is in two's complement; bits past the host word repeat its sign.
     Bit by
     bit with Word.Extract: 2^bitWidth, which this once computed, wraps to 0
     for a full-word field (a 32-bit field on a 32-bit host, a 64-bit one on
     a 64-bit host), and "MOD 0" traps on x86 (SIGFPE compiling m3core's
     LongRealRep on I386) and silently gives garbage on ARM64. *)
  VAR b, pos: INTEGER;  byteVals := image.bytes;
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
        IF BigEndian () THEN
          (* the field's most significant bit first, a byte's first bit
             its top one (FieldShift) *)
          pos := bitOff + bitWidth - 1 - bit;
          byteVals[pos DIV Target.Byte] :=
            Word.Or (byteVals[pos DIV Target.Byte],
                     Word.Shift (1, Target.Byte - 1 - pos MOD Target.Byte));
        ELSE
          pos := bitOff + bit;
          byteVals[pos DIV Target.Byte] := Word.Or(byteVals[pos DIV Target.Byte],
                                            Word.Shift(1, pos MOD Target.Byte));
        END;
      END;
    END;
  END PackConstBits;

PROCEDURE PackConstByte (image: ConstImage;
                         bitOff, bitWidth, k, byte: INTEGER) =
  VAR w := MIN (Target.Byte, bitWidth - k * Target.Byte);
  BEGIN
    IF w <= 0 THEN RETURN END;
    IF BigEndian () THEN
      PackConstBits (image, bitOff + bitWidth - k * Target.Byte - w, w, byte);
    ELSE
      PackConstBits (image, bitOff + k * Target.Byte, w, byte);
    END;
  END PackConstByte;

PROCEDURE PackConstAddr (image: ConstImage;  bitOff, size: INTEGER;
                         type: MSIR.T;  val: MSIR.Value): BOOLEAN =
  BEGIN
    IF NOT image.keeps OR bitOff MOD Target.Address.align # 0
       OR size # Target.Address.size THEN
      RETURN FALSE;
    END;
    IF image.addrs = NIL THEN
      image.addrs := NEW (REF ARRAY OF ConstAddr, 8);
    ELSIF image.nAddrs = NUMBER (image.addrs^) THEN
      VAR bigger := NEW (REF ARRAY OF ConstAddr, 2 * image.nAddrs);
      BEGIN
        SUBARRAY (bigger^, 0, image.nAddrs) := image.addrs^;
        image.addrs := bigger;
      END;
    END;
    IF val = NIL THEN val := MSIR.ConstNil (type) END;
    image.addrs[image.nAddrs] := ConstAddr {bitOff DIV Target.Byte, type, val};
    INC (image.nAddrs);
    RETURN TRUE;
  END PackConstAddr;

PROCEDURE ConstImageBytes (image: ConstImage): REF ARRAY OF MSIR.Value =
  BEGIN
    RETURN ByteRun (image, 0, image.nBytes);
  END ConstImageBytes;

PROCEDURE ByteRun (image: ConstImage;  from, n: INTEGER)
  : REF ARRAY OF MSIR.Value =
  VAR elts := NEW (REF ARRAY OF MSIR.Value, n);
  BEGIN
    FOR j := 0 TO n - 1 DO
      elts[j] := MSIR.ConstInt (MSIR.TI (Target.Byte), image.bytes[from + j]);
    END;
    RETURN elts;
  END ByteRun;

PROCEDURE ConstImageValue (image: ConstImage;  t: MSIR.T): MSIR.Value =
  VAR
    ptrB   := Target.Address.size DIV Target.Byte;
    addrs  := image.addrs;
    nAddrs := image.nAddrs;
    fields : REF ARRAY OF MSIR.Field;
    vals   : REF ARRAY OF MSIR.Value;
    n, at  : INTEGER := 0;
    tmp    : ConstAddr;

  PROCEDURE AddBytes (upTo: INTEGER) =
    BEGIN
      IF upTo > at THEN
        vals[n] := MSIR.ConstAggArray (
                     TFixedArrayI (upTo - at, MSIR.TI (Target.Byte)),
                     ByteRun (image, at, upTo - at)^);
        fields[n] := MSIR.Field {"", MSIR.ValueType (vals[n])};
        INC (n);
      END;
    END AddBytes;

  BEGIN
    IF nAddrs = 0 THEN
      RETURN MSIR.ConstAggArray (t, ConstImageBytes (image)^);
    END;
    (* by offset (few addresses: insertion sort) *)
    FOR i := 1 TO nAddrs - 1 DO
      tmp := addrs[i];  n := i;
      WHILE n > 0 AND addrs[n - 1].byteOff > tmp.byteOff DO
        addrs[n] := addrs[n - 1];  DEC (n);
      END;
      addrs[n] := tmp;
    END;
    fields := NEW (REF ARRAY OF MSIR.Field, 2 * nAddrs + 1);
    vals   := NEW (REF ARRAY OF MSIR.Value, 2 * nAddrs + 1);
    n := 0;
    FOR i := 0 TO nAddrs - 1 DO
      WITH a = addrs[i] DO
        IF a.byteOff < at OR a.byteOff + ptrB > image.nBytes THEN RETURN NIL END;
        AddBytes (a.byteOff);
        vals[n] := a.val;
        fields[n] := MSIR.Field {"", a.type};
        INC (n);
        at := a.byteOff + ptrB;
      END;
    END;
    AddBytes (image.nBytes);
    RETURN MSIR.ConstStruct (MSIR.TStruct ("", SUBARRAY (fields^, 0, n)),
                             SUBARRAY (vals^, 0, n));
  END ConstImageValue;

PROCEDURE EmitAssertFail(faultCond: MSIR.Value;  msgVal: MSIR.Value) =
  VAR
    assertProc := RunTyme.HookProc(RunTyme.Hook.AssertFailed);  (* RTHooks__AssertFailed *)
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

PROCEDURE ExcDesc (name: TEXT;  uid: INTEGER;  display: TEXT;
                   argType: MSIR.T;  argByRef, implicit: BOOLEAN): MSIR.ExcDesc =
  VAR
    m    := MSIREmit.CurrentModule();
    desc : MSIR.ExcDesc;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    (* Check if already registered for this module. *)
    FOR i := 0 TO MSIR.ModuleExcDescCount(m) - 1 DO
      desc := MSIR.ModuleExcDesc(m, i);
      IF Text.Equal(MSIR.ExcDescName(desc), name) THEN
        IF MSIR.ExcDescArgType(desc) = NIL AND argType # NIL THEN
          MSIR.SetExcDescArg(desc, argType, argByRef);
        END;
        RETURN desc;
      END;
    END;
    (* Not found — create and register.  Carry the qualified display name
       ("Module.Exc") so the descriptor's RT0.ExceptionDesc.name field can point
       at it — RTException.Crash reads it via M3toC.StoT to print "Unhandled
       exception: Module.Exc"; a null name there prints blank and then SEGVs. *)
    desc := MSIR.NewExcDesc(name, uid, display,
              argType := argType, argByRef := argByRef,
              implicit := implicit);
    MSIR.ModuleAddExcDesc(m, desc);
    RETURN desc;
  END ExcDesc;

PROCEDURE SetProcRaises (READONLY excs: ARRAY OF MSIR.ExcDesc) =
  BEGIN
    IF curProc = NIL THEN RETURN END;
    MSIR.ProcSetRaises (curProc, excs);
  END SetProcRaises;

PROCEDURE TypeLinkValueForRef(uid: INTEGER): MSIR.Value =
  BEGIN
    RETURN TypeLinkValue("tl_ref_", uid);
  END TypeLinkValueForRef;

PROCEDURE TypeLinkValueForRefArray(uid: INTEGER): MSIR.Value =
  BEGIN
    RETURN TypeLinkValue("tl_arr_", uid);
  END TypeLinkValueForRefArray;

PROCEDURE TypeLinkValueForObject(uid: INTEGER): MSIR.Value =
  BEGIN
    RETURN TypeLinkValue("tl_obj_", uid);
  END TypeLinkValueForObject;

PROCEDURE TypeLinkForRef(uid: INTEGER): MSIR.Value =
  BEGIN
    RETURN TypeLink("tl_ref_", uid);
  END TypeLinkForRef;

(* A load of the TypeLink's defn (TypeLink) in the current block. *)
PROCEDURE TypeLinkValue(prefix: TEXT;  uid: INTEGER): MSIR.Value =
  VAR addr := TypeLink(prefix, uid);
  BEGIN
    IF addr = NIL THEN RETURN NIL END;
    RETURN MSIR.BuildLoad(CurrentBlock(), "", MSIR.TPtr(MSIR.TVoid()), addr);
  END TypeLinkValue;

(* The module's TypeLink named prefix & uid, made once: its address, a
   module-level value. *)
PROCEDURE TypeLink(prefix: TEXT;  uid: INTEGER): MSIR.Value =
  VAR m := MSIREmit.CurrentModule();  nm: TEXT;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    nm := prefix & Fmt.Int(uid);
    FOR i := 0 TO MSIR.ModuleTypeLinkCount(m) - 1 DO
      IF Text.Equal(MSIR.TypeLinkName(MSIR.ModuleTypeLink(m, i)), nm) THEN
        RETURN MSIR.TypeCellRef(nm);
      END;
    END;
    MSIR.ModuleAddTypeLink(m, MSIR.NewTypeLink(nm, uid));
    RETURN MSIR.TypeCellRef(nm);
  END TypeLink;

PROCEDURE AddRevelation (lhsUID, rhsUID: INTEGER;  partial := FALSE) =
  VAR m := MSIREmit.CurrentModule();
  BEGIN
    IF m = NIL THEN RETURN END;
    MSIR.ModuleAddRevelation(m, MSIR.NewRevelation(lhsUID, rhsUID, partial));
  END AddRevelation;

PROCEDURE SetCallConv(cc: MSIR.CallingConvention) =
  BEGIN
    IF curProc # NIL THEN
      MSIR.ProcSetCallingConvention(curProc, cc);
    END;
  END SetCallConv;

(* Note p, a procedure of the unit, for BeginProc's name scans. *)
PROCEDURE NoteProc(p: MSIR.Proc) =
  BEGIN
    IF procsN >= NUMBER (procs^) THEN
      VAR n := NEW (REF ARRAY OF MSIR.Proc, 2 * procsN);
      BEGIN SUBARRAY (n^, 0, procsN) := procs^;  procs := n END;
    END;
    procs[procsN] := p;
    INC(procsN);
  END NoteProc;

PROCEDURE ImportProc(name: TEXT;  resultT: MSIR.T;
                     READONLY formals: ARRAY OF MSIR.Param;
                     cc: MSIR.CallingConvention;  cabi: BOOLEAN): MSIR.Proc =
  VAR nRes := ORD(MSIRType.ResultByRef(resultT, cabi));
      params := NEW(REF ARRAY OF MSIR.Param, nRes + NUMBER(formals));
      stub: MSIR.Proc;
  BEGIN
    (* The signature BeginProc gives a definition: [result,] formals…; a
       nested procedure's definition widens it with its captures. *)
    IF nRes = 1 THEN
      params[0] := ResultParam(resultT);
      resultT := MSIR.TVoid();
    END;
    SUBARRAY(params^, nRes, NUMBER(formals)) := formals;
    stub := MSIR.NewProc(name, params^, resultT);
    MSIR.ProcSetCallingConvention(stub, cc);
    NoteProc(stub);
    RETURN stub;
  END ImportProc;

PROCEDURE HasBody(p: MSIR.Proc): BOOLEAN =
  BEGIN
    RETURN MSIR.ProcBlockCount(p) > 0;
  END HasBody;

PROCEDURE Unit(): INTEGER =
  BEGIN
    RETURN unit;
  END Unit;

PROCEDURE BeginModule() =
  BEGIN
    trailN           := 0;  (* Variable.Reset dropped the bindings *)
    trailBase        := 0;
    NewContext (pushed := TRUE);
    procsN           := 0;
    INC(unit);
    shimMapN         := 0;
    procContextDepth := 0;
    constArraySeq    := 0;
    memcpyProc       := NIL;
    memmoveProc      := NIL;
    copyEltsProc     := NIL;
    zeroEltsProc     := NIL;
    memcmpProc       := NIL;
    memsetProc       := NIL;
    MSIRType.Reset();
  END BeginModule;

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

PROCEDURE EmitLoadBlock(dst: MSIR.Value;  map: MSIR.GcMapBytes;
                        n: MSIR.Value := NIL;  stride: INTEGER := 0) =
  BEGIN
    IF curBlock = NIL OR abandoned OR dst = NIL THEN RETURN END;
    IF NOT Host.doIncGC THEN RETURN END;
    IF map = NIL THEN RETURN END;
    MSIR.BuildGcLoadBlock(CurrentBlock(), dst, n, map, stride);
  END EmitLoadBlock;

PROCEDURE EmitMemcpy(dst, src: MSIR.Value; byteCount, unit: INTEGER) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    IF unit > 0 THEN
      MSIRWhole.Copy(CurrentBlock(), dst, src, byteCount, unit, copyProcs);
      RETURN;
    END;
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

VAR copyProcs := NEW(MSIRWhole.Procs, copy := CopyElements, zero := ZeroElements);

PROCEDURE CopyProcs(): MSIRWhole.Procs = BEGIN RETURN copyProcs END CopyProcs;

(* RTMisc.CopyElements: memmove's meaning, but it moves each scalar whole. *)
PROCEDURE CopyElements(<*UNUSED*> self: MSIRWhole.Procs): MSIR.Proc =
  VAR ptrT := MSIR.TPtr(MSIR.TVoid());
  BEGIN
    IF copyEltsProc = NIL THEN
      copyEltsProc := MSIR.NewProc("RTMisc__CopyElements",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "src",  type := ptrT, mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "dest", type := ptrT, mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "len",  type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TVoid());
    END;
    RETURN copyEltsProc;
  END CopyElements;

PROCEDURE ZeroElements(<*UNUSED*> self: MSIRWhole.Procs): MSIR.Proc =
  BEGIN
    IF zeroEltsProc = NIL THEN
      zeroEltsProc := MSIR.NewProc("RTMisc__ZeroElements",
        ARRAY OF MSIR.Param{
          MSIR.Param{name := "dest", type := MSIR.TPtr(MSIR.TVoid()),
                     mode := MSIR.ParamMode.ByValue},
          MSIR.Param{name := "len",  type := MSIR.TI(Target.Integer.size),
                     mode := MSIR.ParamMode.ByValue}
        },
        MSIR.TVoid());
    END;
    RETURN zeroEltsProc;
  END ZeroElements;

PROCEDURE EmitCopyElements(dst, src, byteCount: MSIR.Value) =
  BEGIN
    EVAL MSIR.BuildCall(CurrentBlock(), "", copyProcs.copy(),
      ARRAY OF MSIR.Value{src, dst, byteCount});
  END EmitCopyElements;

PROCEDURE EmitMemcpyDyn(dst, src, byteCount: MSIR.Value;  unit: INTEGER) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    IF unit > 0 THEN EmitCopyElements(dst, src, byteCount);  RETURN END;
    EVAL MSIR.BuildCall(CurrentBlock(), "", GetMemcpyProc(),
      ARRAY OF MSIR.Value{dst, src, byteCount});
  END EmitMemcpyDyn;

PROCEDURE EmitMemmoveDyn(dst, src, byteCount: MSIR.Value;  unit: INTEGER) =
  BEGIN
    IF curBlock = NIL OR abandoned THEN RETURN END;
    IF unit > 0 THEN EmitCopyElements(dst, src, byteCount);  RETURN END;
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
                                  lhsBytes, lhsUnit: INTEGER;
                                  lhsMap: MSIR.GcMapBytes): BOOLEAN =
  VAR
    slotT  := MSIR.ValueType (lhsPtr);
    eltT   := MSIR.EltType (slotT);
    rhsT   := MSIR.ValueType (rhsVal);
    srcPtr : MSIR.Value;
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
      EmitMemcpy (lhsPtr, srcPtr, lhsBytes, lhsUnit);
    END;
    (* The elements came from the open array's storage, outside the frame
       but for a VALUE formal's copy: the block read barrier (#1388).  On
       frame storage it is only a needless call. *)
    EmitLoadBlock (lhsPtr, lhsMap);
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

PROCEDURE ShiftCount(blk: MSIR.Block;  i: MSIR.Value;  w: INTEGER): MSIR.Value =
  VAR c: INTEGER;
  BEGIN
    IF MSIR.GetValueKind(i) = MSIR.ValueKind.ConstInt THEN
      c := MSIR.GetIntVal(i);
      IF 0 <= c AND c < w THEN RETURN i END;
    END;
    RETURN MSIR.BuildIAnd(blk, "", i, MSIR.ConstInt(MSIR.ValueType(i), w - 1));
  END ShiftCount;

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
                          in: MSIR.FieldIn;  index: INTEGER;  fieldT: MSIR.T;
                          READONLY f: MSIRType.FieldFacts): MSIR.Value =
  VAR res: MSIR.Value;
  BEGIN
    (* its field.addrs promise nothing if the module puns it (O25) *)
    IF f.punned AND MSIREmit.CurrentModule () # NIL THEN
      MSIR.ModuleAddPunned (MSIREmit.CurrentModule (), f.uid);
    END;
    res := MSIR.BuildFieldAddr (b, "", base, off, in, f.uid, index, f.name,
                                fieldT);
    (* the reference class of the field's slot, by its type alone (O25) *)
    IF f.slot # MSIR.SlotKind.None THEN
      MSIR.SetAddrSlot (res, f.slot, f.slotUID);
    END;
    RETURN res;
  END BuildFieldAddr;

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

(* ---- global bindings, made by Variable.m3 ---- *)

PROCEDURE BindGlobal(v: Var;  g: MSIR.Global;  m: MSIR.Module) =
  BEGIN
    CheckUnit(v);
    IF v.global THEN RETURN END;
    MSIR.ModuleAddGlobal(m, g);
    v.global      := TRUE;
    v.g           := g;
    v.needsLoad   := FALSE;
    v.dataType    := NIL;
    v.importBind  := NIL;
    v.varByteOff  := 0;
    v.varMSIRType := NIL;
  END BindGlobal;

PROCEDURE IsGlobal(v: Var): BOOLEAN =
  BEGIN
    RETURN v # NIL AND v.global;
  END IsGlobal;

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

PROCEDURE BindImport(v: Var;
                              ownerBinder: TEXT;  varByteOff: INTEGER;
                              varMSIRType: MSIR.T;
                              needsLoad: BOOLEAN := FALSE;
                              dataType: MSIR.T := NIL) =
  (* Register an imported (non-external) M3 variable as an import-chain entry.
     At code-generation time, Load/LoadAddr loads the import pointer
     from @<curMod>_M3_imp.k and GEPs to varByteOff to reach the variable.
     needsLoad = TRUE for a large (indirect) global, whose import-chain slot
     holds a POINTER to separately-allocated storage; Load* loads through
     it, returning a Ptr(dataType). *)
  BEGIN
    CheckUnit(v);
    IF v.global THEN RETURN END;
    (* No MSIR.ModuleAddGlobal call — import chain entries have no standalone global. *)
    v.global      := TRUE;
    v.g           := NIL;
    v.needsLoad   := needsLoad;
    v.dataType    := dataType;
    v.importBind  := ownerBinder;
    v.varByteOff  := varByteOff;
    v.varMSIRType := varMSIRType;
  END BindImport;

PROCEDURE BindGlobalStruct(v: Var;  g: MSIR.Global;  m: MSIR.Module;
                              infoName: TEXT;  byteOff: INTEGER;
                              fieldType: MSIR.T;  needsLoad: BOOLEAN := FALSE;
                              dataType: MSIR.T := NIL) =
  BEGIN
    CheckUnit(v);
    IF v.global THEN RETURN END;
    (* Patch the global with struct field info and a StructFieldRef value. *)
    MSIR.GlobalSetStructField(g, byteOff,
                              MSIR.StructFieldRef(infoName, byteOff, fieldType));
    MSIR.ModuleAddGlobal(m, g);
    v.global      := TRUE;
    v.g           := g;
    v.needsLoad   := needsLoad;
    v.dataType    := dataType;
    v.importBind  := NIL;
    v.varByteOff  := 0;
    v.varMSIRType := NIL;
  END BindGlobalStruct;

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

PROCEDURE GrowTrail () =
  (* Make room on the trail for one more entry (B55). *)
  VAR n: REF ARRAY OF TrailEntry;
  BEGIN
    IF trailN >= NUMBER (trail^) THEN
      n := NEW (REF ARRAY OF TrailEntry, 2 * NUMBER (trail^));
      SUBARRAY (n^, 0, trailN) := SUBARRAY (trail^, 0, trailN);
      trail := n;
    END;
  END GrowTrail;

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

PROCEDURE BindSlot(v: Var;  val: MSIR.Value;  storageType, wideType: MSIR.T;
                   signedWiden: BOOLEAN) =
  (* Bind a local variable or formal to its slot val, of the narrow MType
     storageType (its memory layout); a read widens it to wideType (ZType),
     by SExt if signedWiden, else by ZExt (Variable.BindSlot). *)
  VAR l: Local;
  BEGIN
    l.val         := val;
    l.storageType := storageType;
    l.wideType    := wideType;
    l.signedWiden := signedWiden;
    BindLocal(v, l);
  END BindSlot;

PROCEDURE IsBound(v: Var): BOOLEAN =
  BEGIN
    IF v = NIL THEN RETURN FALSE END;
    CheckUnit(v);
    RETURN v.ctx = curCtx;
  END IsBound;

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
    NewContext (pushed := FALSE);
    curScope  := NIL;
    blockSeq  := 0;
    resultT   := MSIR.TVoid();
    curProc  := MSIR.NewProc(name, ARRAY OF MSIR.Param{}, resultT);
    curBlock := MSIR.NewBlock("entry", ARRAY OF MSIR.BlockParam{});
    MSIR.ProcAddBlock(curProc, curBlock);
    RETURN TRUE;
  END BeginModuleInit;

(*--------------------------------------------- the byte order of packed bits *)

(* A packed field's offset is a logical bit number from the start of its
   record or array, the same on every target: logical bit k lies in byte
   k DIV 8.  Where in that byte, and so where a field's bits lie in an
   integer made of its bytes, follows the target's byte order, as in
   master's CG (Load, Store and Init_int on Target.endian; #1627, #1629).
   On a little-endian target logical bit k is bit k MOD 8 of its byte,
   counted from the least significant, and a field's least significant bit
   comes first.  On a big-endian target it is bit 7 - k MOD 8, and a
   field's most significant bit comes first.  Either way the numbering is
   one stream of bits through memory, so a field is the same bits whether
   it is read from the bytes it lies in, as here, or from a whole word
   around it, as CG reads it; and a field of whole bytes at a byte offset
   is the integer that a natural load or store of those bytes is (D27).

   A record or array value in a packed field is its bytes: byte j of it is
   the field's logical bits 8j .. 8j + 7.  As an integer of the field's
   width that is byte j at bit 8j on a little-endian target, and on a
   big-endian one byte 0 at the top (left-justified, as master's
   Force_byte_align and Formal's #1629 left-justify a packed struct in a
   word); see AggByteShift. *)

PROCEDURE BigEndian (): BOOLEAN =
  BEGIN
    RETURN Target.endian = Target.Endian.Big;
  END BigEndian;

(* Where byte j of n goes in an integer made of the n bytes: where a load
   of them as one integer puts it (MSIRLayout.OddIntShift, in the
   lowerings, is the same rule). *)
PROCEDURE ByteShift (j, n: INTEGER): INTEGER =
  BEGIN
    IF BigEndian () THEN RETURN 8 * (n - 1 - j) END;
    RETURN 8 * j;
  END ByteShift;

(* The right shift that brings the w bits at logical bit r of an integer of
   nBits bits, made of nBits DIV 8 bytes as ByteShift puts them, to its
   low-order bits.  M3RT.RH_shift is the same rule for the object header's
   fields, with nBits one word; the lowerings use it to read and write the
   header word (D24). *)
PROCEDURE FieldShift (r, w, nBits: INTEGER): INTEGER =
  BEGIN
    IF BigEndian () THEN RETURN nBits - r - w END;
    RETURN r;
  END FieldShift;

(* The left shift that puts byte j of a record or array value at its place
   in a packed field of w bits that holds the value: negative for a right
   shift (the value's bytes may be more than w bits, as AggByteSize rounds,
   and the bits past w are dropped). *)
PROCEDURE AggByteShift (j, w: INTEGER): INTEGER =
  BEGIN
    IF BigEndian () THEN RETURN w - 8 * (j + 1) END;
    RETURN 8 * j;
  END AggByteShift;

(* x, of type t, shifted left by s bits; x itself if s is 0. *)
PROCEDURE ShlBy (x: MSIR.Value;  s: INTEGER;  t: MSIR.T): MSIR.Value =
  BEGIN
    IF s = 0 THEN RETURN x END;
    RETURN MSIR.BuildIShl (curBlock, "", x, MSIR.ConstInt (t, s));
  END ShlBy;

(* x, of type t, shifted left by s bits, or right (logically) by -s. *)
PROCEDURE ShiftBy (x: MSIR.Value;  s: INTEGER;  t: MSIR.T): MSIR.Value =
  BEGIN
    IF s < 0 THEN
      RETURN MSIR.BuildILShr (curBlock, "", x, MSIR.ConstInt (t, -s));
    END;
    RETURN ShlBy (x, s, t);
  END ShiftBy;

(* The byte of x, of type t, at bit s: an i8. *)
PROCEDURE ByteAt (x: MSIR.Value;  s: INTEGER;  t: MSIR.T): MSIR.Value =
  BEGIN
    IF s # 0 THEN x := MSIR.BuildILShr (curBlock, "", x, MSIR.ConstInt (t, s)) END;
    RETURN MSIR.BuildINarrow (curBlock, "", x, MSIR.TI (8));
  END ByteAt;

PROCEDURE ByteHead (byte: MSIR.Value;  bits: INTEGER): MSIR.Value =
  BEGIN
    IF bits >= 8 OR NOT BigEndian () THEN RETURN byte END;
    (* a byte's first bits are its top ones *)
    RETURN MSIR.BuildILShr (curBlock, "", byte, MSIR.ConstInt (MSIR.TI (8), 8 - bits));
  END ByteHead;

PROCEDURE ExtractRawBits (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                          VAR wordBits: INTEGER): MSIR.Value =
  VAR
    b         := curBlock;
    byteStart := bitOff DIV 8;
    bitInByte := bitOff MOD 8;
    p0        := MSIR.BuildPtrAdd (b, "", base, byteStart);
    b0        := MSIR.BuildLoad (b, "", MSIR.TI (8), p0);
    word      : MSIR.Value;
    nBits     : INTEGER;  (* the bits of the bytes stitched into word *)
  BEGIN
    IF bitInByte + bitWidth <= 8 THEN
      word     := b0;
      wordBits := 8;
      nBits    := 8;
    ELSIF bitInByte + bitWidth <= 16 THEN
      (* Field spans exactly two bytes: stitch them as i16 *)
      VAR p1  := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
          b1  := MSIR.BuildLoad (b, "", MSIR.TI (8), p1);
          i16 := MSIR.TI (16);
          b0w := MSIR.BuildZExt (b, "", b0, i16);
          b1w := MSIR.BuildZExt (b, "", b1, i16);
      BEGIN
        word := MSIR.BuildIOr (b, "", ShlBy (b0w, ByteShift (0, 2), i16),
                                      ShlBy (b1w, ByteShift (1, 2), i16));
      END;
      wordBits := 16;
      nBits    := 16;
    ELSIF bitInByte + bitWidth <= 24 THEN
      (* Field spans three bytes: stitch them as i32 *)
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
                  MSIR.BuildIOr (b, "", ShlBy (b0w, ByteShift (0, 3), i32),
                                        ShlBy (b1w, ByteShift (1, 3), i32)),
                  ShlBy (b2w, ByteShift (2, 3), i32));
      END;
      wordBits := 32;
      nBits    := 24;
    ELSIF bitInByte + bitWidth > 32 THEN
      (* Field spans five to nine bytes (e.g. RTHeapRep.Desc.link, 46 bits at
         bit 10): stitch the first m = min(8, n) bytes as i64.  A ninth byte
         (a 64-bit field not starting on a byte boundary) supplies the field's
         last bits, put in place with the first eight's before the shift
         below. *)
      VAR i64 := MSIR.TI (64);
          n   := (bitInByte + bitWidth + 7) DIV 8;
          m   := MIN (n, 8);
      BEGIN
        word := ShlBy (MSIR.BuildZExt (b, "", b0, i64), ByteShift (0, m), i64);
        FOR k := 1 TO m - 1 DO
          word := MSIR.BuildIOr (b, "", word,
                    ShlBy (MSIR.BuildZExt (b, "",
                             MSIR.BuildLoad (b, "", MSIR.TI (8),
                               MSIR.BuildPtrAdd (b, "", base, byteStart + k)),
                             i64),
                           ByteShift (k, m), i64));
        END;
        nBits := 8 * m;
        IF n > 8 AND BigEndian () THEN
          (* the field's last bits are the ninth byte's first: shift the
             field to the top and those in below it *)
          word := MSIR.BuildIOr (b, "",
                    MSIR.BuildIShl (b, "", word,
                      MSIR.ConstInt (i64, bitInByte)),
                    MSIR.BuildILShr (b, "",
                      MSIR.BuildZExt (b, "",
                        MSIR.BuildLoad (b, "", MSIR.TI (8),
                          MSIR.BuildPtrAdd (b, "", base, byteStart + 8)),
                        i64),
                      MSIR.ConstInt (i64, 8 - bitInByte)));
          bitInByte := 0;  (* already shifted into place *)
        ELSIF n > 8 THEN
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
                  MSIR.BuildIOr (b, "", ShlBy (b0w, ByteShift (0, 4), i32),
                                        ShlBy (b1w, ByteShift (1, 4), i32)),
                  MSIR.BuildIOr (b, "", ShlBy (b2w, ByteShift (2, 4), i32),
                                        ShlBy (b3w, ByteShift (3, 4), i32)));
      END;
      wordBits := 32;
      nBits    := 32;
    END;
    VAR
      wordT    := MSIR.TI (wordBits);
      shifted  := MSIR.BuildILShr (b, "", word,
                      MSIR.ConstInt (wordT,
                        FieldShift (bitInByte, bitWidth, nBits)));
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

(* Extract bitWidth bits at bit offset bitOff from the byte array at base.
   Uses one i8 load when the field fits in a single byte, two i8 loads (stitched)
   when it spans a byte boundary.  ZExt/SExt to the natural width of the
   value v the bits are (MSIRType.BitsOf). *)
PROCEDURE ExtractBitField (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                           READONLY v: MSIRBitLoc.Bits): MSIR.Value =
  VAR
    wordBits  : INTEGER;
    extracted := ExtractRawBits (base, bitOff, bitWidth, wordBits);
  BEGIN
    RETURN BitsToValue (extracted, wordBits, bitWidth, v);
  END ExtractBitField;

(* The value v that the low bitWidth bits of extracted (an integer of
   wordBits bits, the rest of it zero) are. *)
PROCEDURE BitsToValue (extracted: MSIR.Value;  wordBits, bitWidth: INTEGER;
                       READONLY v: MSIRBitLoc.Bits): MSIR.Value =
  VAR
    b         := curBlock;
    wordT     := MSIR.TI (wordBits);
  BEGIN
    BEGIN
      (* Aggregate field (a misaligned {i8,i8}/[3 x i8] record/array field read
         via Misaligned.TheField): the extracted bits are not a scalar ordinal —
         write them out as the aggregate's byte image and return the aggregate
         value, not a widened integer (p280 TestRecord/TestSmallArray). *)
      VAR fieldMsir := v.type;
      BEGIN
        IF fieldMsir # NIL
           AND (MSIR.Kind (fieldMsir) = MSIR.TypeKind.Struct
                OR MSIR.Kind (fieldMsir) = MSIR.TypeKind.FixedArray) THEN
          (* Clamp the byte count to the aggregate's NATURAL size: a BITS n
             FOR <agg> field may declare MORE bits than the aggregate holds
             (BITS 17 FOR a 16-bit record), and ceil(n/8) would then write
             one byte past the temp alloca (stack clobber, p280 short
             aggregate reads). *)
          VAR nB  := (bitWidth + 7) DIV 8;
              tmp := MSIR.BuildAlloca (b, "", fieldMsir);
          BEGIN
            IF v.bytes > 0 THEN nB := MIN (nB, v.bytes) END;
            FOR j := 0 TO nB - 1 DO
              (* byte j of the value (AggByteShift): on a big-endian
                 target the value is left-justified in its field, as
                 master's #1629 left-justifies it in a word *)
              VAR sh := AggByteShift (j, bitWidth);  bits := extracted;
              BEGIN
                IF sh < 0 THEN
                  bits := MSIR.BuildIShl (b, "", extracted,
                            MSIR.ConstInt (wordT, -sh));
                  sh := 0;
                END;
                MSIR.BuildStore (b,
                  MSIR.BuildINarrow (b, "",
                    MSIR.BuildILShr (b, "", bits, MSIR.ConstInt (wordT, sh)),
                    MSIR.TI (8)),
                  MSIR.BuildPtrAdd (b, "", tmp, j));
              END;
            END;
            RETURN MSIR.BuildLoad (b, "", fieldMsir, tmp);
          END;
        END;
      END;
      VAR
        naturalT   : MSIR.T;
        doSExt     : BOOLEAN;
      BEGIN
        naturalT := v.natural;
        IF naturalT # NIL AND MSIR.IsFloat (MSIR.Kind (naturalT))
           AND MSIR.BitWidth (naturalT) = bitWidth THEN
          (* a REAL or a LONGREAL at a bit position: the bits are its
             representation, not an integer to convert *)
          RETURN BitsAsFloat (extracted, naturalT);
        END;
        (* Widen the extracted bitfield to the ZType (machine width) so a
           bitfield read is a uniform-width value like every other ordinal read
           (e.g. RealFloat.Logb's `LOOPHOLE(x,Rep.T).exponent - 127`). *)
        naturalT := v.zt;
        IF naturalT = NIL THEN naturalT := MSIR.TI (Target.Integer.size) END;
        doSExt := v.signed;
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
   (0 .. 8).  The result is the first eight as one 64-bit integer, put
   together as ByteShift puts eight bytes, and ninth the ninth (NIL if width is too small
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
      byte := ShlBy (byte, ByteShift (k, 8), i64T);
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

(* The value v held in width bits at bit position pos (of
   the target's INTEGER type) from base. *)
PROCEDURE ExtractBitsAt (base, pos: MSIR.Value;  width: INTEGER;
                         READONLY v: MSIRBitLoc.Bits): MSIR.Value =
  BEGIN
    IF width <= 0 OR width > 64 THEN
      Abandon ("a packed value of more than 64 bits at a bit position not "
               & "known until run time");
      RETURN NIL;
    END;
    RETURN BitsToValue (ExtractRawAt (base, pos, width), 64, width, v);
  END ExtractBitsAt;

(* Those bits (64 at most) as a 64-bit integer, the rest of it zero. *)
PROCEDURE ExtractRawAt (base, pos: MSIR.Value;  width: INTEGER): MSIR.Value =
  VAR first, odd, last, ninth, acc: MSIR.Value;  b: MSIR.Block;
      i64T := MSIR.TI (64);
  BEGIN
    acc := SpanAt (base, pos, width, first, odd, last, ninth);
    b := curBlock;
    odd := To64 (odd);
    IF BigEndian () THEN
      (* the field to the top, the ninth byte's first bits below it (none
         if odd is 0), then down to the low bits *)
      acc := MSIR.BuildIShl (b, "", acc, odd);
      IF ninth # NIL THEN
        acc := MSIR.BuildIOr (b, "", acc,
                 MSIR.BuildILShr (b, "", ninth,
                   MSIR.BuildISub (b, "", MSIR.ConstInt (i64T, 8), odd)));
      END;
      RETURN ShiftBy (acc, width - 64, i64T);
    END;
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
    IF BigEndian () THEN
      InsertBitsAtBE (acc, first, odd, last, ninth, width, mask, v);
      RETURN;
    END;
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

(* InsertBitsAt on a big-endian target: v (width bits, masked by mask) into
   the span acc that SpanAt read, at its bit odd, and the span written
   back.  The field's last bits, if it reaches a ninth byte, are that
   byte's first. *)
PROCEDURE InsertBitsAtBE (acc, first, odd, last, ninth: MSIR.Value;
                          width: INTEGER;  mask, v: MSIR.Value) =
  VAR
    b    := curBlock;
    i64T := MSIR.TI (64);  i8T := MSIR.TI (8);
    intT := MSIR.TI (Target.Integer.size);
    ones := MSIR.ConstInt (i64T, -1);
    rel, at, byte: MSIR.Value;
  BEGIN
    (* the field's bits from the top, odd down *)
    at := MSIR.BuildILShr (b, "", ShlBy (ones, 64 - width, i64T), odd);
    acc := MSIR.BuildIOr (b, "",
             MSIR.BuildIAnd (b, "", acc, MSIR.BuildIXor (b, "", at, ones)),
             MSIR.BuildILShr (b, "", ShlBy (v, 64 - width, i64T), odd));
    FOR k := 0 TO MIN ((width + 14) DIV 8, 8) - 1 DO
      rel := SpanByte (k, last);
      MSIR.BuildStore (b, SpanPart (acc, rel),
                       MSIR.BuildPtrAddDyn (b, "", first, rel));
    END;
    IF ninth # NIL THEN
      (* the value's low 72 - width - odd bits, if any, are the ninth
         byte's first: up by 72 - width - odd (1 .. 14: ninth is read
         only when width is 58 or more) and its low byte *)
      VAR up := MSIR.BuildISub (b, "", MSIR.ConstInt (i64T, 72 - width), odd);
          ff := MSIR.ConstInt (i64T, 16_FF);
      BEGIN
        ninth := MSIR.BuildIOr (b, "",
                   MSIR.BuildIAnd (b, "", ninth,
                     MSIR.BuildIXor (b, "",
                       MSIR.BuildIAnd (b, "", MSIR.BuildIShl (b, "", mask, up), ff),
                       ones)),
                   MSIR.BuildIAnd (b, "", MSIR.BuildIShl (b, "", v, up), ff));
      END;
      rel := SpanByte (8, last);
      byte := MSIR.BuildSelect (b, "",
                MSIR.BuildICmp (b, "", MSIR.CmpPred.Ult, last,
                                MSIR.ConstInt (intT, 8)),
                SpanPart (acc, MSIR.BuildIAnd (b, "", rel,
                                               MSIR.ConstInt (intT, 7))),
                MSIR.BuildINarrow (b, "", ninth, i8T));
      MSIR.BuildStore (b, byte, MSIR.BuildPtrAddDyn (b, "", first, rel));
    END;
  END InsertBitsAtBE;

(* Byte rel (0 .. 7) of the 64-bit acc, as SpanAt put it there. *)
PROCEDURE SpanPart (acc, rel: MSIR.Value): MSIR.Value =
  VAR b := curBlock;  i64T := MSIR.TI (64);
      at := MSIR.BuildIShl (b, "", To64 (rel), MSIR.ConstInt (i64T, 3));
  BEGIN
    IF BigEndian () THEN
      at := MSIR.BuildISub (b, "", MSIR.ConstInt (i64T, 56), at);
    END;
    RETURN MSIR.BuildINarrow (b, "", MSIR.BuildILShr (b, "", acc, at),
                              MSIR.TI (8));
  END SpanPart;

(*---------------------------------------- more than 64 bits at a bit location *)

(* A record or array value of more than 64 bits that is not at a byte
   address is read and written a byte at a time.  pos = NIL: it is at
   bitOff from base.  Otherwise it is at bit position pos + bitOff from
   base, pos of the target's INTEGER type. *)

PROCEDURE ExtractWide (base, pos: MSIR.Value;  bitOff, width: INTEGER;
                       READONLY bits: MSIRBitLoc.Bits): MSIR.Value =
  VAR
    b    := curBlock;
    t    := bits.type;
    intT := MSIR.TI (Target.Integer.size);
    nB   := (width + 7) DIV 8;
    tmp, v: MSIR.Value;  w, wordBits: INTEGER;
  BEGIN
    IF t = NIL OR (MSIR.Kind (t) # MSIR.TypeKind.Struct
                   AND MSIR.Kind (t) # MSIR.TypeKind.FixedArray) THEN
      Abandon ("a packed value of more than 64 bits that is not a record "
               & "or an array");
      RETURN NIL;
    END;
    (* no more bytes than the value has: BITS n FOR T may be more than T's *)
    IF bits.bytes > 0 THEN nB := MIN (nB, bits.bytes) END;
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
      IF w < 8 AND BigEndian () THEN
        (* a last part byte: its bits are the byte's first, the top *)
        v := ShlBy (v, 8 - w, MSIR.TI (8));
      END;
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
      byte := ByteHead (byte, w);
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
           on a 32-bit target too; on a big-endian one, wide enough for
           the field, which they start *)
        IF nB * Target.Byte > Target.Integer.size
           OR BigEndian () AND bitWidth > Target.Integer.size THEN
          intT := MSIR.TI (64);
        END;
        acc := MSIR.ConstInt (intT, 0);
        MSIR.BuildStore (b, rhs, tmp);
        FOR j := 0 TO nB - 1 DO
          VAR bj := MSIR.BuildLoad (b, "", MSIR.TI (8),
                      MSIR.BuildPtrAdd (b, "", tmp, j));
              sh := AggByteShift (j, bitWidth);
          BEGIN
            IF sh < 0 THEN
              acc := MSIR.BuildIOr (b, "", acc,
                       MSIR.BuildILShr (b, "", MSIR.BuildZExt (b, "", bj, intT),
                         MSIR.ConstInt (intT, -sh)));
            ELSE
              acc := MSIR.BuildIOr (b, "", acc,
                       MSIR.BuildIShl (b, "", MSIR.BuildZExt (b, "", bj, intT),
                         MSIR.ConstInt (intT, sh)));
            END;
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
              (* the chunk's bits of the value: on a big-endian target
                 the first chunk is the value's most significant *)
              shifted := MSIR.BuildILShr (b, "", rhsNat,
                             MSIR.ConstInt (intT,
                               FieldShift (jByte * 8, bitsNow, bitWidth)));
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
          sh := FieldShift (bitInByte, bitWidth, 8);
      BEGIN
        FOR i := 1 TO sh DO mk := mk * 2 END;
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
                       MSIR.ConstInt (i8T, sh));
          cleared := MSIR.BuildIAnd (b, "", b0, notMask);
          merged  := MSIR.BuildIOr  (b, "", cleared, shifted);
          MSIR.BuildStore (b, merged, p0);
        END;
      END;
    ELSE
      VAR
        i16  := MSIR.TI (16);
        p1   := MSIR.BuildPtrAdd (b, "", base, byteStart + 1);
        b1   := MSIR.BuildLoad   (b, "", MSIR.TI (8), p1);
        b0w  := MSIR.BuildZExt   (b, "", b0, i16);
        b1w  := MSIR.BuildZExt   (b, "", b1, i16);
        word := MSIR.BuildIOr    (b, "", ShlBy (b0w, ByteShift (0, 2), i16),
                                         ShlBy (b1w, ByteShift (1, 2), i16));
        sh   := FieldShift (bitInByte, bitWidth, 16);
        mk16 : INTEGER := maskVal;
      BEGIN
        FOR i := 1 TO sh DO mk16 := mk16 * 2 END;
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
                          MSIR.ConstInt (MSIR.TI (16), sh));
          merged   := MSIR.BuildIOr (b, "",
                          MSIR.BuildIAnd (b, "", word, notMask16), shiftedV);
          MSIR.BuildStore (b, ByteAt (merged, ByteShift (0, 2), i16), p0);
          MSIR.BuildStore (b, ByteAt (merged, ByteShift (1, 2), i16), p1);
        END;
      END;
    END;
  END InsertBitField;

(* The right shift that brings the element of eltPack bits at logical bit
   off (a value of type t, known at run time) of an integer of nBits bits,
   loaded from memory, to its low-order bits (FieldShift). *)
PROCEDURE DynFieldShift (off: MSIR.Value;  eltPack, nBits: INTEGER;
                         t: MSIR.T): MSIR.Value =
  BEGIN
    IF BigEndian () THEN
      RETURN MSIR.BuildISub (curBlock, "",
               MSIR.ConstInt (t, nBits - eltPack), off);
    END;
    RETURN off;
  END DynFieldShift;

(* The dynamic (runtime index) variant for packed-element arrays, as
   InsertBitFieldDyn: the element's byte when eltPack divides 8, else the
   whole containerBits container (a multiple of 8, at most 64); otherwise
   NIL.  idx is the element index (biased to 0); base points to the
   ByteArrayFallback. *)
PROCEDURE ExtractBitFieldDyn (base: MSIR.Value;  eltPack: INTEGER;
                               containerBits: INTEGER;
                               idx: MSIR.Value;
                               READONLY v: MSIRBitLoc.Bits): MSIR.Value =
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
        (* shift = idx * eltPack, as DynFieldShift places it *)
        VAR shift := DynFieldShift (MSIR.BuildIMul (b, "", idxW,
                       MSIR.ConstInt (wideT, eltPack)), eltPack, containerBits,
                       wideT);
            shiftedW := MSIR.BuildILShr (b, "", loaded, shift);
        BEGIN
          FOR i := 1 TO eltPack DO maskV := maskV * 2 END;
          maskV := maskV - 1;
          RETURN BitsToValue (
                   MSIR.BuildIAnd (b, "", shiftedW, MSIR.ConstInt (wideT, maskV)),
                   containerBits, eltPack, v);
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
            bitInByteW := DynFieldShift (MSIR.BuildIMul (b, "",
                              MSIR.BuildIAnd (b, "", idxW, modMask),
                              MSIR.ConstInt (intT, eltPack)), eltPack, 8, intT);
            bitInByte8 := MSIR.BuildINarrow (b, "", bitInByteW, i8T);
            shifted    := MSIR.BuildILShr (b, "", loaded, bitInByte8);
            maskVal    : INTEGER := 1;
            extracted  : MSIR.Value;
        BEGIN
          FOR i := 1 TO eltPack DO maskVal := maskVal * 2 END;
          maskVal := maskVal - 1;   (* (1 << eltPack) - 1 *)
          extracted := MSIR.BuildIAnd (b, "", shifted,
                           MSIR.ConstInt (i8T, maskVal));
          RETURN BitsToValue (extracted, 8, eltPack, v);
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
        VAR shift   := DynFieldShift (MSIR.BuildIMul (b, "", idxW,
                         MSIR.ConstInt (wideT, eltPack)), eltPack, containerBits,
                         wideT);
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
            bitInByteW := DynFieldShift (MSIR.BuildIMul (b, "",
                              MSIR.BuildIAnd (b, "", idxW, modMask),
                              MSIR.ConstInt (intT, eltPack)), eltPack, 8, intT);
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

(*EXPORTED*)
PROCEDURE NarrowUnit (VAR loc: MSIRBitLoc.T) =
  VAR half: INTEGER;
  BEGIN
    IF loc.idx # NIL THEN loc.unit := 0 END;
    IF loc.width <= 0 THEN RETURN END;
    WHILE loc.unit > Target.Byte DO
      half := loc.unit DIV 2;
      IF loc.bitOff DIV half # (loc.bitOff + loc.width - 1) DIV half THEN
        RETURN;
      END;
      loc.unit := half;
    END;
  END NarrowUnit;

(* The address of the unit that loc's field is in, and the shift that brings
   the field to the unit's low bits. *)
PROCEDURE UnitAt (READONLY loc: MSIRBitLoc.T;  VAR shift: INTEGER): MSIR.Value =
  VAR rel := loc.bitOff MOD loc.unit;
  BEGIN
    <*ASSERT loc.idx = NIL AND rel + loc.width <= loc.unit*>
    shift := FieldShift (rel, loc.width, loc.unit);
    RETURN MSIR.BuildPtrAdd (curBlock, "", loc.base,
                             (loc.bitOff - rel) DIV Target.Byte);
  END UnitAt;

PROCEDURE ExtractUnit (READONLY loc: MSIRBitLoc.T;
                       READONLY v: MSIRBitLoc.Bits): MSIR.Value =
  VAR
    b     := curBlock;
    t     := MSIR.TI (loc.unit);
    shift : INTEGER;
    at    := UnitAt (loc, shift);
    bits  := MSIR.BuildLoad (b, "", t, at);
  BEGIN
    IF shift # 0 THEN
      bits := MSIR.BuildILShr (b, "", bits, MSIR.ConstInt (t, shift));
    END;
    IF shift + loc.width < loc.unit THEN
      bits := MSIR.BuildIAnd (b, "", bits, UnitMask (loc.unit, loc.width));
    END;
    RETURN BitsToValue (bits, loc.unit, loc.width, v);
  END ExtractUnit;

PROCEDURE InsertUnit (READONLY loc: MSIRBitLoc.T;  rhs: MSIR.Value) =
  VAR
    b     := curBlock;
    t     := MSIR.TI (loc.unit);
    shift : INTEGER;
    at    := UnitAt (loc, shift);
    val   := RhsBits (rhs, loc.width);
    bits  := MSIR.BitWidth (MSIR.ValueType (val));
    mask, old: MSIR.Value;
  BEGIN
    IF bits > loc.unit THEN
      val := MSIR.BuildINarrow (b, "", val, t);
    ELSIF bits < loc.unit THEN
      val := MSIR.BuildZExt (b, "", val, t);
    ELSIF NOT MSIR.Equal (MSIR.ValueType (val), t) THEN
      val := MSIR.RetypeValue (val, t);
    END;
    IF loc.width < loc.unit THEN
      (* only the field's bits: a negative value is all ones above them *)
      mask := UnitMask (loc.unit, loc.width);
      val  := MSIR.BuildIAnd (b, "", val, mask);
      IF shift # 0 THEN
        val  := MSIR.BuildIShl (b, "", val, MSIR.ConstInt (t, shift));
        mask := MSIR.BuildIShl (b, "", mask, MSIR.ConstInt (t, shift));
      END;
      old := MSIR.BuildLoad (b, "", t, at);
      val := MSIR.BuildIOr (b, "",
               MSIR.BuildIAnd (b, "", old,
                 MSIR.BuildIXor (b, "", mask, MSIR.ConstInt (t, -1))),
               val);
    END;
    MSIR.BuildStore (b, val, at);
  END InsertUnit;

(* An integer of unit bits whose low width bits are ones. *)
PROCEDURE UnitMask (unit, width: INTEGER): MSIR.Value =
  VAR t := MSIR.TI (unit);
  BEGIN
    RETURN MSIR.BuildILShr (curBlock, "", MSIR.ConstInt (t, -1),
                            MSIR.ConstInt (t, unit - width));
  END UnitMask;

PROCEDURE ExtractBitLoc (READONLY loc: MSIRBitLoc.T;
                         READONLY v: MSIRBitLoc.Bits): MSIR.Value =
  VAR at: MSIR.Value;
  BEGIN
    IF loc.width > 64 THEN
      IF loc.idx = NIL THEN
        RETURN ExtractWide (loc.base, NIL, loc.bitOff, loc.width, v);
      ELSIF ByteStride (loc, at) THEN
        RETURN ExtractWide (at, NIL, loc.bitOff, loc.width, v);
      ELSE
        RETURN ExtractWide (loc.base, BitPosition (loc), 0, loc.width, v);
      END;
    ELSIF loc.unit # 0 THEN
      RETURN ExtractUnit (loc, v);
    ELSIF loc.idx = NIL THEN
      RETURN ExtractBitField (loc.base, loc.bitOff, loc.width, v);
    ELSIF IsElementLoc (loc) THEN
      RETURN ExtractBitFieldDyn (loc.base, loc.width, loc.containerBits,
                                 loc.idx, v);
    ELSIF ByteStride (loc, at) THEN
      RETURN ExtractBitField (at, loc.bitOff, loc.width, v);
    ELSE
      RETURN ExtractBitsAt (loc.base, BitPosition (loc), loc.width, v);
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
    ELSIF loc.unit # 0 THEN
      InsertUnit (loc, rhs);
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

PROCEDURE AtomicUnword (b: MSIR.Block;  old: MSIR.Value;
                        elemT, zt: MSIR.T): MSIR.Value =
  BEGIN
    IF IsAddressKind (elemT) THEN
      IF MSIR.Equal (MSIR.ValueType (old), elemT) THEN RETURN old END;
      IF IsAddressKind (MSIR.ValueType (old)) THEN
        RETURN MSIR.RetypeValue (old, elemT);
      END;
      RETURN MSIR.BuildConvert (b, "", old, elemT);
    END;
    RETURN CoerceToMSIR (b, old, zt);
  END AtomicUnword;

PROCEDURE IsAddressKind (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIR.Kind (t) IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot };
  END IsAddressKind;

BEGIN
END MSIRBuilder.
