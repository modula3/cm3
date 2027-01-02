(* MSIRToLLVM; the interface has the overview.  Sections, in order:
   module state and per-module tables; symbol mangling (LLSymbol); types,
   alignment, constants and operand printing; the GC read and write
   barriers (D30); floor DIV and MOD, open-array element addresses; set
   ops and EmitInsn (one CASE over Op); blocks, extern collection and
   parameter lists; DWARF debug info; procs, globals and declares; TEXT
   literals and constant arrays; RT0 field tables, the D24 layout check,
   typecells and link procedures; type links; full_rev and the module gc
   map; the binder, ModuleInfo, import chain, proc_info and the
   constant-global constructor; module-level scans, TYPECASE tables, and
   the Module driver. *)

MODULE MSIRToLLVM;

IMPORT RTParams, OSError;
IMPORT MSIR, Wr, Fmt, Thread, Text, RefSeq, TextWr, Word;
IMPORT Target, TFloat, TInt, TWord, M3RT, Process, MSIREH, MSIRRuntime, MSIROnce, MSIRPrinter;
IMPORT MSIRCAbi, MSIRLayout;
<*FATAL Thread.Alerted, Wr.Failure*>

(* RT0.RefHeader's fields, read and written in the header word: at their
   M3RT offsets, placed in the word by M3RT.RH_shift (D24). *)
PROCEDURE RH_mask (offset, size: INTEGER): INTEGER =
  BEGIN
    RETURN Word.Shift (1, M3RT.RH_shift (offset, size));
  END RH_mask;

(* TEXT is always typecode 1: it is the first type registered at runtime. *)
CONST TEXT_typecode = M3RT.TEXT_typecode;

(*----------------------------------------------------- module-level state *)

TYPE TCEntry = REF RECORD
  name : TEXT;                   (* "@tc.table.N" *)
  uids : REF ARRAY OF INTEGER;   (* type UIDs; last entry is 0 (ELSE) *)
END;

(*------------------------------------------------------ debug info state *)

CONST MaxDbgFiles    = 64;
CONST MaxDbgEntries  = 2048;
CONST MaxDbgVars     = 4096;
CONST MaxDbgLocs     = 16384;
CONST MaxDbgTypes    = 1024;
CONST MaxDbgChildren = 8192;
CONST NBT            = 9;    (* number of fixed DIBasicType nodes emitted *)

TYPE DbgFileEntry = RECORD name: TEXT; metaIdx: INTEGER END;
TYPE DbgLocEntry  = RECORD spIdx, line, metaIdx: INTEGER END;
TYPE DbgEntry     = RECORD
  proc:    MSIR.Proc;
  metaIdx: INTEGER;    (* !DISubprogram index *)
  locIdx:  INTEGER;    (* !DILocation(line:0, scope:subprogram) index *)
END;
TYPE DbgVarEntry  = RECORD
  allocaVal:   MSIR.Value;  (* alloca result or (isParam) param value *)
  varName:     TEXT;        (* display name (stripped of % and .slot) *)
  spIdx:       INTEGER;     (* DISubprogram metadata index for scope *)
  fileIdx:     INTEGER;     (* DIFile metadata index *)
  line:        INTEGER;     (* declaration line *)
  typeMetaIdx: INTEGER;     (* DWARF type metadata index (-1 to skip) *)
  metaIdx:     INTEGER;     (* !DILocalVariable metadata index *)
  isParam:     BOOLEAN;     (* TRUE => allocaVal is a param value, not alloca *)
  byValue:     BOOLEAN := FALSE;  (* ... the variable's value, not its address *)
  argNo:       INTEGER;     (* > 0: a formal parameter's 1-based number *)
  artificial:  BOOLEAN;     (* the hidden result parameter *)
END;
(* Phase 4: composite type (Struct / FixedArray) DWARF nodes. *)
TYPE DbgTypeEntry = RECORD
  msirType:      MSIR.T;    (* pointer identity key *)
  metaIdx:       INTEGER;   (* !DICompositeType node index *)
  elemsTupleIdx: INTEGER;   (* !{child1, child2, ...} tuple node index *)
  baseTypeRef:   INTEGER;   (* FixedArray: element type metaIdx; Struct: -1 *)
  kind:          INTEGER;   (* 0 = Struct, 1 = FixedArray, 2 = Enum,
                               3 = open-array dope, 4 = object body,
                               5 = object pointer; from an MSIR.DbgT also
                               6 = basic, 7 = typedef, 8 = pointer,
                               9 = procedure pointer, 10 = open array *)
  dbg:           MSIR.DbgT; (* the debug type an entry was built from, or NIL *)
  name:          TEXT;      (* its name, overriding the MSIR type's *)
  enc:           TEXT;      (* kind 6: the DW_ATE_ encoding *)
  annIdx:        INTEGER;   (* the annotations tuple (m3.uid), or -1 *)
  childBase:     INTEGER;   (* first index in dbgChildren[] *)
  childCount:    INTEGER;
  totalBits:     INTEGER;   (* total size in bits *)
END;
TYPE DbgChildEntry = RECORD
  kind:    INTEGER;      (* 0 = DW_TAG_member, 1 = DISubrange, 2 = DIEnumerator *)
  (* member (kind=0): *)
  name:    TEXT;
  typeRef: INTEGER;      (* base type metadata index *)
  size:    INTEGER;      (* field size in bits *)
  offset:  INTEGER;      (* field bit offset in containing struct *)
  (* subrange (kind=1): *)
  count:   INTEGER;      (* FixedArray element count *)
  (* offset field (shared with kind=0) stores lowerBound for kind=1 *)
  (* enumerator (kind=2): *)
  value:   INTEGER;      (* ordinal value *)
  (* shared: *)
  metaIdx: INTEGER;
  bitField: BOOLEAN;     (* member narrower than its type: a bit field;
                            enumerator: a set's element, value its bit *)
END;

VAR
  dbgFiles:      REF ARRAY OF DbgFileEntry := NEW(REF ARRAY OF DbgFileEntry, MaxDbgFiles);
  dbgFileN:      INTEGER := 0;
  dbgEntries:    REF ARRAY OF DbgEntry := NEW(REF ARRAY OF DbgEntry, MaxDbgEntries);
  dbgEntryN:     INTEGER := 0;
  dbgVars:       REF ARRAY OF DbgVarEntry := NEW(REF ARRAY OF DbgVarEntry, MaxDbgVars);
  dbgVarN:       INTEGER := 0;
  dbgLocs:       REF ARRAY OF DbgLocEntry := NEW(REF ARRAY OF DbgLocEntry, MaxDbgLocs);
  dbgLocN:       INTEGER := 0;
  dbgTypes:      REF ARRAY OF DbgTypeEntry := NEW(REF ARRAY OF DbgTypeEntry, MaxDbgTypes);
  dbgTypeN:      INTEGER := 0;
  dbgChildren:   REF ARRAY OF DbgChildEntry := NEW(REF ARRAY OF DbgChildEntry, MaxDbgChildren);
  dbgChildN:     INTEGER := 0;
  dbgEnabled:    BOOLEAN := FALSE;
  curDbgLocIdx:  INTEGER := -1;    (* line:0 loc index for current proc *)
  dbgWaiting:    RefSeq.T := NIL;  (* the allocas that start the procedure, the
                                      last first, until they are declared *)
  dbgPrologueEnd: INTEGER := -1;   (* the last insn to store a parameter *)
  inDbgPrologue: BOOLEAN := FALSE; (* before it: no line of the source, so that
                                      a breakpoint on the procedure follows *)
  curEmitProc:   MSIR.Proc := NIL; (* proc being emitted — per-insn !dbg lookup *)
  (* pre-computed metadata indices set by BuildDebugInfo: *)
  dbgNsIdx:      INTEGER := -1;    (* DINamespace *)
  dbgNlIdx:      INTEGER := -1;    (* null-list !{null} *)
  dbgStIdx:      INTEGER := -1;    (* shared DISubroutineType *)
  dbgBtBase:     INTEGER := -1;    (* first DIBasicType (slots 0..NBT-1) *)
  (* the module's retained types (MSIR.ModuleRetainedDbgType): *)
  dbgRetained:   REF ARRAY OF INTEGER := NIL;  (* their metadata indices *)
  dbgRetainedN:  INTEGER := 0;
  dbgRetainedIdx: INTEGER := -1;   (* the tuple of them, or -1 *)
  (* the module's global variables (MSIR.ModuleDbgGlobal): *)
  dbgGlobals:    REF ARRAY OF DbgGlobalEntry := NIL;
  dbgGlobalN:    INTEGER := 0;
  dbgGlobalsIdx: INTEGER := -1;    (* the tuple of their expressions, or -1 *)

TYPE
  DbgGlobalEntry = RECORD
    name, sym: TEXT;
    line, byteOff, typeRef: INTEGER;
    gveIdx: INTEGER;                (* DIGlobalVariableExpression; +1 the variable *)
  END;

VAR
  auxN:          INTEGER     := 0;
  bigCopies:     RefSeq.T    := NIL;   (* the current procedure's loads that
                                          their stores do (FindBigCopies) *)
  cSigs:         REF ARRAY OF CSig := NIL;  (* CSigOf's, per module *)
  cSigN:         INTEGER     := 0;
  tcN:           INTEGER     := 0;   (* module-level counter for TYPECASE tables *)
  caseN:           INTEGER     := 0;   (* module-level counter for CASE instructions *)
  curEmitModule: MSIR.Module := NIL;
  pendingTC:     RefSeq.T    := NIL;   (* TCEntry list, built during EmitInsn *)
  pendingBlockMaps: RefSeq.T := NIL;   (* gc.load_block maps (GcMapBytes),
                                          @__m3_blockmap.<index> *)
  tbaaNodes:     RefSeq.T    := NIL;   (* TbaaNode: the nodes used so far *)
  tbaaUsed:      BOOLEAN     := FALSE; (* any access tagged *)

(*------------------------------------------------ alias information (O25) *)

(* MSIR's typing of memory (MSIR.ModuleTypedMemory) as LLVM TBAA, a tree
   of scalar type nodes under one root for Modula-3:

     "Modula-3 TBAA"
       "any reference"           every reference-valued slot's class
         "ref 0x<uid>"           a reference type's slots (MSIR.SlotKind.Ref)
           "0x<uid>.<index>"     a field of that reference type
         "0x<uid>.<index>"       a field of an AnyRef type
       "0x<uid>.<index>"         a field that holds no reference

   LLVM takes two accesses to alias when one's node is the other's or an
   ancestor of it.  So accesses to different fields don't alias, nor do
   slots of different reference types; a field holding a REF T may alias a
   REF T element; and "any reference", which no access uses yet (it is for
   code compiled once for every instance of a generic, O25), would alias
   every reference.  The reference types under "any reference" are flat,
   not a subtype tree: safe code never reaches one slot as two reference
   types.  A field is named by its declaring type's GlobalUID and its
   index there, a reference type by its GlobalUID, and a field's parent
   depends on its type alone, so every module builds the same nodes.

   A load or store is tagged when its address is a field.addr of a field
   that is scalar (a record or array field holds other fields and
   elements, reached through addresses of their own), which the access
   covers exactly, in a container the module does not pun; or an element
   address whose slot holds a reference (MSIR.SetAddrSlot, which leaves a
   punned slot unsaid).  Every other access has no tag, and so may alias
   anything, as do all accesses in a module whose memory is not typed.
   The nodes are numbered from TbaaBase, past any debug metadata. *)

CONST
  TbaaBase   = 1073741824;      (* the root *)
  TbaaAny    = TbaaBase + 1;    (* "any reference" *)
  TbaaAnyTag = TbaaBase + 2;    (* its tag; node k's node and tag follow *)

(* A node below the root: a reference type's (isField FALSE: uid) or a
   field's (uid, index; parent its parent node's number). *)
TYPE TbaaNode = REF RECORD isField: BOOLEAN;  uid, index, parent: INTEGER END;

PROCEDURE IsPtrKind(k: MSIR.TypeKind): BOOLEAN =
  BEGIN
    RETURN k IN SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef,
                                      MSIR.TypeKind.GcSlot, MSIR.TypeKind.Object};
  END IsPtrKind;

(* The number of the node described (parent is ignored for a reference
   type's), made if new. *)
PROCEDURE TbaaNodeNo(isField: BOOLEAN;  uid, index, parent: INTEGER): INTEGER =
  VAR n: TbaaNode;
  BEGIN
    IF tbaaNodes = NIL THEN tbaaNodes := NEW(RefSeq.T).init() END;
    FOR k := 0 TO tbaaNodes.size() - 1 DO
      n := tbaaNodes.get(k);
      IF n.isField = isField AND n.uid = uid
         AND (NOT isField OR n.index = index) THEN
        RETURN TbaaAnyTag + 2 * k + 1;
      END;
    END;
    IF NOT isField THEN parent := TbaaAny END;
    tbaaNodes.addhi(NEW(TbaaNode, isField := isField, uid := uid,
                        index := index, parent := parent));
    RETURN TbaaAnyTag + 2 * (tbaaNodes.size() - 1) + 1;
  END TbaaNodeNo;

(* The node for slots of i's class (MSIR.InsnSlotKind), or the root. *)
PROCEDURE TbaaSlotNode(i: MSIR.Insn): INTEGER =
  BEGIN
    CASE MSIR.InsnSlotKind(i) OF
    | MSIR.SlotKind.None   => RETURN TbaaBase;
    | MSIR.SlotKind.AnyRef => RETURN TbaaAny;
    | MSIR.SlotKind.Ref    => RETURN TbaaNodeNo(FALSE, MSIR.InsnSlotUid(i), 0, 0);
    END;
  END TbaaSlotNode;

(* The TBAA tag of an access of type accessT through addr, or -1 for none. *)
PROCEDURE TbaaTag(addr: MSIR.Value;  accessT: MSIR.T): INTEGER =
  VAR di: MSIR.Insn;  ft: MSIR.T;  uid, node: INTEGER;
      fk, ak: MSIR.TypeKind;
  BEGIN
    IF curEmitModule = NIL OR NOT MSIR.ModuleTypedMemory(curEmitModule)
       OR addr = NIL OR accessT = NIL THEN
      RETURN -1;
    END;
    di := MSIR.ValueDefInsn(addr);
    IF di = NIL THEN RETURN -1 END;
    ak := MSIR.Kind(accessT);
    CASE MSIR.InsnOp(di) OF
    | MSIR.Op.FieldAddr =>
        uid := MSIR.InsnTypeUid(di);
        IF uid = 0 OR MSIR.ModuleIsPunned(curEmitModule, uid) THEN RETURN -1 END;
        ft := MSIR.InsnTargetType(di);
        IF ft = NIL THEN RETURN -1 END;
        fk := MSIR.Kind(ft);
        IF IsPtrKind(fk) OR IsPtrKind(ak) THEN
          IF NOT (IsPtrKind(fk) AND IsPtrKind(ak)) THEN RETURN -1 END;
        ELSIF MSIR.BitWidth(ft) <= 0
              OR MSIR.BitWidth(ft) # MSIR.BitWidth(accessT) THEN
          RETURN -1;  (* not a scalar field, or not all of it *)
        END;
        node := TbaaNodeNo(TRUE, uid, MSIR.InsnFieldIndex(di), TbaaSlotNode(di));
    | MSIR.Op.ArrayElemAddr, MSIR.Op.OpenArrayElemAddr =>
        IF NOT IsPtrKind(ak) THEN RETURN -1 END;
        CASE MSIR.InsnSlotKind(di) OF
        | MSIR.SlotKind.None   => RETURN -1;
        | MSIR.SlotKind.AnyRef => RETURN TbaaAnyTag;
        | MSIR.SlotKind.Ref    => node := TbaaSlotNode(di);
        END;
    ELSE
        RETURN -1;
    END;
    tbaaUsed := TRUE;
    RETURN node + 1;
  END TbaaTag;

PROCEDURE PutTbaa(wr: Wr.T;  addr: MSIR.Value;  accessT: MSIR.T) =
  VAR tag := TbaaTag(addr, accessT);
  BEGIN
    IF tag >= 0 THEN tbaaUsed := TRUE;  Wr.PutText(wr, ", !tbaa !" & Fmt.Int(tag)) END;
  END PutTbaa;

PROCEDURE TbaaText(addr: MSIR.Value;  accessT: MSIR.T): TEXT =
  VAR tw := TextWr.New();
  BEGIN
    PutTbaa(tw, addr, accessT);
    RETURN TextWr.ToText(tw);
  END TbaaText;

PROCEDURE EmitTbaaMetadata(wr: Wr.T) =
  VAR n: TbaaNode;  name: TEXT;  no: INTEGER;
  BEGIN
    IF NOT tbaaUsed THEN tbaaNodes := NIL;  RETURN END;
    Wr.PutText(wr, "\n; Modula-3 alias information (O25)\n");
    Wr.PutText(wr, "!" & Fmt.Int(TbaaBase) & " = !{!\"Modula-3 TBAA\"}\n");
    Wr.PutText(wr, "!" & Fmt.Int(TbaaAny) & " = !{!\"any reference\", !"
                   & Fmt.Int(TbaaBase) & ", i64 0}\n");
    Wr.PutText(wr, "!" & Fmt.Int(TbaaAnyTag) & " = !{!" & Fmt.Int(TbaaAny)
                   & ", !" & Fmt.Int(TbaaAny) & ", i64 0}\n");
    IF tbaaNodes # NIL THEN
      FOR k := 0 TO tbaaNodes.size() - 1 DO
        n := tbaaNodes.get(k);
        no := TbaaAnyTag + 2 * k + 1;
        IF n.isField THEN
          name := "0x" & Fmt.Unsigned(Word.And(n.uid, 16_FFFFFFFF)) & "."
                  & Fmt.Int(n.index);
        ELSE
          name := "ref 0x" & Fmt.Unsigned(Word.And(n.uid, 16_FFFFFFFF));
        END;
        Wr.PutText(wr, "!" & Fmt.Int(no) & " = !{!\"" & name & "\", !"
                       & Fmt.Int(n.parent) & ", i64 0}\n");
        Wr.PutText(wr, "!" & Fmt.Int(no + 1) & " = !{!" & Fmt.Int(no) & ", !"
                       & Fmt.Int(no) & ", i64 0}\n");
      END;
    END;
    tbaaNodes := NIL;  tbaaUsed := FALSE;
  END EmitTbaaMetadata;

(*------------------------------------------------------ auxiliary naming *)

(* The debug tables grow as a module needs: the RoomFor procedures make
   room for one more entry, so a large module's debug info is complete. *)

PROCEDURE RoomForFile(): BOOLEAN =
  BEGIN
    IF dbgFileN >= NUMBER(dbgFiles^) THEN
      VAR new := NEW(REF ARRAY OF DbgFileEntry, 2 * NUMBER(dbgFiles^));
      BEGIN
        SUBARRAY(new^, 0, NUMBER(dbgFiles^)) := dbgFiles^;
        dbgFiles := new;
      END;
    END;
    RETURN TRUE;
  END RoomForFile;

PROCEDURE RoomForEntry(): BOOLEAN =
  BEGIN
    IF dbgEntryN >= NUMBER(dbgEntries^) THEN
      VAR new := NEW(REF ARRAY OF DbgEntry, 2 * NUMBER(dbgEntries^));
      BEGIN
        SUBARRAY(new^, 0, NUMBER(dbgEntries^)) := dbgEntries^;
        dbgEntries := new;
      END;
    END;
    RETURN TRUE;
  END RoomForEntry;

PROCEDURE RoomForVar(): BOOLEAN =
  BEGIN
    IF dbgVarN >= NUMBER(dbgVars^) THEN
      VAR new := NEW(REF ARRAY OF DbgVarEntry, 2 * NUMBER(dbgVars^));
      BEGIN
        SUBARRAY(new^, 0, NUMBER(dbgVars^)) := dbgVars^;
        dbgVars := new;
      END;
    END;
    RETURN TRUE;
  END RoomForVar;

PROCEDURE RoomForLoc(): BOOLEAN =
  BEGIN
    IF dbgLocN >= NUMBER(dbgLocs^) THEN
      VAR new := NEW(REF ARRAY OF DbgLocEntry, 2 * NUMBER(dbgLocs^));
      BEGIN
        SUBARRAY(new^, 0, NUMBER(dbgLocs^)) := dbgLocs^;
        dbgLocs := new;
      END;
    END;
    RETURN TRUE;
  END RoomForLoc;

PROCEDURE RoomForType(): BOOLEAN =
  BEGIN
    IF dbgTypeN >= NUMBER(dbgTypes^) THEN
      VAR old := NUMBER(dbgTypes^);
          new := NEW(REF ARRAY OF DbgTypeEntry, 2 * old);
      BEGIN
        SUBARRAY(new^, 0, old) := dbgTypes^;
        (* As BuildDebugInfo clears the table: the older builders set only
           their own fields, and a zero annIdx would claim an annotation. *)
        FOR k := old TO LAST(new^) DO
          new[k].dbg := NIL;  new[k].name := NIL;  new[k].enc := NIL;
          new[k].annIdx := -1;
        END;
        dbgTypes := new;
      END;
    END;
    RETURN TRUE;
  END RoomForType;

PROCEDURE RoomForChild(): BOOLEAN =
  BEGIN
    IF dbgChildN >= NUMBER(dbgChildren^) THEN
      VAR new := NEW(REF ARRAY OF DbgChildEntry, 2 * NUMBER(dbgChildren^));
      BEGIN
        SUBARRAY(new^, 0, NUMBER(dbgChildren^)) := dbgChildren^;
        dbgChildren := new;
      END;
    END;
    RETURN TRUE;
  END RoomForChild;

PROCEDURE NewAux(): TEXT =
  BEGIN INC(auxN); RETURN "%__ll" & Fmt.Int(auxN) END NewAux;

(* The LLVM symbol of a runtime hook proc, bound by MSIREmit from RunTyme
   (MSIR.SetModuleRtHook), so the name comes from the compiler's view of
   RTHooks.  Module refuses a module with an unbound hook it needs. *)
PROCEDURE LLHookName(p: MSIR.Proc): TEXT =
  BEGIN
    <* ASSERT p # NIL *>  (* Module checked MSIRRuntime.Unbound *)
    RETURN LLSymbol(p);
  END LLHookName;

(* Render an MSIR type as TEXT (for use in alias declarations etc.) *)
PROCEDURE LLTypeStr(t: MSIR.T): TEXT =
  VAR wr := TextWr.New();
  BEGIN
    LLType(wr, t);
    RETURN TextWr.ToText(wr);
  END LLTypeStr;

(* Capture LLOpVal(v) as a TEXT for use in barrier string templates. *)
PROCEDURE LLOpValStr(v: MSIR.Value): TEXT =
  VAR wr2 := TextWr.New();
  BEGIN
    LLOpVal(wr2, v);
    RETURN TextWr.ToText(wr2);
  END LLOpValStr;

(*------------------------------------------------------ symbol mangling *)

(* LLVM symbol name for a procedure, as every lowering names it. *)
PROCEDURE LLSymbol(p: MSIR.Proc): TEXT =
  BEGIN
    RETURN MSIRLayout.ProcSymbol(curEmitModule, p);
  END LLSymbol;

(*------------------------------------------------------- type emission *)

(* A multi-word set in memory (a struct field or array element): an array
   of words, aligned as M3 aligns it.  As an iN LLVM aligns it as its
   largest integer type (16 bytes on AArch64 and x86-64), which moves the
   field and grows the struct, so LLVM's layout disagrees with the byte
   offsets everything else uses (p342).  Values stay iN: loads and stores
   name their type and alignment.

   An integer of three, five, six or seven bytes (a field BITS 24 FOR ...)
   is likewise an array, of its bytes, at any byte: as an iN LLVM rounds
   its size up to a power of two and aligns it so. *)
PROCEDURE WideUnit(t: MSIR.T): INTEGER =
  BEGIN
    IF MSIR.BitWidth(t) <= Target.Integer.size
      THEN RETURN 8;
      ELSE RETURN Target.Integer.size;
    END;
  END WideUnit;

PROCEDURE WideWords(t: MSIR.T): INTEGER =
  VAR u := WideUnit(t);
  BEGIN
    RETURN (MSIR.BitWidth(t) + u - 1) DIV u;
  END WideWords;

PROCEDURE LLMemType(wr: Wr.T;  t: MSIR.T) =
  BEGIN
    IF t # NIL AND MSIR.Kind(t) = MSIR.TypeKind.IWide THEN
      Wr.PutText(wr, "[" & Fmt.Int(WideWords(t)) & " x i"
                     & Fmt.Int(WideUnit(t)) & "]");
    ELSE
      LLType(wr, t);
    END;
  END LLMemType;

(* "[k x iW] [iW w0, ...]": the wide constant v of type t in its memory
   form; v is a ConstInt or its words (a ConstAggArray).  A set's words
   come in Modula-3's order, element 0 in word 0, on either byte order; an
   odd-width integer's bytes in the target's (MSIRLayout.OddIntShift), as
   a load of its iN reads them. *)
PROCEDURE LLWideMem(wr: Wr.T;  t: MSIR.T;  v: MSIR.Value) =
  VAR n := WideWords(t);  ws := WideUnit(t);
      it := "i" & Fmt.Int(ws);  w: Target.Int;  x: INTEGER;
  BEGIN
    LLMemType(wr, t);
    Wr.PutText(wr, " [");
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN Wr.PutText(wr, ", ") END;
      Wr.PutText(wr, it & " ");
      IF MSIR.GetValueKind(v) = MSIR.ValueKind.ConstAggArray THEN
        IF k < MSIR.GetConstStructFieldCount(v) THEN
          w := MSIR.GetTIntVal(MSIR.GetConstStructField(v, k));
        ELSE
          w := TInt.Zero;
        END;
      ELSIF ws < Target.Integer.size THEN
        EVAL TWord.Extract(MSIR.GetTIntVal(v), MSIRLayout.OddIntShift(k, n),
                           ws, w);
      ELSE
        EVAL TWord.Extract(MSIR.GetTIntVal(v), k * ws, ws, w);
      END;
      (* the word's bits, as a signed iW literal; a byte's, as they are *)
      VAR lo, hi: Target.Int;  ok: BOOLEAN;
      BEGIN
        IF ws < Target.Integer.size THEN
          EVAL TWord.Extract(w, 0, ws, lo);
          ok := TInt.ToInt(lo, x);  <* ASSERT ok *>
        ELSE
          EVAL TWord.Extract(w, 0, ws - 1, lo);
          EVAL TWord.Extract(w, ws - 1, 1, hi);
          ok := TInt.ToInt(lo, x);  <* ASSERT ok *>
          IF NOT TInt.EQ(hi, TInt.Zero) THEN x := x + FIRST(INTEGER) END;
        END;
        Wr.PutText(wr, Fmt.Int(x));
      END;
    END;
    Wr.PutText(wr, "]");
  END LLWideMem;

(* A CASE label range too wide for LLVM's switch to list: tested by compares. *)
PROCEDURE IsWide(READONLY cs: MSIR.CaseLabel): BOOLEAN =
  CONST Wide = 64;
  BEGIN
    (* hi - lo wraps for a range wider than half of INTEGER's *)
    RETURN cs.hi - cs.lo >= Wide OR cs.hi - cs.lo < 0;
  END IsWide;

PROCEDURE LLTypeText(t: MSIR.T): TEXT =
  VAR tw := TextWr.New();
  BEGIN
    LLType(tw, t);
    RETURN TextWr.ToText(tw);
  END LLTypeText;

PROCEDURE LLType(wr: Wr.T;  t: MSIR.T) =
  BEGIN
    IF t = NIL THEN Wr.PutText(wr, "void"); RETURN END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.Void   => Wr.PutText(wr, "void");
    | MSIR.TypeKind.I1     => Wr.PutText(wr, "i1");
    | MSIR.TypeKind.I8     => Wr.PutText(wr, "i8");
    | MSIR.TypeKind.I16    => Wr.PutText(wr, "i16");
    | MSIR.TypeKind.I32    => Wr.PutText(wr, "i32");
    | MSIR.TypeKind.I64    => Wr.PutText(wr, "i64");
    | MSIR.TypeKind.IWide  =>
        Wr.PutText(wr, "i");
        Wr.PutText(wr, Fmt.Int(MSIR.BitWidth(t)));
    | MSIR.TypeKind.W8     => Wr.PutText(wr, "i8");
    | MSIR.TypeKind.W16    => Wr.PutText(wr, "i16");
    | MSIR.TypeKind.W32    => Wr.PutText(wr, "i32");
    | MSIR.TypeKind.W64    => Wr.PutText(wr, "i64");
    | MSIR.TypeKind.F32    => Wr.PutText(wr, "float");
    | MSIR.TypeKind.F64    => Wr.PutText(wr, "double");
    | MSIR.TypeKind.F128   => Wr.PutText(wr, "fp128");
    | MSIR.TypeKind.Ptr,
      MSIR.TypeKind.GcRef,
      MSIR.TypeKind.GcSlot => Wr.PutText(wr, "ptr");
    | MSIR.TypeKind.Struct =>
        Wr.PutText(wr, "{ ");
        FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
          IF i > 0 THEN Wr.PutText(wr, ", ") END;
          LLMemType(wr, MSIR.StructField(t, i).type);
        END;
        Wr.PutText(wr, " }");
    | MSIR.TypeKind.Object =>
        Wr.PutText(wr, "ptr");  (* opaque in LLVM v0 *)
    | MSIR.TypeKind.OpenArray =>
        Wr.PutText(wr, "{ ptr");
        FOR k := 0 TO MSIR.OpenArrayRank(t) - 1 DO
          Wr.PutText(wr, ", i" & Fmt.Int(Target.Integer.size));
        END;
        Wr.PutText(wr, " }");
    | MSIR.TypeKind.FixedArray =>
        Wr.PutText(wr, "[");
        Wr.PutText(wr, Fmt.Int(MSIR.FixedArrayLen(t)));
        Wr.PutText(wr, " x ");
        LLMemType(wr, MSIR.FixedArrayElt(t));
        Wr.PutText(wr, "]");
    | MSIR.TypeKind.Enum =>
        Wr.PutText(wr, "i");
        Wr.PutText(wr, Fmt.Int(MSIR.BitWidth(t)));
    ELSE
        Wr.PutText(wr, "ptr");  (* fallback *)
    END;
  END LLType;

(*------------------------------------------------------- value emission *)

CONST HexDigit = ARRAY [0..15] OF CHAR {
  '0','1','2','3','4','5','6','7','8','9','a','b','c','d','e','f' };

(* Emit a float constant as LLVM hex.
   LLVM always requires 0x + 16 hex chars for any FP type.
   For float (32-bit): 16 hex chars must represent the VALUE as a 64-bit
   IEEE 754 double (widened from float32 — not the raw float bits padded).
   For double (64-bit): 16 hex chars of the native 64-bit IEEE pattern. *)
(* Multi-word sets are IWide integers (i128, i192, ...).  LLVM gives
   them 16-byte ABI alignment, but M3 lays sets out at word alignment, often
   inside a module's ModuleInfo at an 8-mod-16 offset.  Unannotated loads and
   stores then assume 16 and x86_64 emits movaps, which faults on real
   hardware (ARM64 and Rosetta tolerate the misalignment).  State the
   alignment M3 actually guarantees. *)
(* A record or array the front end translated carries M3's alignment, which
   for one LLVM sees as bytes ([N x i8], a packed array, or a record of
   them) exceeds LLVM's own, and the code that accesses it assumes M3's.
   State it on the alloca, never below LLVM's. *)
PROCEDURE LLAllocaAlign(wr: Wr.T;  t: MSIR.T) =
  VAR m3 := MSIR.TypeAlign(t) DIV 8;
  BEGIN
    IF m3 > 1 THEN
      Wr.PutText(wr, ", align " & Fmt.Int(MAX(m3, NaturalAlign(t))));
    END;
  END LLAllocaAlign;

(* LLVM's ABI alignment of t in bytes on the 64-bit ex_stack targets. *)
PROCEDURE NaturalAlign(t: MSIR.T): INTEGER =
  VAR a, bw: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN 1 END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.Struct =>
        a := 1;
        FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
          a := MAX(a, NaturalAlign(MSIR.StructField(t, i).type));
        END;
        RETURN a;
    | MSIR.TypeKind.FixedArray => RETURN NaturalAlign(MSIR.FixedArrayElt(t));
    | MSIR.TypeKind.I1         => RETURN 1;
    | MSIR.TypeKind.F32        => RETURN 4;
    | MSIR.TypeKind.F64        => RETURN 8;
    | MSIR.TypeKind.F128       => RETURN 16;
    ELSE
      bw := MSIR.BitWidth(t);
      IF bw <= 0 THEN RETURN Target.Address.bytes END;  (* pointers etc. *)
      a := 1;
      WHILE a * 8 < bw AND a < 16 DO a := a * 2 END;
      RETURN a;
    END;
  END NaturalAlign;

PROCEDURE LLAlign(wr: Wr.T;  t: MSIR.T) =
  BEGIN
    IF t # NIL AND MSIR.Kind(t) = MSIR.TypeKind.IWide THEN
      IF MSIR.BitWidth(t) <= Target.Integer.size
        THEN Wr.PutText(wr, ", align 1");
        ELSE Wr.PutText(wr, ", align " & Fmt.Int(Target.Word.align DIV 8));
      END;
    END;
  END LLAlign;

(* A set wider than a word is an iN value whose bit i is element i (the
   set ops lower to iN arithmetic), but in memory it is its words, element
   0 in word 0 at the lowest address: so the runtime, C code and CG lay it
   out, and so LLWideMem writes its constants.  On a little-endian target
   an iN in memory is exactly that, and a plain load or store of the iN is
   the conversion.  On a big-endian target an iN's most significant word
   is at the lowest address, so its words are loaded and stored as a
   vector <k x iW> (element j at word j's address), reversed, and cast to
   and from the iN. *)
PROCEDURE WideSetReversed(t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIRLayout.IsWideSet(t) AND Target.endian = Target.Endian.Big;
  END WideSetReversed;

(* The n bytes at addr were just copied there (n < 0: how many isn't known),
   and must be used as they are, not loaded again from where they came
   (MSIROnce): the asm, which is empty, may change them for all LLVM knows. *)
PROCEDURE EmitKeepCopy(wr: Wr.T;  addr: MSIR.Value;  n, locIdx: INTEGER) =
  VAR a := LLOpValStr(addr);  t := "ptr elementtype([" & Fmt.Int(n) & " x i8]) " & a;
  BEGIN
    IF n = 0 THEN RETURN END;
    IF n > 0
      THEN Wr.PutText(wr, "  call void asm \"\", \"=*m,*m\"(" & t & ", " & t
                            & ") nounwind willreturn memory(argmem: readwrite)");
      ELSE Wr.PutText(wr, "  call void asm sideeffect \"\", \"r,~{memory}\"(ptr " & a
                            & ") nounwind willreturn");
    END;
    IF locIdx >= 0 THEN Wr.PutText(wr, ", !dbg !" & Fmt.Int(locIdx)) END;
    Wr.PutText(wr, "\n");
  END EmitKeepCopy;

(* LLVM takes time quadratic in an array's length to split a load or store
   of a whole array into its elements' (InstCombine: 15 s for 100000), and
   leaves that many instructions.  So a record or array of more than
   BigCopy bytes is cleared and copied by llvm.memset and llvm.memmove, as
   C compilers do. *)
CONST BigCopy = 128;

PROCEDURE IsBig(t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN (MSIR.Kind(t) = MSIR.TypeKind.FixedArray
            OR MSIR.Kind(t) = MSIR.TypeKind.Struct)
           AND LLSize(t) > BigCopy;
  END IsBig;

(* The load whose value the store i stores, if i is to do its work. *)
PROCEDURE BigCopyLoad(i: MSIR.Insn): MSIR.Insn =
  VAR v := MSIR.ValueOrigin(MSIR.InsnOperand(i, 0));
  BEGIN
    FOR k := 0 TO bigCopies.size() - 1 DO
      VAR ld: MSIR.Insn := bigCopies.get(k);
      BEGIN
        IF MSIR.ValueOrigin(MSIR.InsnResult(ld)) = v THEN RETURN ld END;
      END;
    END;
    RETURN NIL;
  END BigCopyLoad;

PROCEDURE IsBigCopyLoad(i: MSIR.Insn): BOOLEAN =
  BEGIN
    FOR k := 0 TO bigCopies.size() - 1 DO
      IF bigCopies.get(k) = i THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsBigCopyLoad;

(* Set bigCopies to p's loads of a big value whose one use is a store with
   nothing between them that can write memory or fail. *)
PROCEDURE FindBigCopies(p: MSIR.Proc) =
  VAR cand := NEW(RefSeq.T).init();  b: MSIR.Block;  i, st: MSIR.Insn;
      v: MSIR.Value;  uses: REF ARRAY OF INTEGER;  j: INTEGER;
  BEGIN
    bigCopies := NEW(RefSeq.T).init();
    FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
      b := MSIR.ProcBlock(p, bi);
      FOR k := 0 TO MSIR.BlockInsnCount(b) - 1 DO
        i := MSIR.BlockInsn(b, k);
        IF MSIR.InsnOp(i) = MSIR.Op.Load
           AND IsBig(MSIR.ValueType(MSIR.InsnResult(i))) THEN
          v := MSIR.ValueOrigin(MSIR.InsnResult(i));
          j := k + 1;
          WHILE j < MSIR.BlockInsnCount(b)
                AND (MSIR.InsnOp(MSIR.BlockInsn(b, j)) = MSIR.Op.Load
                     OR MSIR.InsnOp(MSIR.BlockInsn(b, j)) = MSIR.Op.FieldAddr
                     OR MSIR.InsnOp(MSIR.BlockInsn(b, j)) = MSIR.Op.ArrayElemAddr) DO
            INC(j);
          END;
          IF j < MSIR.BlockInsnCount(b) THEN
            st := MSIR.BlockInsn(b, j);
            IF MSIR.InsnOp(st) = MSIR.Op.Store
               AND MSIR.ValueOrigin(MSIR.InsnOperand(st, 0)) = v THEN
              cand.addhi(i);
            END;
          END;
        END;
      END;
    END;
    IF cand.size() = 0 THEN RETURN END;
    uses := NEW(REF ARRAY OF INTEGER, cand.size());
    FOR c := 0 TO LAST(uses^) DO uses[c] := 0 END;
    FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
      b := MSIR.ProcBlock(p, bi);
      FOR k := 0 TO MSIR.BlockInsnCount(b) - 1 DO
        i := MSIR.BlockInsn(b, k);
        FOR u := 0 TO MSIR.InsnUseCount(i) - 1 DO
          v := MSIR.InsnUse(i, u);
          IF v # NIL AND MSIR.ValueType(v) # NIL AND IsBig(MSIR.ValueType(v)) THEN
            v := MSIR.ValueOrigin(v);
            FOR c := 0 TO LAST(uses^) DO
              IF MSIR.ValueOrigin(MSIR.InsnResult(cand.get(c))) = v THEN
                INC(uses[c]);
              END;
            END;
          END;
        END;
      END;
    END;
    FOR c := 0 TO LAST(uses^) DO
      IF uses[c] = 1 THEN bigCopies.addhi(cand.get(c)) END;
    END;
  END FindBigCopies;

PROCEDURE EmitLocSuffix(wr: Wr.T;  locIdx: INTEGER) =
  BEGIN
    IF dbgEnabled AND locIdx >= 0 THEN
      Wr.PutText(wr, ", !dbg !" & Fmt.Int(locIdx));
    END;
    Wr.PutText(wr, "\n");
  END EmitLocSuffix;

(* "<k x iW>" for the wide set type t, and the shufflevector mask that
   reverses its words. *)
PROCEDURE WideSetVec(t: MSIR.T;  VAR mask: TEXT): TEXT =
  VAR k := WideWords(t);  ks := Fmt.Int(k);
  BEGIN
    <* ASSERT k * WideUnit(t) = MSIR.BitWidth(t) *>
    mask := "<" & ks & " x i32> <";
    FOR j := k - 1 TO 0 BY -1 DO
      mask := mask & "i32 " & Fmt.Int(j);
      IF j > 0 THEN mask := mask & ", " END;
    END;
    mask := mask & ">";
    RETURN "<" & ks & " x i" & Fmt.Int(WideUnit(t)) & ">";
  END WideSetVec;

(* res := load of the wide set of type t at addr (WideSetReversed).
   tbaa is the access's !tbaa suffix, or "". *)
PROCEDURE EmitWideSetLoad(wr: Wr.T;  res: TEXT;  t: MSIR.T;
                          addr, tbaa: TEXT) =
  VAR mask: TEXT;  vt := WideSetVec(t, mask);  w := NewAux();  r := NewAux();
  BEGIN
    Wr.PutText(wr, "  " & w & " = load " & vt & ", ptr " & addr);
    LLAlign(wr, t);
    Wr.PutText(wr, tbaa & "\n");
    Wr.PutText(wr, "  " & r & " = shufflevector " & vt & " " & w & ", "
                   & vt & " poison, " & mask & "\n");
    Wr.PutText(wr, "  " & res & " = bitcast " & vt & " " & r & " to "
                   & LLTypeText(t) & "\n");
  END EmitWideSetLoad;

(* Store val, the wide set of type t, at addr (WideSetReversed). *)
PROCEDURE EmitWideSetStore(wr: Wr.T;  val: TEXT;  t: MSIR.T;
                           addr, tbaa: TEXT) =
  VAR mask: TEXT;  vt := WideSetVec(t, mask);  w := NewAux();  r := NewAux();
  BEGIN
    Wr.PutText(wr, "  " & w & " = bitcast " & LLTypeText(t) & " " & val
                   & " to " & vt & "\n");
    Wr.PutText(wr, "  " & r & " = shufflevector " & vt & " " & w & ", "
                   & vt & " poison, " & mask & "\n");
    Wr.PutText(wr, "  store " & vt & " " & r & ", ptr " & addr);
    LLAlign(wr, t);
    Wr.PutText(wr, tbaa & "\n");
  END EmitWideSetStore;

PROCEDURE EmitFloatHex(wr: Wr.T;  v: MSIR.Value) =
  VAR
    f      : Target.Float;
    buf    : ARRAY [0..15] OF TFloat.Byte;
    nBytes : INTEGER;
    bits64 : Word.T;
  BEGIN
    MSIR.GetFloatVal(v, f);
    nBytes := TFloat.ToBytes(f, buf);
    IF nBytes = 16 THEN
      (* fp128 (EXTENDED on AMD64_LINUX): LLVM spells it 0xL followed by
         the LOW 64 bits, then the HIGH 64 bits, each as 16 hex digits
         (clang writes 1.0Q as 0xL00000000000000003FFF000000000000).
         ToBytes gives little-endian bytes: low half in buf[0..7]. *)
      Wr.PutText(wr, "0xL");
      FOR i := 7 TO 0 BY -1 DO
        Wr.PutChar(wr, HexDigit[Word.And(Word.Shift(buf[i], -4), 16_F)]);
        Wr.PutChar(wr, HexDigit[Word.And(buf[i], 16_F)]);
      END;
      FOR i := 15 TO 8 BY -1 DO
        Wr.PutChar(wr, HexDigit[Word.And(Word.Shift(buf[i], -4), 16_F)]);
        Wr.PutChar(wr, HexDigit[Word.And(buf[i], 16_F)]);
      END;
      RETURN;
    END;
    IF nBytes = 4 THEN
      (* Widen float32 → double64.  Reconstruct 32-bit IEEE from little-endian
         bytes, then rebias the exponent and extend the mantissa. *)
      VAR
        b32    : Word.T;
        sign, exp32, mant32, exp64, mant64 : Word.T;
      BEGIN
        b32 := Word.Or(Word.Or(Word.Or(
                 Word.Shift(VAL(buf[3], Word.T), 24),
                 Word.Shift(VAL(buf[2], Word.T), 16)),
                 Word.Shift(VAL(buf[1], Word.T),  8)),
                 VAL(buf[0], Word.T));
        sign  := Word.Shift(b32, -31);
        exp32 := Word.And(Word.Shift(b32, -23), 16_FF);
        mant32 := Word.And(b32, 16_7FFFFF);
        IF exp32 = 16_FF THEN
          exp64  := 16_7FF;                    (* infinity or NaN *)
          mant64 := Word.Shift(mant32, 29);
        ELSIF exp32 = 0 THEN
          IF mant32 = 0 THEN
            exp64 := 0;  mant64 := 0;          (* ±0 *)
          ELSE
            (* Subnormal float -> NORMAL double: double's exponent range covers
               it, so it is NOT a subnormal double.  Normalize: find the leading
               1 of the 23-bit mantissa (bit h), derive the double exponent from
               its position, and place the trailing fraction at the top of the
               52-bit double mantissa field.  (The old code kept exp64=0 and just
               shifted the mantissa, emitting a subnormal double with the wrong
               value — e.g. 2^-149 became 0x..20000000 instead of
               0x36A0000000000000.) *)
            VAR h := 22;
            BEGIN
              WHILE h > 0 AND Word.And(mant32, Word.Shift(1, h)) = 0 DO
                h := h - 1;
              END;
              exp64  := h + 874;                (* (h - 149) + 1023 *)
              mant64 := Word.Shift(Word.And(mant32, Word.Shift(1, h) - 1),
                                   52 - h);
            END;
          END;
        ELSE
          exp64  := exp32 + 896;                (* rebias: 1023 - 127 *)
          mant64 := Word.Shift(mant32, 29);     (* float 23 mant bits; double 52 *)
        END;
        bits64 := Word.Or(Word.Or(
                    Word.Shift(sign, 63),
                    Word.Shift(exp64, 52)),
                    mant64);
      END;
    ELSE
      (* Double (8 bytes), little-endian → Word.T *)
      bits64 := 0;
      FOR i := 7 TO 0 BY -1 DO
        bits64 := Word.Or(Word.Shift(bits64, 8), VAL(buf[i], Word.T));
      END;
    END;
    (* Emit big-endian 16 hex digits *)
    Wr.PutText(wr, "0x");
    FOR i := 7 TO 0 BY -1 DO
      VAR byte := Word.And(Word.Shift(bits64, -(8*i)), 16_FF);
      BEGIN
        Wr.PutChar(wr, HexDigit[Word.And(Word.Shift(byte, -4), 16_F)]);
        Wr.PutChar(wr, HexDigit[Word.And(byte, 16_F)]);
      END;
    END;
  END EmitFloatHex;

(* Emit a float constant.  LLVM 22+ rejects decimal literals for float (32-bit)
   so we always use hex notation via EmitFloatHex, which handles F32, F64 and F128. *)
PROCEDURE EmitFloatDecimal(wr: Wr.T;  v: MSIR.Value) =
  BEGIN
    EmitFloatHex(wr, v);
  END EmitFloatDecimal;

(* Emit a member of a constant aggregate: v, where the aggregate's type
   declares a member of type t.  An address constant other than NIL is an
   integer of a pointer's size (AddressExpr.GenLiteral); in a pointer
   member it is written as that integer converted, which is what the
   member's type requires. *)
PROCEDURE LLMemberVal(wr: Wr.T;  t: MSIR.T;  v: MSIR.Value) =
  BEGIN
    IF t # NIL AND v # NIL
       AND MSIR.GetValueKind(v) = MSIR.ValueKind.ConstInt
       AND (MSIR.Kind(t) = MSIR.TypeKind.Ptr
            OR MSIR.Kind(t) = MSIR.TypeKind.GcRef
            OR MSIR.Kind(t) = MSIR.TypeKind.GcSlot) THEN
      LLType(wr, t);
      Wr.PutText(wr, " inttoptr (");
      LLTypedVal(wr, v);
      Wr.PutText(wr, " to ");
      LLType(wr, t);
      Wr.PutText(wr, ")");
    ELSE
      LLTypedVal(wr, v);
    END;
  END LLMemberVal;

(* Emit just the LLVM name/constant for a value (no type prefix). *)
PROCEDURE LLOpVal(wr: Wr.T;  v: MSIR.Value) =
  BEGIN
    IF v = NIL THEN Wr.PutText(wr, "undef"); RETURN END;
    CASE MSIR.GetValueKind(v) OF
    | MSIR.ValueKind.ConstInt =>
        Wr.PutText(wr, TInt.ToText(MSIR.GetTIntVal(v)));
    | MSIR.ValueKind.ConstFloat =>
        EmitFloatDecimal(wr, v);
    | MSIR.ValueKind.ConstNil =>
        (* Aggregate types (FixedArray, Struct): emit "zeroinitializer" so that
           `store [N x T] zeroinitializer, ptr %alloca` works correctly.
           Pointer/ref types: emit "null" (the standard LLVM representation). *)
        IF MSIR.Kind(MSIR.ValueType(v)) = MSIR.TypeKind.FixedArray
           OR MSIR.Kind(MSIR.ValueType(v)) = MSIR.TypeKind.Struct THEN
          Wr.PutText(wr, "zeroinitializer");
        ELSE
          Wr.PutText(wr, "null");
        END;
    | MSIR.ValueKind.ConstProc =>
        Wr.PutText(wr, "@");
        Wr.PutText(wr, LLSymbol(MSIR.GetConstProc(v)));
    | MSIR.ValueKind.ConstTextLit =>
        (* Emit as a constant-expression GEP: no separate instruction needed. *)
        VAR ap := "i" & Fmt.Int(Target.Address.size);
        BEGIN
          Wr.PutText(wr, "getelementptr inbounds (i8, ptr @textlit_");
          Wr.PutText(wr, Fmt.Int(MSIR.GetTextLitUID(v)));
          Wr.PutText(wr, ", " & ap & " " & Fmt.Int(Target.Address.bytes) & ")");
        END;
    | MSIR.ValueKind.GlobalRef =>
        Wr.PutText(wr, "@");
        Wr.PutText(wr, MSIR.ValueName(v));
    | MSIR.ValueKind.ConstStruct =>
        (* Inline constant struct: { field0, field1, ... }.  A field the
           struct type declares as a wide integer (a multi-word set) whose
           constant is its words is written as one integer literal (B43). *)
        VAR n := MSIR.GetConstStructFieldCount(v);
            st := MSIR.ValueType(v);
            fv: MSIR.Value;
        BEGIN
          Wr.PutText(wr, "{ ");
          FOR i := 0 TO n - 1 DO
            IF i > 0 THEN Wr.PutText(wr, ", ") END;
            fv := MSIR.GetConstStructField(v, i);
            IF st # NIL AND MSIR.Kind(st) = MSIR.TypeKind.Struct
               AND i < MSIR.StructFieldCount(st)
               AND MSIR.Kind(MSIR.StructField(st, i).type) = MSIR.TypeKind.IWide
               AND MSIR.GetValueKind(fv) IN SET OF MSIR.ValueKind {
                     MSIR.ValueKind.ConstAggArray, MSIR.ValueKind.ConstInt } THEN
              LLWideMem(wr, MSIR.StructField(st, i).type, fv);
            ELSIF st # NIL AND MSIR.Kind(st) = MSIR.TypeKind.Struct
                  AND i < MSIR.StructFieldCount(st) THEN
              LLMemberVal(wr, MSIR.StructField(st, i).type, fv);
            ELSE
              LLTypedVal(wr, fv);
            END;
          END;
          Wr.PutText(wr, " }");
        END;
    | MSIR.ValueKind.ConstAggArray =>
        (* Inline constant array literal: [ elt0, elt1, ... ] *)
        VAR n := MSIR.GetConstStructFieldCount(v);  e: MSIR.Value;
            at := MSIR.ValueType(v);  et: MSIR.T := NIL;
        BEGIN
          IF at # NIL AND MSIR.Kind(at) = MSIR.TypeKind.FixedArray THEN
            et := MSIR.FixedArrayElt(at);
          END;
          Wr.PutText(wr, "[");
          FOR i := 0 TO n - 1 DO
            IF i > 0 THEN Wr.PutText(wr, ", ") END;
            e := MSIR.GetConstStructField(v, i);
            IF et # NIL AND MSIR.Kind(et) = MSIR.TypeKind.IWide
               AND MSIR.GetValueKind(e) IN SET OF MSIR.ValueKind {
                     MSIR.ValueKind.ConstAggArray, MSIR.ValueKind.ConstInt } THEN
              LLWideMem(wr, et, e);
            ELSE
              LLMemberVal(wr, et, e);
            END;
          END;
          Wr.PutText(wr, "]");
        END;
    | MSIR.ValueKind.StructFieldRef =>
        (* getelementptr inbounds (i8, ptr @Mod_M3_info, i{AP} N) *)
        VAR ap := "i" & Fmt.Int(Target.Address.size);
        BEGIN
          Wr.PutText(wr, "getelementptr inbounds (i8, ptr ");
          Wr.PutText(wr, MSIR.ValueName(v));   (* "@Mod_M3_info" *)
          Wr.PutText(wr, ", " & ap & " ");
          Wr.PutText(wr, Fmt.Int(MSIR.GetStructFieldOffset(v)));
          Wr.PutText(wr, ")");
        END;
    ELSE
        (* InsnResult/Param names: % prefix; bare param names get % added.
           ExcDesc values start with @ (full symbol) and are emitted as-is. *)
        VAR n: TEXT := MSIR.ValueName(v);  c0: CHAR;
        BEGIN
          IF Text.Length(n) = 0 THEN
            Wr.PutText(wr, "undef");
          ELSE
            c0 := Text.GetChar(n, 0);
            IF c0 = '%' OR c0 = '@' THEN
              (* Already has the right sigil. *)
            ELSE
              Wr.PutText(wr, "%");
            END;
            Wr.PutText(wr, n);
          END;
        END;
    END;
  END LLOpVal;

(* Emit "type val" — used as the first (type-carrying) operand. *)
(* The type of the aggregate constant v as LLOpVal writes it.  That is v's
   own type, except where a member is written with another type than its
   place declares: the image of a record laid out as bits that holds
   pointers is a struct of byte runs and pointers, where the place declares
   bytes (RecordExpr.TryPackedRecordConst).  LLVM wants an initializer
   and its type to agree member by member, so the type is built from the
   members as written. *)
PROCEDURE LLConstType(wr: Wr.T;  v: MSIR.Value) =
  VAR t := MSIR.ValueType(v);  n: INTEGER;
  BEGIN
    CASE MSIR.GetValueKind(v) OF
    | MSIR.ValueKind.ConstStruct =>
        IF t = NIL OR MSIR.Kind(t) # MSIR.TypeKind.Struct THEN
          LLType(wr, t);  RETURN;
        END;
        n := MSIR.GetConstStructFieldCount(v);
        Wr.PutText(wr, "{ ");
        FOR i := 0 TO n - 1 DO
          IF i > 0 THEN Wr.PutText(wr, ", ") END;
          IF i < MSIR.StructFieldCount(t) THEN
            LLConstMemberType(wr, MSIR.StructField(t, i).type,
                              MSIR.GetConstStructField(v, i));
          ELSE
            LLConstMemberType(wr, NIL, MSIR.GetConstStructField(v, i));
          END;
        END;
        Wr.PutText(wr, " }");
    | MSIR.ValueKind.ConstAggArray =>
        IF t = NIL OR MSIR.Kind(t) # MSIR.TypeKind.FixedArray THEN
          LLType(wr, t);  RETURN;
        END;
        Wr.PutText(wr, "[");
        Wr.PutText(wr, Fmt.Int(MSIR.FixedArrayLen(t)));
        Wr.PutText(wr, " x ");
        IF MSIR.GetConstStructFieldCount(v) > 0 THEN
          LLConstMemberType(wr, MSIR.FixedArrayElt(t),
                            MSIR.GetConstStructField(v, 0));
        ELSE
          LLMemType(wr, MSIR.FixedArrayElt(t));
        END;
        Wr.PutText(wr, "]");
    ELSE
      LLType(wr, t);
    END;
  END LLConstType;

(* The type of the member mv of an aggregate constant, whose place declares
   type t (NIL if unknown), as LLOpVal writes mv. *)
PROCEDURE LLConstMemberType(wr: Wr.T;  t: MSIR.T;  mv: MSIR.Value) =
  BEGIN
    IF t # NIL AND MSIR.Kind(t) = MSIR.TypeKind.IWide THEN
      LLMemType(wr, t);  (* a wide set, written in its memory form *)
    ELSIF mv # NIL AND MSIR.GetValueKind(mv) IN SET OF MSIR.ValueKind {
            MSIR.ValueKind.ConstStruct, MSIR.ValueKind.ConstAggArray } THEN
      LLConstType(wr, mv);
    ELSIF t # NIL THEN
      LLMemType(wr, t);
    ELSE
      LLType(wr, MSIR.ValueType(mv));
    END;
  END LLConstMemberType;

PROCEDURE LLTypedVal(wr: Wr.T;  v: MSIR.Value) =
  BEGIN
    IF v # NIL AND MSIR.GetValueKind(v) IN SET OF MSIR.ValueKind {
         MSIR.ValueKind.ConstStruct, MSIR.ValueKind.ConstAggArray } THEN
      LLConstType(wr, v);
    ELSE
      LLType(wr, MSIR.ValueType(v));
    END;
    Wr.PutText(wr, " ");
    LLOpVal(wr, v);
  END LLTypedVal;

(* Which way a conditional branch usually goes, with the weights clang gives
   __builtin_expect. *)
CONST
  UsuallyTrue  = ", !prof !{!\"branch_weights\", i32 2000, i32 1}";
  UsuallyFalse = ", !prof !{!\"branch_weights\", i32 1, i32 2000}";

(*------------------------------------------ GC write-barrier emission *)

(* Emit the CM3 write barrier for a gc.store to a heap object field.
   containerName is the SSA name of the containing heap object.
   The actual store follows immediately after this call.

   The barrier marks the containing object and its page as dirty so the
   GC will re-scan the object's reference fields in the next sweep.

   Fast path: read the header word (Target.Address.bytes before the object
   pointer); if the dirty bit (RH_mask (RH_dirty_offset, RH_dirty_size))
   is already set, skip the slow-path call.
   Otherwise call RTHooks__CheckStoreTraced.

   Header layout: RT0.RefHeader, a packed record one word wide, its
   fields at M3RT's RH_* offsets, placed in the word by M3RT.RH_shift. *)
PROCEDURE EmitGcWriteBarrier(wr: Wr.T;  containerName: TEXT;  locIdx: INTEGER := -1) =
  VAR
    n   : TEXT;
    ap  := "i" & Fmt.Int(Target.Address.size);
    dbg := "";
  BEGIN
    IF dbgEnabled AND locIdx >= 0 THEN dbg := ", !dbg !" & Fmt.Int(locIdx) END;
    INC(auxN);
    n := Fmt.Int(auxN);
    (* Read object header; skip barrier if already dirty. *)
    Wr.PutText(wr, "  %__gc_whptr." & n
                   & " = getelementptr i8, ptr " & containerName
                   & ", " & ap & " -" & Fmt.Int(Target.Address.bytes) & "\n");
    Wr.PutText(wr, "  %__gc_whdr."  & n
                   & " = load " & ap & ", ptr %__gc_whptr." & n & "\n");
    Wr.PutText(wr, "  %__gc_wdb."   & n
                   & " = and " & ap & " %__gc_whdr." & n
                   & ", " & Fmt.Int(RH_mask(M3RT.RH_dirty_offset, M3RT.RH_dirty_size)) & "\n");
    Wr.PutText(wr, "  %__gc_wdirty." & n
                   & " = icmp ne " & ap & " %__gc_wdb." & n & ", 0\n");
    Wr.PutText(wr, "  br i1 %__gc_wdirty." & n
                   & ", label %gc.wskip." & n & ", label %gc.wslow." & n
                   & UsuallyTrue & "\n");
    Wr.PutText(wr, "gc.wslow." & n & ":\n");
    Wr.PutText(wr, "  call void @"
                   & LLHookName(MSIR.ModuleRtHook(curEmitModule, MSIR.RtHook.CheckStoreTraced))
                   & "(ptr " & containerName & ")" & dbg & "\n");
    Wr.PutText(wr, "  br label %gc.wskip." & n & "\n");
    (* Store follows immediately after gc.wskip.N: label. *)
    Wr.PutText(wr, "gc.wskip." & n & ":\n");
  END EmitGcWriteBarrier;

(*----------------------------------------------- floor div/mod helpers *)

(* Emit Modula-3 floor division: q = floor(a / b) using sdiv + correction. *)
PROCEDURE EmitFloorDiv(wr: Wr.T;  res: MSIR.Value;  a, b: MSIR.Value) =
  VAR
    t      := MSIR.ValueType(res);
    resN   := MSIR.ValueName(res);
    q      := NewAux();
    r      := NewAux();
    xorv   := NewAux();
    ne     := NewAux();
    ng     := NewAux();
    adj1   := NewAux();
    adj    := NewAux();
  BEGIN
    Wr.PutText(wr, "  " & q & " = sdiv "); LLType(wr, t);
    Wr.PutText(wr, " "); LLOpVal(wr, a); Wr.PutText(wr, ", "); LLOpVal(wr, b); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & r & " = srem "); LLType(wr, t);
    Wr.PutText(wr, " "); LLOpVal(wr, a); Wr.PutText(wr, ", "); LLOpVal(wr, b); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & xorv & " = xor "); LLType(wr, t);
    Wr.PutText(wr, " "); LLOpVal(wr, a); Wr.PutText(wr, ", "); LLOpVal(wr, b); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & ne & " = icmp ne "); LLType(wr, t);
    Wr.PutText(wr, " " & r & ", 0\n");

    Wr.PutText(wr, "  " & ng & " = icmp slt "); LLType(wr, t);
    Wr.PutText(wr, " " & xorv & ", 0\n");

    Wr.PutText(wr, "  " & adj1 & " = and i1 " & ne & ", " & ng & "\n");

    Wr.PutText(wr, "  " & adj & " = zext i1 " & adj1 & " to "); LLType(wr, t); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & resN & " = sub "); LLType(wr, t);
    Wr.PutText(wr, " " & q & ", " & adj & "\n");
  END EmitFloorDiv;

(* Emit Modula-3 floor mod: m = a - floor(a/b)*b *)
PROCEDURE EmitFloorMod(wr: Wr.T;  res: MSIR.Value;  a, b: MSIR.Value) =
  VAR
    t      := MSIR.ValueType(res);
    resN   := MSIR.ValueName(res);
    r      := NewAux();
    xorv   := NewAux();
    ng     := NewAux();
    ne     := NewAux();
    adj1   := NewAux();
    corr   := NewAux();
  BEGIN
    Wr.PutText(wr, "  " & r & " = srem "); LLType(wr, t);
    Wr.PutText(wr, " "); LLOpVal(wr, a); Wr.PutText(wr, ", "); LLOpVal(wr, b); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & xorv & " = xor "); LLType(wr, t);
    Wr.PutText(wr, " "); LLOpVal(wr, a); Wr.PutText(wr, ", "); LLOpVal(wr, b); Wr.PutText(wr, "\n");

    Wr.PutText(wr, "  " & ng & " = icmp slt "); LLType(wr, t);
    Wr.PutText(wr, " " & xorv & ", 0\n");

    Wr.PutText(wr, "  " & ne & " = icmp ne "); LLType(wr, t);
    Wr.PutText(wr, " " & r & ", 0\n");

    Wr.PutText(wr, "  " & adj1 & " = and i1 " & ng & ", " & ne & "\n");

    Wr.PutText(wr, "  " & corr & " = select i1 " & adj1 & ", ");
    LLType(wr, t); Wr.PutText(wr, " "); LLOpVal(wr, b);
    Wr.PutText(wr, ", "); LLType(wr, t); Wr.PutText(wr, " 0\n");

    Wr.PutText(wr, "  " & resN & " = add "); LLType(wr, t);
    Wr.PutText(wr, " " & r & ", " & corr & "\n");
  END EmitFloorMod;

(*----------------------------------------------- open-array elem addr *)

PROCEDURE EmitOAElemAddr(wr: Wr.T;  i: MSIR.Insn) =
  (* Open arrays are a fat pointer { data, n0, .., n_{rank-1} } over FLAT
     row-major data (the M3 runtime dope contract).  The element address is
     data + ((i0*n1 + i1)*n2 + ...)*sizeof(elt) — the flat index needs the
     dope's inner dimension sizes at runtime.  (A multi-index GEP on a plain
     pointer does NOT mean that; the old rank>1 emission was wrong.)  The
     element type is its form in memory: a wide set is its words, whose size
     LLVM's iN would round up to its alignment. *)
  VAR
    res     := MSIR.InsnResult(i);
    oaV     := MSIR.InsnOperand(i, 0);
    oaT     := MSIR.ValueType(oaV);
    rank    := MSIR.OpenArrayRank(oaT);
    eltType := MSIR.OpenArrayElt(oaT);
    dataPtr := NewAux();
    ip      := "i" & Fmt.Int(Target.Integer.size);
    flat    : TEXT;
  BEGIN
    Wr.PutText(wr, "  " & dataPtr & " = extractvalue ");
    LLType(wr, oaT); Wr.PutText(wr, " "); LLOpVal(wr, oaV);
    Wr.PutText(wr, ", 0\n");

    IF rank = 1 THEN
      Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = getelementptr inbounds ");
      LLMemType(wr, eltType);
      Wr.PutText(wr, ", ptr " & dataPtr & ", ");
      LLTypedVal(wr, MSIR.InsnOperand(i, 1));
      Wr.PutText(wr, "\n");
    ELSE
      flat := LLOpValStr(MSIR.InsnOperand(i, 1));
      FOR k := 1 TO rank - 1 DO
        VAR nk  := NewAux();
            mulV := NewAux();
            addV := NewAux();
        BEGIN
          Wr.PutText(wr, "  " & nk & " = extractvalue ");
          LLType(wr, oaT); Wr.PutText(wr, " "); LLOpVal(wr, oaV);
          Wr.PutText(wr, ", " & Fmt.Int(1 + k) & "\n");
          Wr.PutText(wr, "  " & mulV & " = mul " & ip & " " & flat
                         & ", " & nk & "\n");
          Wr.PutText(wr, "  " & addV & " = add " & ip & " " & mulV & ", "
                         & LLOpValStr(MSIR.InsnOperand(i, 1 + k)) & "\n");
          flat := addV;
        END;
      END;
      Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = getelementptr inbounds ");
      LLMemType(wr, eltType);
      Wr.PutText(wr, ", ptr " & dataPtr & ", " & ip & " " & flat & "\n");
    END;
  END EmitOAElemAddr;

(*------------------------------------------------------ insn emission *)

PROCEDURE CmpPredText(p: MSIR.CmpPred): TEXT =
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
  END CmpPredText;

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

PROCEDURE MemOrderStr(ord: MSIR.MemOrder): TEXT =
  BEGIN
    CASE ord OF
    | MSIR.MemOrder.Relaxed => RETURN "monotonic";
    | MSIR.MemOrder.Release => RETURN "release";
    | MSIR.MemOrder.Acquire => RETURN "acquire";
    | MSIR.MemOrder.AcqRel  => RETURN "acq_rel";
    | MSIR.MemOrder.SeqCst  => RETURN "seq_cst";
    END;
  END MemOrderStr;

PROCEDURE AtomicRMWOpStr(op: MSIR.AtomicRMWOp): TEXT =
  BEGIN
    CASE op OF
    | MSIR.AtomicRMWOp.Xchg => RETURN "xchg";
    | MSIR.AtomicRMWOp.Add  => RETURN "add";
    | MSIR.AtomicRMWOp.Sub  => RETURN "sub";
    | MSIR.AtomicRMWOp.And  => RETURN "and";
    | MSIR.AtomicRMWOp.Or   => RETURN "or";
    | MSIR.AtomicRMWOp.Xor  => RETURN "xor";
    END;
  END AtomicRMWOpStr;

PROCEDURE AtomicAlign(t: MSIR.T): INTEGER =
  (* An atomic access is aligned to its size: a pointer's is the target's
     (Target.Address), an integer's its width in bytes. *)
  VAR w := MSIR.BitWidth(t);
  BEGIN
    IF w <= 0 THEN RETURN Target.Address.bytes END;   (* pointer types *)
    RETURN (w + 7) DIV 8;
  END AtomicAlign;

PROCEDURE EmitBinop(wr: Wr.T;  llop: TEXT;  res, a, b: MSIR.Value) =
  BEGIN
    Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = " & llop & " ");
    LLType(wr, MSIR.ValueType(res));
    Wr.PutText(wr, " "); LLOpVal(wr, a);
    Wr.PutText(wr, ", "); LLOpVal(wr, b);
    Wr.PutText(wr, "\n");
  END EmitBinop;

(* The element index v of a set intrinsic (an INTEGER-width bit index), as
   an operand of the set's integer type t (name.suffix if it needs a
   conversion). *)
PROCEDURE SetIndex(wr: Wr.T;  v: MSIR.Value;  t: MSIR.T;
                   name, suffix: TEXT): TEXT =
  VAR n := MSIR.BitWidth(t);  k := MSIR.BitWidth(MSIR.ValueType(v));
      tmp := name & suffix;  op: TEXT;
  BEGIN
    IF n = k THEN
      VAR w := TextWr.New();
      BEGIN LLOpVal(w, v);  RETURN TextWr.ToText(w) END;
    END;
    IF n > k THEN op := "zext" ELSE op := "trunc" END;
    Wr.PutText(wr, "  " & tmp & " = " & op & " i" & Fmt.Int(k) & " ");
    LLOpVal(wr, v);
    Wr.PutText(wr, " to ");
    LLType(wr, t);
    Wr.PutText(wr, "\n");
    RETURN tmp;
  END SetIndex;

(* The set intrinsics (D19) on a set of integer type iN. *)
PROCEDURE EmitSetOp(wr: Wr.T;  i: MSIR.Insn) =
  VAR res := MSIR.InsnResult(i);  r := MSIR.ValueName(res);
      t: MSIR.T;  ts: TEXT;
  PROCEDURE T(): TEXT =
    VAR w := TextWr.New();
    BEGIN LLType(w, t);  RETURN TextWr.ToText(w) END T;
  PROCEDURE V(v: MSIR.Value): TEXT =
    VAR w := TextWr.New();
    BEGIN LLOpVal(w, v);  RETURN TextWr.ToText(w) END V;
  BEGIN
    CASE MSIR.InsnOp(i) OF
    | MSIR.Op.SetUnion =>
        EmitBinop(wr, "or", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.SetIntersect =>
        EmitBinop(wr, "and", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.SetSymDifference =>
        EmitBinop(wr, "xor", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.SetDifference =>
        t := MSIR.ValueType(res);  ts := T();
        Wr.PutText(wr, "  " & r & ".n = xor " & ts & " "
                       & V(MSIR.InsnOperand(i,1)) & ", -1\n");
        Wr.PutText(wr, "  " & r & " = and " & ts & " "
                       & V(MSIR.InsnOperand(i,0)) & ", " & r & ".n\n");
    | MSIR.Op.SetMember =>
        t := MSIR.ValueType(MSIR.InsnOperand(i,0));  ts := T();
        VAR k := SetIndex(wr, MSIR.InsnOperand(i,1), t, r, ".k");
        BEGIN
          Wr.PutText(wr, "  " & r & ".s = lshr " & ts & " "
                         & V(MSIR.InsnOperand(i,0)) & ", " & k & "\n");
          Wr.PutText(wr, "  " & r & " = trunc " & ts & " " & r & ".s to i1\n");
        END;
    | MSIR.Op.SetSingleton =>
        t := MSIR.InsnTargetType(i);  ts := T();
        VAR k := SetIndex(wr, MSIR.InsnOperand(i,0), t, r, ".k");
        BEGIN
          Wr.PutText(wr, "  " & r & " = shl " & ts & " 1, " & k & "\n");
        END;
    | MSIR.Op.SetRange =>
        (* bits lo..hi: (-1 lshr (N-1-hi)) and (-1 shl lo); empty if lo > hi,
           where the shifts may be poison but select does not take them *)
        t := MSIR.InsnTargetType(i);  ts := T();
        VAR lo := SetIndex(wr, MSIR.InsnOperand(i,0), t, r, ".lo");
            hi := SetIndex(wr, MSIR.InsnOperand(i,1), t, r, ".hi");
        BEGIN
          Wr.PutText(wr, "  " & r & ".c = sub " & ts & " "
                         & Fmt.Int(MSIR.BitWidth(t) - 1) & ", " & hi & "\n");
          Wr.PutText(wr, "  " & r & ".u = lshr " & ts & " -1, " & r & ".c\n");
          Wr.PutText(wr, "  " & r & ".l = shl " & ts & " -1, " & lo & "\n");
          Wr.PutText(wr, "  " & r & ".m = and " & ts & " " & r & ".u, "
                         & r & ".l\n");
          Wr.PutText(wr, "  " & r & ".e = icmp sgt i"
                         & Fmt.Int(MSIR.BitWidth(
                             MSIR.ValueType(MSIR.InsnOperand(i,0)))) & " "
                         & V(MSIR.InsnOperand(i,0)) & ", "
                         & V(MSIR.InsnOperand(i,1)) & "\n");
          Wr.PutText(wr, "  " & r & " = select i1 " & r & ".e, " & ts & " 0, "
                         & ts & " " & r & ".m\n");
        END;
    ELSE <* ASSERT FALSE *>
    END;
  END EmitSetOp;

PROCEDURE EmitInsn(wr: Wr.T;  i: MSIR.Insn) =
  VAR
    op     := MSIR.InsnOp(i);
    res    := MSIR.InsnResult(i);
    nOps   := MSIR.InsnOperandCount(i);
    ip     := "i" & Fmt.Int(Target.Integer.size);
    ap     := "i" & Fmt.Int(Target.Address.size);
    locIdx := InsnDbgLocIdx(i);    (* per-instruction !dbg index (Phase 3) *)
  BEGIN
    CASE op OF

    (* --- multi-instruction expansions (no leading indent) --- *)

    | MSIR.Op.IDiv =>
        EmitFloorDiv(wr, res, MSIR.InsnOperand(i, 0), MSIR.InsnOperand(i, 1));

    | MSIR.Op.IMod =>
        EmitFloorMod(wr, res, MSIR.InsnOperand(i, 0), MSIR.InsnOperand(i, 1));

    | MSIR.Op.OpenArrayElemAddr =>
        EmitOAElemAddr(wr, i);

    (* --- single-instruction ops --- *)

    | MSIR.Op.Alloca =>
        VAR cnt    := MSIR.InsnExtractIdx(i);
            varIdx := GetDbgVarMetaIdx(res);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = alloca ");
          LLType(wr, MSIR.InsnTargetType(i));
          IF cnt > 1 THEN
            Wr.PutText(wr, ", " & ip & " " & Fmt.Int(cnt));
          END;
          LLAllocaAlign(wr, MSIR.InsnTargetType(i));
          Wr.PutText(wr, "\n");
          IF varIdx >= 0 AND locIdx >= 0 AND dbgWaiting # NIL THEN
            dbgWaiting.addlo(i);
          ELSIF varIdx >= 0 AND locIdx >= 0 THEN
            (* a slot holding the variable's address (a WITH alias) puts
               the variable one dereference further *)
            VAR expr := "!DIExpression()";
            BEGIN
              IF MSIR.AllocaDbgIndirect(i) THEN expr := "!DIExpression(DW_OP_deref)" END;
              Wr.PutText(wr, "  call void @llvm.dbg.declare(metadata ptr "
                & MSIR.ValueName(res)
                & ", metadata !" & Fmt.Int(varIdx)
                & ", metadata " & expr & "), !dbg !"
                & Fmt.Int(locIdx) & "\n");
            END;
          END;
        END;

    | MSIR.Op.AllocaDyn =>
        (* alloca i8, i{IP} %byteCount — dynamic stack buffer *)
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = alloca i8, ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, "\n");

    | MSIR.Op.Load =>
      IF IsBigCopyLoad(i) THEN
        (* its store does it *)
      ELSIF WideSetReversed(MSIR.ValueType(res)) THEN
        EmitWideSetLoad(wr, MSIR.ValueName(res), MSIR.ValueType(res),
                        LLOpValStr(MSIR.InsnOperand(i, 0)),
                        TbaaText(MSIR.InsnOperand(i, 0), MSIR.ValueType(res)));
      ELSE
        VAR raw := MSIR.ValueName(res);
        BEGIN
          (* A racing load gives undef, which may be a different value at
             each use; freeze makes it one (MSIROnce). *)
          IF MSIR.InsnOnce(i) THEN raw := raw & ".any" END;
          Wr.PutText(wr, "  " & raw & " = load ");
          LLType(wr, MSIR.ValueType(res));
          Wr.PutText(wr, ", ptr ");
          LLOpVal(wr, MSIR.InsnOperand(i, 0));
          LLAlign(wr, MSIR.ValueType(res));
          PutTbaa(wr, MSIR.InsnOperand(i, 0), MSIR.ValueType(res));
          Wr.PutText(wr, "\n");
          IF MSIR.InsnOnce(i) THEN
            Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = freeze ");
            LLType(wr, MSIR.ValueType(res));
            Wr.PutText(wr, " " & raw & "\n");
          END;
        END;
      END;

    | MSIR.Op.Store =>
      IF WideSetReversed(MSIR.ValueType(MSIR.InsnOperand(i, 0))) THEN
        EmitWideSetStore(wr, LLOpValStr(MSIR.InsnOperand(i, 0)),
                         MSIR.ValueType(MSIR.InsnOperand(i, 0)),
                         LLOpValStr(MSIR.InsnOperand(i, 1)),
                         TbaaText(MSIR.InsnOperand(i, 1),
                                  MSIR.ValueType(MSIR.InsnOperand(i, 0))));
      ELSIF IsBig(MSIR.ValueType(MSIR.InsnOperand(i, 0)))
            AND (MSIR.GetValueKind(MSIR.InsnOperand(i, 0)) = MSIR.ValueKind.ConstNil
                 OR BigCopyLoad(i) # NIL) THEN
        VAR ld := BigCopyLoad(i);  al, len: TEXT;
            t := MSIR.ValueType(MSIR.InsnOperand(i, 0));
            ip := "i" & Fmt.Int(Target.Integer.size);
        BEGIN
          al  := "ptr align " & Fmt.Int(FieldAlign(t)) & " ";
          len := ", " & ip & " " & Fmt.Int(LLSize(t)) & ", i1 false)";
          IF ld = NIL THEN
            Wr.PutText(wr, "  call void @llvm.memset.p0." & ip & "(" & al
                           & LLOpValStr(MSIR.InsnOperand(i, 1)) & ", i8 0" & len);
          ELSE
            Wr.PutText(wr, "  call void @llvm.memmove.p0.p0." & ip & "(" & al
                           & LLOpValStr(MSIR.InsnOperand(i, 1)) & ", " & al
                           & LLOpValStr(MSIR.InsnOperand(ld, 0)) & len);
          END;
          EmitLocSuffix(wr, locIdx);
          IF MSIR.InsnOnce(i) OR ld # NIL AND MSIR.InsnOnce(ld) THEN
            EmitKeepCopy(wr, MSIR.InsnOperand(i, 1), LLSize(t), locIdx);
          END;
        END;
      ELSE
        Wr.PutText(wr, "  store ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ptr ");
        LLOpVal(wr, MSIR.InsnOperand(i, 1));
        LLAlign(wr, MSIR.ValueType(MSIR.InsnOperand(i, 0)));
        PutTbaa(wr, MSIR.InsnOperand(i, 1), MSIR.ValueType(MSIR.InsnOperand(i, 0)));
        Wr.PutText(wr, "\n");
        IF MSIR.InsnOnce(i) THEN
          EmitKeepCopy(wr, MSIR.InsnOperand(i, 1),
                       LLSize(MSIR.ValueType(MSIR.InsnOperand(i, 0))), locIdx);
        END;
      END;

    | MSIR.Op.GcDirty =>
        (* ops[0]=container: write barrier ONLY — mark the heap object dirty
           before an aggregate copy (memcpy / array store) writes traced refs
           into it.  Same fast-path as GcStore's barrier, no store follows. *)
        EmitGcWriteBarrier(wr, LLOpValStr(MSIR.InsnOperand(i, 0)), locIdx);

    | MSIR.Op.GcLoadBlock =>
        (* ops[0]=dst, ops[1]=n: the block read barrier after a copy (D30,
           #1388).  The element's gc map is a module constant, emitted
           with the module's other pending tables. *)
        VAR k: INTEGER;  dbg := "";  ip := "i" & Fmt.Int(Target.Integer.size);
        BEGIN
          IF pendingBlockMaps = NIL THEN
            pendingBlockMaps := NEW(RefSeq.T).init();
          END;
          k := pendingBlockMaps.size();
          pendingBlockMaps.addhi(MSIR.InsnBlockMap(i));
          IF dbgEnabled AND locIdx >= 0 THEN
            dbg := ", !dbg !" & Fmt.Int(locIdx);
          END;
          Wr.PutText(wr, "  call void @"
                         & LLHookName(MSIR.ModuleRtHook(curEmitModule, MSIR.RtHook.CheckLoadTracedBlock))
                         & "(ptr ");
          LLOpVal(wr, MSIR.InsnOperand(i, 0));
          Wr.PutText(wr, ", ptr @__m3_blockmap." & Fmt.Int(k) & ", ");
          LLTypedVal(wr, MSIR.InsnOperand(i, 1));
          Wr.PutText(wr, ", " & ip & " " & Fmt.Int(MSIR.InsnBlockStride(i))
                         & ")" & dbg & "\n");
        END;

    | MSIR.Op.GcStore =>
        (* ops[0]=value, ops[1]=slot, ops[2]=container (optional).
           If container is present (heap field store), emit the CM3 dirty-bit
           write barrier before the store.  Module-global stores (no container)
           skip the barrier — they are GC roots tracked via module descriptor. *)
        IF nOps = 3 THEN
          EmitGcWriteBarrier(wr, LLOpValStr(MSIR.InsnOperand(i, 2)), locIdx);
        END;
        Wr.PutText(wr, "  store ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ptr ");
        LLOpVal(wr, MSIR.InsnOperand(i, 1));
        PutTbaa(wr, MSIR.InsnOperand(i, 1), MSIR.ValueType(MSIR.InsnOperand(i, 0)));
        Wr.PutText(wr, "\n");

    | MSIR.Op.IAdd  => EmitBinop(wr, "add",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.ISub  => EmitBinop(wr, "sub",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IMul  => EmitBinop(wr, "mul",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IAnd  => EmitBinop(wr, "and",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IOr   => EmitBinop(wr, "or",   res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IXor  => EmitBinop(wr, "xor",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IShl  => EmitBinop(wr, "shl",  res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.ILShr => EmitBinop(wr, "lshr", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IAShr => EmitBinop(wr, "ashr", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IUDiv => EmitBinop(wr, "udiv", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.IUMod => EmitBinop(wr, "urem", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));

    | MSIR.Op.IAddOverflows, MSIR.Op.ISubOverflows, MSIR.Op.IMulOverflows =>
        (* -OverflowChk's flag: the second field of
           llvm.s{add,sub,mul}.with.overflow *)
        VAR
          x    := MSIR.InsnOperand(i, 0);
          xt   := MSIR.ValueType(x);
          pair := MSIR.ValueName(res) & ".ovf";
          kind : TEXT;
        BEGIN
          CASE MSIR.InsnOp(i) OF
          | MSIR.Op.IAddOverflows => kind := "sadd";
          | MSIR.Op.ISubOverflows => kind := "ssub";
          ELSE                       kind := "smul";
          END;
          Wr.PutText(wr, "  " & pair & " = call {");
          LLType(wr, xt);
          Wr.PutText(wr, ", i1} @llvm." & kind & ".with.overflow.i"
                         & Fmt.Int(MSIR.BitWidth(xt)) & "(");
          LLTypedVal(wr, x);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, MSIR.InsnOperand(i, 1));
          Wr.PutText(wr, ")\n");
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = extractvalue {");
          LLType(wr, xt);
          Wr.PutText(wr, ", i1} " & pair & ", 1\n");
        END;

    | MSIR.Op.IRotL, MSIR.Op.IRotR =>
        VAR
          x      := MSIR.InsnOperand(i, 0);
          n      := MSIR.InsnOperand(i, 1);
          xt     := MSIR.ValueType(x);
          bits   := MSIR.BitWidth(xt);
          fsuf   := "i" & Fmt.Int(bits);
          iname  : TEXT;
        BEGIN
          IF MSIR.InsnOp(i) = MSIR.Op.IRotL
            THEN iname := "llvm.fshl." & fsuf;
            ELSE iname := "llvm.fshr." & fsuf;
          END;
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = call ");
          LLType(wr, xt);
          Wr.PutText(wr, " @" & iname & "(");
          LLTypedVal(wr, x);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, x);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, n);
          Wr.PutText(wr, ")\n");
        END;

    | MSIR.Op.SetUnion, MSIR.Op.SetIntersect, MSIR.Op.SetDifference,
      MSIR.Op.SetSymDifference, MSIR.Op.SetMember, MSIR.Op.SetSingleton,
      MSIR.Op.SetRange =>
        EmitSetOp(wr, i);

    | MSIR.Op.Select =>
        VAR
          cond    := MSIR.InsnOperand(i, 0);
          ifTrue  := MSIR.InsnOperand(i, 1);
          ifFalse := MSIR.InsnOperand(i, 2);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = select ");
          LLTypedVal(wr, cond);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, ifTrue);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, ifFalse);
          Wr.PutText(wr, "\n");
        END;

    | MSIR.Op.AtomicFence =>
        (* A Relaxed fence orders nothing, and LLVM has no "fence
           monotonic": it is no instruction. *)
        IF MSIR.InsnMemOrder(i) # MSIR.MemOrder.Relaxed THEN
          Wr.PutText(wr, "  fence " & MemOrderStr(MSIR.InsnMemOrder(i)) & "\n");
        END;

    | MSIR.Op.AtomicLoad =>
        VAR
          ptr   := MSIR.InsnOperand(i, 0);
          elemT := MSIR.InsnTargetType(i);
          align := AtomicAlign(elemT);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = load atomic ");
          LLType(wr, elemT);
          Wr.PutText(wr, ", ptr ");
          LLOpVal(wr, ptr);
          Wr.PutText(wr, " " & MemOrderStr(MSIR.InsnMemOrder(i)));
          Wr.PutText(wr, ", align " & Fmt.Int(align) & "\n");
        END;

    | MSIR.Op.AtomicStore =>
        VAR
          val   := MSIR.InsnOperand(i, 0);
          ptr   := MSIR.InsnOperand(i, 1);
          elemT := MSIR.ValueType(val);
          align := AtomicAlign(elemT);
        BEGIN
          IF nOps = 3 THEN
            EmitGcWriteBarrier(wr, LLOpValStr(MSIR.InsnOperand(i, 2)), locIdx);
          END;
          Wr.PutText(wr, "  store atomic ");
          LLTypedVal(wr, val);
          Wr.PutText(wr, ", ptr ");
          LLOpVal(wr, ptr);
          Wr.PutText(wr, " " & MemOrderStr(MSIR.InsnMemOrder(i)));
          Wr.PutText(wr, ", align " & Fmt.Int(align) & "\n");
        END;

    | MSIR.Op.AtomicRMW =>
        VAR
          ptr    := MSIR.InsnOperand(i, 0);
          val    := MSIR.InsnOperand(i, 1);
        BEGIN
          IF nOps = 3 THEN
            EmitGcWriteBarrier(wr, LLOpValStr(MSIR.InsnOperand(i, 2)), locIdx);
          END;
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = atomicrmw ");
          Wr.PutText(wr, AtomicRMWOpStr(MSIR.InsnAtomicOp(i)) & " ptr ");
          LLOpVal(wr, ptr);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, val);
          Wr.PutText(wr, " " & MemOrderStr(MSIR.InsnMemOrder(i)) & "\n");
        END;

    | MSIR.Op.AtomicCmpXchg =>
        VAR
          varPtr  := MSIR.InsnOperand(i, 0);
          expPtr  := MSIR.InsnOperand(i, 1);
          desired := MSIR.InsnOperand(i, 2);
          elemT   := MSIR.InsnTargetType(i);
          align   := AtomicAlign(elemT);
          rn      := MSIR.ValueName(res);
          succOrd := MemOrderStr(MSIR.InsnMemOrder(i));
          failOrd := MemOrderStr(MSIR.InsnMemOrder2(i));
        BEGIN
          IF nOps = 4 THEN
            EmitGcWriteBarrier(wr, LLOpValStr(MSIR.InsnOperand(i, 3)), locIdx);
          END;
          (* Load expected value from expected_ptr *)
          Wr.PutText(wr, "  " & rn & ".exp = load ");
          LLType(wr, elemT);
          Wr.PutText(wr, ", ptr ");
          LLOpVal(wr, expPtr);
          Wr.PutText(wr, ", align " & Fmt.Int(align) & "\n");
          (* Do cmpxchg; rn already starts with '%' *)
          Wr.PutText(wr, "  " & rn & ".cx = cmpxchg ptr ");
          LLOpVal(wr, varPtr);
          Wr.PutText(wr, ", ");
          LLType(wr, elemT);
          Wr.PutText(wr, " " & rn & ".exp, ");
          LLTypedVal(wr, desired);
          Wr.PutText(wr, " " & succOrd & " " & failOrd & "\n");
          (* Extract old value *)
          Wr.PutText(wr, "  " & rn & ".old = extractvalue {");
          LLType(wr, elemT);
          Wr.PutText(wr, ", i1} " & rn & ".cx, 0\n");
          (* Extract success flag — this is the MSIR result *)
          Wr.PutText(wr, "  " & rn & " = extractvalue {");
          LLType(wr, elemT);
          Wr.PutText(wr, ", i1} " & rn & ".cx, 1\n");
          (* Store old value back to expected_ptr.  Its read barrier, for
             a traced reference, is the front end's gc.load of expected
             after this (CompareSwap.mg, D30). *)
          Wr.PutText(wr, "  store ");
          LLType(wr, elemT);
          Wr.PutText(wr, " " & rn & ".old, ptr ");
          LLOpVal(wr, expPtr);
          Wr.PutText(wr, ", align " & Fmt.Int(align) & "\n");
        END;

    | MSIR.Op.FAdd => EmitBinop(wr, "fadd", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.FSub => EmitBinop(wr, "fsub", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.FMul => EmitBinop(wr, "fmul", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.FDiv => EmitBinop(wr, "fdiv", res, MSIR.InsnOperand(i,0), MSIR.InsnOperand(i,1));
    | MSIR.Op.FNeg =>
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = fneg ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, "\n");

    | MSIR.Op.FPFloor, MSIR.Op.FPCeil, MSIR.Op.FPRound, MSIR.Op.FPAbs =>
        VAR
          src   := MSIR.InsnOperand(i, 0);
          ftype := MSIR.ValueType(src);
          bits  := MSIR.BitWidth(ftype);
          iname : TEXT;
          fsuf  := "f" & Fmt.Int(bits);
        BEGIN
          CASE MSIR.InsnOp(i) OF
          | MSIR.Op.FPFloor     => iname := "llvm.floor.";
          | MSIR.Op.FPCeil      => iname := "llvm.ceil.";
          | MSIR.Op.FPAbs       => iname := "llvm.fabs.";
          ELSE
            (* ROUND breaks ties per FloatMode.RoundDefault (NearestElseEven).
               llvm.rint gives that under the default rounding mode, and,
               unlike llvm.roundeven, its x86_64 libcall (rint/rintf) exists
               in macOS libm, which has no roundeven. *)
            iname := "llvm.rint.";
          END;
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = call ");
          LLType(wr, ftype);
          Wr.PutText(wr, " @" & iname & fsuf & "(");
          LLTypedVal(wr, src);
          Wr.PutText(wr, ")\n");
        END;

    | MSIR.Op.ICmp =>
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = icmp ");
        Wr.PutText(wr, CmpPredText(MSIR.InsnCmpPred(i)));
        Wr.PutText(wr, " ");
        LLType(wr, MSIR.ValueType(MSIR.InsnOperand(i, 0)));
        Wr.PutText(wr, " ");
        LLOpVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        LLOpVal(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, "\n");

    | MSIR.Op.FCmp =>
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = fcmp ");
        Wr.PutText(wr, FCmpPredText(MSIR.InsnFCmpPred(i)));
        Wr.PutText(wr, " ");
        LLType(wr, MSIR.ValueType(MSIR.InsnOperand(i, 0)));
        Wr.PutText(wr, " ");
        LLOpVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", ");
        LLOpVal(wr, MSIR.InsnOperand(i, 1));
        Wr.PutText(wr, "\n");

    | MSIR.Op.Br =>
        Wr.PutText(wr, "  br label %");
        Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, 0)));
        Wr.PutText(wr, "\n");

    | MSIR.Op.CondBr =>
        Wr.PutText(wr, "  br i1 ");
        LLOpVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", label %");
        Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, 0)));
        Wr.PutText(wr, ", label %");
        Wr.PutText(wr, MSIR.BlockLabel(MSIR.InsnBrTarget(i, 1)));
        CASE MSIR.InsnUsual(i) OF
        | MSIR.Usual.Unknown =>
        | MSIR.Usual.True    => Wr.PutText(wr, UsuallyTrue);
        | MSIR.Usual.False   => Wr.PutText(wr, UsuallyFalse);
        END;
        Wr.PutText(wr, "\n");

    | MSIR.Op.Ret =>
        IF nOps = 0 THEN
          Wr.PutText(wr, "  ret void\n");
        ELSE
          Wr.PutText(wr, "  ret ");
          LLTypedVal(wr, MSIR.InsnOperand(i, 0));
          Wr.PutText(wr, "\n");
        END;

    | MSIR.Op.Unreachable =>
        Wr.PutText(wr, "  unreachable\n");

    | MSIR.Op.Call =>
        VAR callee := MSIR.InsnCallee(i);
            sig    := CSigOf(callee);
        BEGIN
          IF sig # NIL THEN
            EmitCCall(wr, i, res, callee, sig, NIL, NIL, locIdx);
            RETURN;
          END;
          Wr.PutText(wr, "  ");
          IF res # NIL THEN Wr.PutText(wr, MSIR.ValueName(res) & " = ") END;
          Wr.PutText(wr, "call " & ResultExt(MSIR.ProcResultType(callee)));
          LLType(wr, MSIR.ProcResultType(callee));
          Wr.PutText(wr, " @");
          Wr.PutText(wr, LLSymbol(callee));
          Wr.PutText(wr, "(");
          FOR k := 0 TO nOps - 1 DO
            IF k > 0 THEN Wr.PutText(wr, ", ") END;
            LLArg(wr, MSIR.InsnOperand(i, k), CalleeMode(callee, k),
                  CalleeType(callee, k));
          END;
          IF locIdx >= 0
            THEN Wr.PutText(wr, "), !dbg !" & Fmt.Int(locIdx) & "\n");
            ELSE Wr.PutText(wr, ")\n");
          END;
          IF MSIR.InsnOnce(i) THEN  (* a memcpy or memmove *)
            WITH n = MSIR.InsnOperand(i, 2) DO
              IF MSIR.GetValueKind(n) = MSIR.ValueKind.ConstInt
                AND MSIR.IntValFits(n)
                THEN EmitKeepCopy(wr, MSIR.InsnOperand(i, 0), MSIR.GetIntVal(n), locIdx);
                ELSE EmitKeepCopy(wr, MSIR.InsnOperand(i, 0), -1, locIdx);
              END;
            END;
          END;
        END;

    | MSIR.Op.Invoke =>
        VAR
          callee  := MSIR.InsnCallee(i);
          normalB := MSIR.InsnBrTarget(i, 0);
          unwindB := MSIR.InsnBrTarget(i, 1);
          sig     := CSigOf(callee);
        BEGIN
          IF sig # NIL THEN
            EmitCCall(wr, i, res, callee, sig, normalB, unwindB, locIdx);
            RETURN;
          END;
          Wr.PutText(wr, "  ");
          IF res # NIL THEN Wr.PutText(wr, MSIR.ValueName(res) & " = ") END;
          Wr.PutText(wr, "invoke " & ResultExt(MSIR.ProcResultType(callee)));
          LLType(wr, MSIR.ProcResultType(callee));
          Wr.PutText(wr, " @");
          Wr.PutText(wr, LLSymbol(callee));
          Wr.PutText(wr, "(");
          FOR k := 0 TO nOps - 1 DO
            IF k > 0 THEN Wr.PutText(wr, ", ") END;
            LLArg(wr, MSIR.InsnOperand(i, k), CalleeMode(callee, k),
                  CalleeType(callee, k));
          END;
          Wr.PutText(wr, ")\n");
          Wr.PutText(wr, "          to label %");
          Wr.PutText(wr, MSIR.BlockLabel(normalB));
          Wr.PutText(wr, " unwind label %");
          Wr.PutText(wr, MSIR.BlockLabel(unwindB));
          IF locIdx >= 0
            THEN Wr.PutText(wr, ", !dbg !" & Fmt.Int(locIdx) & "\n");
            ELSE Wr.PutText(wr, "\n");
          END;
        END;

    | MSIR.Op.PtrAdd, MSIR.Op.FieldAddr =>
        (* getelementptr i8, ptr %base, i{AP} N — advances base by N bytes.
           field.addr too, until its field's identity gives alias
           information (O25 step 2). *)
        VAR
          baseV := MSIR.InsnOperand(i, 0);
          idx   := MSIR.InsnExtractIdx(i);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = getelementptr i8, ptr ");
          LLOpVal(wr, baseV);
          Wr.PutText(wr, ", " & ap & " " & Fmt.Int(idx) & "\n");
        END;

    | MSIR.Op.PtrAddDyn =>
        (* getelementptr inbounds i8, ptr %base, i{AP} %offset — dynamic byte-offset ptr arith *)
        VAR
          baseV   := MSIR.InsnOperand(i, 0);
          offsetV := MSIR.InsnOperand(i, 1);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = getelementptr inbounds i8, ptr ");
          LLOpVal(wr, baseV);
          Wr.PutText(wr, ", ");
          LLTypedVal(wr, offsetV);
          Wr.PutText(wr, "\n");
        END;

    | MSIR.Op.CallIndirect =>
        (* ops[0]=fn, ops[1..n-1]=args; targetType=return type *)
        VAR
          fnV   := MSIR.InsnOperand(i, 0);
          rtype := MSIR.InsnTargetType(i);
        BEGIN
          Wr.PutText(wr, "  ");
          IF res # NIL THEN Wr.PutText(wr, MSIR.ValueName(res) & " = ") END;
          Wr.PutText(wr, "call " & ResultExt(rtype));
          IF rtype # NIL THEN LLType(wr, rtype) ELSE Wr.PutText(wr, "void") END;
          Wr.PutText(wr, " ");
          LLOpVal(wr, fnV);
          Wr.PutText(wr, "(");
          FOR k := 1 TO nOps - 1 DO
            IF k > 1 THEN Wr.PutText(wr, ", ") END;
            LLArg(wr, MSIR.InsnOperand(i, k), MSIR.InsnArgMode(i, k - 1));
          END;
          IF locIdx >= 0
            THEN Wr.PutText(wr, "), !dbg !" & Fmt.Int(locIdx) & "\n");
            ELSE Wr.PutText(wr, ")\n");
          END;
        END;

    | MSIR.Op.InvokeIndirect =>
        VAR
          fnV     := MSIR.InsnOperand(i, 0);
          rtype   := MSIR.InsnTargetType(i);
          normalB := MSIR.InsnBrTarget(i, 0);
          unwindB := MSIR.InsnBrTarget(i, 1);
        BEGIN
          Wr.PutText(wr, "  ");
          IF res # NIL THEN Wr.PutText(wr, MSIR.ValueName(res) & " = ") END;
          Wr.PutText(wr, "invoke " & ResultExt(rtype));
          IF rtype # NIL THEN LLType(wr, rtype) ELSE Wr.PutText(wr, "void") END;
          Wr.PutText(wr, " ");
          LLOpVal(wr, fnV);
          Wr.PutText(wr, "(");
          FOR k := 1 TO nOps - 1 DO
            IF k > 1 THEN Wr.PutText(wr, ", ") END;
            LLArg(wr, MSIR.InsnOperand(i, k), MSIR.InsnArgMode(i, k - 1));
          END;
          Wr.PutText(wr, ")\n");
          Wr.PutText(wr, "          to label %");
          Wr.PutText(wr, MSIR.BlockLabel(normalB));
          Wr.PutText(wr, " unwind label %");
          Wr.PutText(wr, MSIR.BlockLabel(unwindB));
          IF locIdx >= 0
            THEN Wr.PutText(wr, ", !dbg !" & Fmt.Int(locIdx) & "\n");
            ELSE Wr.PutText(wr, "\n");
          END;
        END;

    | MSIR.Op.LandingPad =>
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = landingpad ");
        LLType(wr, MSIR.ValueType(res));
        Wr.PutText(wr, "\n");
        IF MSIR.InsnIsCleanup(i) THEN
          Wr.PutText(wr, "          cleanup\n");
        ELSE
          Wr.PutText(wr, "          catch ptr @_ZTI6_M3Exc\n");
        END;

    | MSIR.Op.ExtractValue =>
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = extractvalue ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, ", " & Fmt.Int(MSIR.InsnExtractIdx(i)) & "\n");

    | MSIR.Op.Resume =>
        Wr.PutText(wr, "  resume ");
        LLTypedVal(wr, MSIR.InsnOperand(i, 0));
        Wr.PutText(wr, "\n");

    | MSIR.Op.ArrayElemAddr =>
        VAR
          arrV      := MSIR.InsnOperand(i, 0);
          idxV      := MSIR.InsnOperand(i, 1);
          arrT      := MSIR.ValueType(arrV);
          fixedArrT : MSIR.T;
        BEGIN
          IF MSIR.Kind(arrT) = MSIR.TypeKind.Ptr THEN
            fixedArrT := MSIR.EltType(arrT);
          ELSE
            fixedArrT := arrT;
          END;
          Wr.PutText(wr, "  " & MSIR.ValueName(res));
          Wr.PutText(wr, " = getelementptr inbounds ");
          LLType(wr, fixedArrT);
          Wr.PutText(wr, ", ptr ");
          LLOpVal(wr, arrV);
          Wr.PutText(wr, ", " & ap & " 0, ");
          LLTypedVal(wr, idxV);
          Wr.PutText(wr, "\n");
        END;

    | MSIR.Op.OpenArraySize =>
        VAR
          oaV  := MSIR.InsnOperand(i, 0);
          dimV := MSIR.InsnOperand(i, 1);
          dim  := MSIR.GetIntVal(dimV);
          oaT  := MSIR.ValueType(oaV);
        BEGIN
          Wr.PutText(wr, "  " & MSIR.ValueName(res));
          Wr.PutText(wr, " = extractvalue ");
          LLType(wr, oaT); Wr.PutText(wr, " "); LLOpVal(wr, oaV);
          Wr.PutText(wr, ", " & Fmt.Int(dim + 1) & "\n");
        END;

    | MSIR.Op.Convert =>
        VAR
          src     := MSIR.InsnOperand(i, 0);
          srcT    := MSIR.ValueType(src);
          dstT    := MSIR.InsnTargetType(i);
          srcBits := MSIR.BitWidth(srcT);
          dstBits := MSIR.BitWidth(dstT);
          convOp  : TEXT;
        BEGIN
          IF dstT = NIL THEN dstT := MSIR.ValueType(res) END;
          VAR
            srcIsPtr   := MSIR.Kind(srcT) = MSIR.TypeKind.Ptr
                       OR MSIR.Kind(srcT) = MSIR.TypeKind.GcRef
                       OR MSIR.Kind(srcT) = MSIR.TypeKind.GcSlot;
            dstIsPtr   := MSIR.Kind(dstT) = MSIR.TypeKind.Ptr
                       OR MSIR.Kind(dstT) = MSIR.TypeKind.GcRef
                       OR MSIR.Kind(dstT) = MSIR.TypeKind.GcSlot;
            srcIsFloat := MSIR.Kind(srcT) = MSIR.TypeKind.F32
                       OR MSIR.Kind(srcT) = MSIR.TypeKind.F64
                       OR MSIR.Kind(srcT) = MSIR.TypeKind.F128;
            dstIsFloat := MSIR.Kind(dstT) = MSIR.TypeKind.F32
                       OR MSIR.Kind(dstT) = MSIR.TypeKind.F64
                       OR MSIR.Kind(dstT) = MSIR.TypeKind.F128;
          BEGIN
            IF srcIsPtr AND dstBits > 0 THEN
              IF dstIsFloat THEN
                (* ptr → float LOOPHOLE: ptrtoint ptr to i<dstBits>, bitcast to float *)
                VAR tmpName := MSIR.ValueName(res) & ".pi";
                    intT    := MSIR.TI(dstBits);
                BEGIN
                  Wr.PutText(wr, "  " & tmpName & " = ptrtoint ");
                  LLTypedVal(wr, src);
                  Wr.PutText(wr, " to "); LLType(wr, intT); Wr.PutText(wr, "\n");
                  Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = bitcast ");
                  LLType(wr, intT); Wr.PutText(wr, " " & tmpName);
                  Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
                END;
              ELSE
                Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = ptrtoint ");
                LLTypedVal(wr, src);
                Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
              END;
            ELSIF srcBits > 0 AND dstIsPtr THEN
              IF srcIsFloat THEN
                (* float → ptr LOOPHOLE: bitcast float to i<srcBits>, inttoptr to ptr *)
                VAR tmpName := MSIR.ValueName(res) & ".fp";
                    intT    := MSIR.TI(srcBits);
                BEGIN
                  Wr.PutText(wr, "  " & tmpName & " = bitcast ");
                  LLTypedVal(wr, src);
                  Wr.PutText(wr, " to "); LLType(wr, intT); Wr.PutText(wr, "\n");
                  Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = inttoptr ");
                  LLType(wr, intT); Wr.PutText(wr, " " & tmpName);
                  Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
                END;
              ELSIF srcBits < Target.Address.size THEN
                (* an integer narrower than an address extends by its
                   signedness, as an integer widens (MSIR.BuildConvert;
                   Tony, 2026-12-20), then becomes one: inttoptr alone
                   would zero-extend *)
                VAR tmpName := MSIR.ValueName(res) & ".ext";
                    extOp   := "zext";
                BEGIN
                  IF MSIR.IsSignedInt(srcT) THEN extOp := "sext" END;
                  Wr.PutText(wr, "  " & tmpName & " = " & extOp & " ");
                  LLTypedVal(wr, src);
                  Wr.PutText(wr, " to "); LLType(wr, MSIR.TI(Target.Address.size));
                  Wr.PutText(wr, "\n");
                  Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = inttoptr ");
                  LLType(wr, MSIR.TI(Target.Address.size));
                  Wr.PutText(wr, " " & tmpName & " to "); LLType(wr, dstT);
                  Wr.PutText(wr, "\n");
                END;
              ELSE
                Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = inttoptr ");
                LLTypedVal(wr, src);
                Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
              END;
            ELSIF srcBits > 0 AND dstBits > 0
                  AND NOT srcIsFloat AND dstIsFloat AND srcBits # dstBits THEN
              (* Int → Float LOOPHOLE with size mismatch:
                 resize integer to match float bit width, then bitcast. *)
              VAR
                tmpName  := MSIR.ValueName(res) & ".ri";
                resizeOp : TEXT;
                intT     := MSIR.TI(dstBits);
              BEGIN
                IF srcBits > dstBits THEN resizeOp := "trunc"
                ELSE                      resizeOp := "zext"
                END;
                Wr.PutText(wr, "  " & tmpName & " = " & resizeOp & " ");
                LLTypedVal(wr, src);
                Wr.PutText(wr, " to "); LLType(wr, intT); Wr.PutText(wr, "\n");
                Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = bitcast ");
                LLType(wr, intT); Wr.PutText(wr, " " & tmpName);
                Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
              END;
            ELSIF srcBits > 0 AND dstBits > 0
                  AND srcIsFloat AND NOT dstIsFloat AND srcBits # dstBits THEN
              (* Float → Int LOOPHOLE with size mismatch:
                 bitcast float to same-size integer, then resize. *)
              VAR
                tmpName  := MSIR.ValueName(res) & ".ri";
                resizeOp : TEXT;
                intT     := MSIR.TI(srcBits);
              BEGIN
                IF srcBits > dstBits THEN resizeOp := "trunc"
                ELSE                      resizeOp := "zext"
                END;
                Wr.PutText(wr, "  " & tmpName & " = bitcast ");
                LLTypedVal(wr, src);
                Wr.PutText(wr, " to "); LLType(wr, intT); Wr.PutText(wr, "\n");
                Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = " & resizeOp & " ");
                LLType(wr, intT); Wr.PutText(wr, " " & tmpName);
                Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
              END;
            ELSE
              (* Int ↔ Int or same-size float ↔ int: single cast. *)
              IF srcBits > 0 AND dstBits > 0 THEN
                (* widening by the source's signedness (MSIR.BuildConvert) *)
                IF    dstBits > srcBits AND MSIR.IsSignedInt(srcT) THEN
                  convOp := "sext";
                ELSIF dstBits > srcBits THEN convOp := "zext";
                ELSIF dstBits < srcBits THEN convOp := "trunc";
                ELSE                        convOp := "bitcast";
                END;
              ELSE
                convOp := "bitcast";
              END;
              Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = " & convOp & " ");
              LLTypedVal(wr, src);
              Wr.PutText(wr, " to "); LLType(wr, dstT); Wr.PutText(wr, "\n");
            END;
          END;
        END;

    | MSIR.Op.SIToFP, MSIR.Op.FPToSI,
      MSIR.Op.FPExt,  MSIR.Op.FPTrunc,
      MSIR.Op.ZExt,   MSIR.Op.SExt, MSIR.Op.INarrow =>
        VAR
          src    := MSIR.InsnOperand(i, 0);
          dstT   := MSIR.ValueType(res);
          llop   : TEXT;
        BEGIN
          CASE MSIR.InsnOp(i) OF
          | MSIR.Op.SIToFP  => llop := "sitofp";
          | MSIR.Op.FPToSI  => llop := "fptosi";
          | MSIR.Op.FPExt   => llop := "fpext";
          | MSIR.Op.FPTrunc => llop := "fptrunc";
          | MSIR.Op.ZExt    => llop := "zext";
          | MSIR.Op.SExt    => llop := "sext";
          | MSIR.Op.INarrow   => llop := "trunc";
          ELSE                  llop := "bitcast";
          END;
          Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = " & llop & " ");
          LLTypedVal(wr, src);
          Wr.PutText(wr, " to ");
          LLType(wr, dstT);
          Wr.PutText(wr, "\n");
        END;

    | MSIR.Op.Typecase =>
        (* Emit the RTHooks__ScanTypecase call and a switch on the result.
           The type table (@tc.table.N) is a mutable global (ScanTypecase
           lazily fills the defn pointer) collected in pendingTC and emitted
           after all function definitions. *)
        VAR
          nClauses := MSIR.InsnTypecaseClauseCount(i);
          refV     := MSIR.InsnOperand(i, 0);
          tblN     : TEXT;
          tblName  : TEXT;
          idxName  : TEXT;
          uids     : REF ARRAY OF INTEGER;
        BEGIN
          INC(tcN);
          tblN    := Fmt.Int(tcN);
          tblName := "@tc.table." & tblN;
          idxName := "%__tc_idx." & tblN;

          (* Collect UIDs for the pending type table. *)
          uids := NEW(REF ARRAY OF INTEGER, nClauses);
          FOR k := 0 TO nClauses - 1 DO
            uids[k] := MSIR.InsnTypecaseClause(i, k).uid;
          END;
          IF pendingTC = NIL THEN pendingTC := NEW(RefSeq.T).init() END;
          VAR ent := NEW(TCEntry);
          BEGIN
            ent.name := tblName;
            ent.uids := uids;
            pendingTC.addhi(ent);
          END;

          (* Call ScanTypecase(ref, table) → index via registered hook proc. *)
          Wr.PutText(wr, "  " & idxName & " = call i64 @"
                         & LLHookName(MSIR.ModuleRtHook(curEmitModule, MSIR.RtHook.ScanTypecase))
                         & "(ptr ");
          LLOpVal(wr, refV);
          Wr.PutText(wr, ", ptr " & tblName & ")\n");

          (* Switch on index: ELSE clause is the default (last clause). *)
          VAR elseClause := MSIR.InsnTypecaseClause(i, nClauses - 1);
          BEGIN
            Wr.PutText(wr, "  switch i64 " & idxName & ", label %");
            Wr.PutText(wr, MSIR.BlockLabel(elseClause.block) & " [\n");
            FOR k := 0 TO nClauses - 2 DO  (* non-ELSE clauses *)
              VAR cl := MSIR.InsnTypecaseClause(i, k);
              BEGIN
                Wr.PutText(wr, "    i64 " & Fmt.Int(k) & ", label %");
                Wr.PutText(wr, MSIR.BlockLabel(cl.block) & "\n");
              END;
            END;
            Wr.PutText(wr, "  ]\n");
          END;
        END;

    | MSIR.Op.Case =>
        (* LLVM's switch takes single values, so a case whose range is
           wide is tested first, by compares; the rest become the switch's
           cases, and LLVM chooses a table or a search. *)
        VAR
          sel  := MSIR.InsnOperand(i, 0);
          ty   := LLTypeText(MSIR.ValueType(sel));
          sgn  := MSIR.IsSignedInt(MSIR.ValueType(sel));
          n    := MSIR.InsnCaseLabelCount(i);
          pfx  : TEXT;
        BEGIN
          INC(caseN);
          pfx := "__case." & Fmt.Int(caseN) & ".";
          FOR k := 0 TO n - 1 DO
            VAR cs := MSIR.InsnCaseLabel(i, k);  v := "%" & pfx & Fmt.Int(k);
            BEGIN
              IF IsWide(cs) THEN
                Wr.PutText(wr, "  " & v & ".ge = icmp ");
                IF sgn THEN Wr.PutText(wr, "sge ") ELSE Wr.PutText(wr, "uge ") END;
                Wr.PutText(wr, ty & " ");
                LLOpVal(wr, sel);
                Wr.PutText(wr, ", " & Fmt.Int(cs.lo) & "\n");
                Wr.PutText(wr, "  " & v & ".le = icmp ");
                IF sgn THEN Wr.PutText(wr, "sle ") ELSE Wr.PutText(wr, "ule ") END;
                Wr.PutText(wr, ty & " ");
                LLOpVal(wr, sel);
                Wr.PutText(wr, ", " & Fmt.Int(cs.hi) & "\n");
                Wr.PutText(wr, "  " & v & ".in = and i1 " & v & ".ge, " & v & ".le\n");
                Wr.PutText(wr, "  br i1 " & v & ".in, label %" & MSIR.BlockLabel(cs.block)
                               & ", label %" & pfx & Fmt.Int(k) & ".no\n");
                Wr.PutText(wr, pfx & Fmt.Int(k) & ".no:\n");
              END;
            END;
          END;
          Wr.PutText(wr, "  switch " & ty & " ");
          LLOpVal(wr, sel);
          Wr.PutText(wr, ", label %" & MSIR.BlockLabel(MSIR.InsnCaseDefault(i)) & " [\n");
          FOR k := 0 TO n - 1 DO
            VAR cs := MSIR.InsnCaseLabel(i, k);
            BEGIN
              IF NOT IsWide(cs) THEN
                FOR x := cs.lo TO cs.hi DO
                  Wr.PutText(wr, "    " & ty & " " & Fmt.Int(x) & ", label %"
                                 & MSIR.BlockLabel(cs.block) & "\n");
                END;
              END;
            END;
          END;
          Wr.PutText(wr, "  ]\n");
        END;

    ELSE
        (* an op with no lowering: Expand or MSIREH should have removed it;
           fail rather than drop the instruction *)
        <* ASSERT FALSE, "MSIRToLLVM: no lowering for op "
                           & MSIRPrinter.OpText(op) *>
    END;
  END EmitInsn;

(*------------------------------------------------------- block emission *)

PROCEDURE EmitBlock(wr: Wr.T;  b: MSIR.Block) =
  VAR n := MSIR.BlockInsnCount(b);
  BEGIN
    Wr.PutText(wr, MSIR.BlockLabel(b) & ":\n");
    FOR k := 0 TO n - 1 DO
      EmitInsnDbg(wr, MSIR.BlockInsn(b, k));
    END;
    (* Ensure block is terminated (should always be, but guard anyway) *)
    IF n = 0 OR NOT MSIR.BlockIsTerminated(b) THEN
      Wr.PutText(wr, "  unreachable\n");
    END;
  END EmitBlock;

(*---------------------------------------------- extern proc collection *)

PROCEDURE ProcSeen(procs: RefSeq.T;  p: MSIR.Proc): BOOLEAN =
  (* Deduplicate by name — procMap overflow can create multiple distinct stubs
     for the same external function; name equality prevents duplicate declares. *)
  VAR pName := MSIR.ProcName(p);
  BEGIN
    FOR i := 0 TO procs.size() - 1 DO
      VAR q: MSIR.Proc := procs.get(i);
      BEGIN
        IF q = p THEN RETURN TRUE END;
        VAR qName := MSIR.ProcName(q); BEGIN
          IF pName # NIL AND qName # NIL AND Text.Equal(qName, pName) THEN
            RETURN TRUE
          END;
        END;
      END;
    END;
    RETURN FALSE;
  END ProcSeen;

PROCEDURE IsModuleProc(m: MSIR.Module;  p: MSIR.Proc): BOOLEAN =
  (* TRUE if p is defined in this module (appears in module's proc list). *)
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      IF MSIR.ModuleProc(m, i) = p THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsModuleProc;

(* Does runtime hook p need a declare of its own?  Only if bound (a hook
   the module does not use is NIL), not defined in this module
   (RTCollector defines the barriers), and not already declared as an
   ordinary extern (a module that also calls the hook directly): LLVM 22+
   rejects a second declare or a declare plus define. *)
PROCEDURE NeedsDeclare(m: MSIR.Module;  externs: RefSeq.T;  p: MSIR.Proc): BOOLEAN =
  BEGIN
    RETURN p # NIL AND NOT IsModuleProc(m, p) AND NOT ProcSeen(externs, p);
  END NeedsDeclare;

PROCEDURE MaybeAddExtern(m: MSIR.Module;  externs: RefSeq.T;  p: MSIR.Proc) =
  (* LLVM 22+ disallows 'declare' + 'define' for the same symbol in one module.
     Use LLSymbol comparison (not raw ProcName) because a forward-reference stub
     may carry the fully-qualified name (e.g. "RTAllocator__GetTraced") while the
     module proc has the short name ("GetTraced"); raw name comparison misses this.
     Also skip the module's own _I3 binder: EmitModuleInfo always define[weak]s it,
     so a preceding 'declare' would be an LLVM 22 redefinition error. *)
  VAR sym: TEXT;
  BEGIN
    IF p = NIL OR MSIR.ProcName(p) = NIL OR IsModuleProc(m, p) OR ProcSeen(externs, p) THEN RETURN END;
    sym := LLSymbol(p);
    IF Text.Equal(sym, MSIR.ModuleName(m) & "_I3") THEN RETURN END;
    (* Likewise skip the unit's own _M3 binder wrapper: a non-interface unit
       always define's @<Mod>_M3 (EmitModuleBinder), so an extern stub that
       LLSymbol resolves to it (the unit calling its own binder via, e.g.,
       RTLinkerX) must not also emit a 'declare'. *)
    IF NOT MSIR.ModuleIsInterface(m)
       AND Text.Equal(sym, MSIR.ModuleName(m) & "_M3") THEN RETURN END;
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      IF Text.Equal(LLSymbol(MSIR.ModuleProc(m, i)), sym) THEN RETURN END;
    END;
    externs.addhi(p);
  END MaybeAddExtern;

PROCEDURE ScanConstForExterns(m: MSIR.Module;  externs: RefSeq.T;  v: MSIR.Value) =
  (* Recursively add extern declarations for every external proc reachable as a
     ConstProc, including ones nested inside constant aggregates (ConstStruct /
     ConstAggArray) — e.g. a record/array global const-initialised with proc
     values.  Aggregate elements are read with the same GetConstStructField*
     API the emitter uses for both aggregate kinds. *)
  BEGIN
    IF v = NIL THEN RETURN END;
    CASE MSIR.GetValueKind(v) OF
    | MSIR.ValueKind.ConstProc =>
        MaybeAddExtern(m, externs, MSIR.GetConstProc(v));
    | MSIR.ValueKind.ConstStruct, MSIR.ValueKind.ConstAggArray =>
        FOR i := 0 TO MSIR.GetConstStructFieldCount(v) - 1 DO
          ScanConstForExterns(m, externs, MSIR.GetConstStructField(v, i));
        END;
    ELSE
      (* leaf non-proc constant / non-const value: nothing to declare *)
    END;
  END ScanConstForExterns;

PROCEDURE CollectExterns(m: MSIR.Module;  externs: RefSeq.T) =
  (* Walk all insns in all internal procs.  Collect:
     (a) external direct callees (Call/Invoke),
     (b) external procs used as ConstProc values (function-pointer args),
     (c) external procs referenced by const-initialised module globals — these
         live in the module global-init list (emitted by EmitGlobalInitCtor as
         a separate ctor), NOT in any ModuleProc, so they are invisible to the
         per-proc insn walk (p031: @ProcInst__Val1 used-but-undeclared). *)
  VAR
    np  := MSIR.ModuleProcCount(m);
    p   : MSIR.Proc;
    nb  : INTEGER;
    b   : MSIR.Block;
    ni  : INTEGER;
    ins : MSIR.Insn;
    nop : INTEGER;
  BEGIN
    FOR pi := 0 TO np - 1 DO
      p  := MSIR.ModuleProc(m, pi);
      nb := MSIR.ProcBlockCount(p);
      FOR bi := 0 TO nb - 1 DO
        b  := MSIR.ProcBlock(p, bi);
        ni := MSIR.BlockInsnCount(b);
        FOR ii := 0 TO ni - 1 DO
          ins := MSIR.BlockInsn(b, ii);
          (* (a) Direct callees. *)
          IF MSIR.InsnOp(ins) = MSIR.Op.Call OR
             MSIR.InsnOp(ins) = MSIR.Op.Invoke THEN
            MaybeAddExtern(m, externs, MSIR.InsnCallee(ins));
          END;
          (* (b) ConstProc operands — external procs used as function-pointer
                 values, including ones nested in constant aggregates. *)
          nop := MSIR.InsnOperandCount(ins);
          FOR oi := 0 TO nop - 1 DO
            ScanConstForExterns(m, externs, MSIR.InsnOperand(ins, oi));
          END;
        END;
      END;
    END;
    (* (c) Const-initialised module globals (EmitGlobalInitCtor stores). *)
    FOR gi := 0 TO MSIR.ModuleGlobalInitCount(m) - 1 DO
      ScanConstForExterns(m, externs, MSIR.ModuleGlobalInitValue(m, gi));
    END;
    (* (d) Constant arrays (the "CONST array globals"): their elements can be
           external procs, e.g. CONST Inhale = ARRAY OF Inhale_t
           {M3CG_BinRd.Inhale, M3CG_Rd.Inhale} (m3cgcat, B42). *)
    FOR ci := 0 TO MSIR.ModuleConstArrayCount(m) - 1 DO
      VAR ca := MSIR.ModuleConstArray(m, ci);
      BEGIN
        FOR ei := 0 TO MSIR.ConstArrayEltCount(ca) - 1 DO
          ScanConstForExterns(m, externs, MSIR.ConstArrayElt(ca, ei));
        END;
      END;
    END;
  END CollectExterns;

(*-------------------------------------------------- proc signature emit *)

(* The size in bytes LLVM gives a value of type t in memory (its alloc
   size), with the natural layout LLType's structs have. *)
PROCEDURE LLSize(t: MSIR.T): INTEGER =
  VAR off, a, bw: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN 0 END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.Struct =>
        off := 0;
        FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
          VAR ft := MSIR.StructField(t, i).type;
          BEGIN
            a := FieldAlign(ft);
            off := ((off + a - 1) DIV a) * a + LLSize(ft);
          END;
        END;
        a := FieldAlign(t);
        RETURN ((off + a - 1) DIV a) * a;
    | MSIR.TypeKind.FixedArray =>
        RETURN MSIR.FixedArrayLen(t) * LLSize(MSIR.FixedArrayElt(t));
    | MSIR.TypeKind.IWide =>
        RETURN WideWords(t) * WideUnit(t) DIV 8;
    | MSIR.TypeKind.OpenArray =>
        RETURN Target.Address.bytes
                 + MSIR.OpenArrayRank(t) * Target.Integer.bytes;
    | MSIR.TypeKind.I1 => RETURN 1;
    | MSIR.TypeKind.F32 => RETURN 4;
    | MSIR.TypeKind.F64 => RETURN 8;
    | MSIR.TypeKind.F128 => RETURN 16;
    ELSE
      bw := MSIR.BitWidth(t);
      IF bw <= 0 THEN RETURN Target.Address.bytes END;  (* pointers etc. *)
      a := 1;
      WHILE a * 8 < bw DO a := a * 2 END;
      RETURN a;
    END;
  END LLSize;

(* The alignment of a struct field of type t as LLMemType writes it: a
   wide set is an array of words. *)
PROCEDURE FieldAlign(t: MSIR.T): INTEGER =
  VAR a: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN 1 END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.IWide => RETURN WideUnit(t) DIV 8;
    | MSIR.TypeKind.FixedArray => RETURN FieldAlign(MSIR.FixedArrayElt(t));
    | MSIR.TypeKind.Struct =>
        a := 1;
        FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
          a := MAX(a, FieldAlign(MSIR.StructField(t, i).type));
        END;
        RETURN a;
    ELSE RETURN NaturalAlign(t);
    END;
  END FieldAlign;

(* The attributes of a parameter or argument of mode mode and type t: on
   the hidden result pointer and a Copied formal's (MSIR.ParamMode), what
   the convention guarantees, so LLVM can forward a call's destination
   into it as it would with sret (MSIR-design, contract item 4).  The
   caller's temporary is fresh and the callee writes it whole: noalias,
   writable.  A Copied actual is only read, by the callee's copy; it may
   be the actual of a VAR formal too, so it is not noalias.  Neither
   pointer outlives the call.  The alignment is the one Modula-3 lays the
   type out at, which a designator has. *)
(* The target's C convention (MSIRCAbi), for the module being lowered. *)
VAR cAbi := MSIRCAbi.ABI.None;

PROCEDURE ExtAttr(e: MSIRCAbi.Ext): TEXT =
  BEGIN
    CASE e OF
    | MSIRCAbi.Ext.None  => RETURN "";
    | MSIRCAbi.Ext.Sign  => RETURN " signext";
    | MSIRCAbi.Ext.Zero  => RETURN " zeroext";
    | MSIRCAbi.Ext.NoExt => RETURN " noext";
    END;
  END ExtAttr;

(* A narrow integer argument or result is extended as the target's C
   convention says (MSIRCAbi.Extension), at every procedure, call and
   declaration, from the signedness MSIR's type gives it: C calls a
   Modula-3 procedure passed to it, and Modula-3 calls a C function
   through a procedure value, by the one convention.  ParamExt follows a
   parameter's type; ResultExt precedes a result's type. *)
PROCEDURE ParamExt(t: MSIR.T): TEXT =
  BEGIN
    RETURN ExtAttr(MSIRCAbi.Extension(cAbi, t));
  END ParamExt;

PROCEDURE ResultExt(t: MSIR.T): TEXT =
  VAR e := ExtAttr(MSIRCAbi.Extension(cAbi, t));
  BEGIN
    IF Text.Empty(e) THEN RETURN "" END;
    RETURN Text.Sub(e, 1) & " ";
  END ResultExt;

PROCEDURE LLParamAttrs(wr: Wr.T;  mode: MSIR.ParamMode;  t: MSIR.T) =
  VAR elt: MSIR.T;  a: INTEGER;
  BEGIN
    IF mode = MSIR.ParamMode.ByValue THEN
      Wr.PutText(wr, ParamExt(t));
      RETURN;
    END;
    IF mode # MSIR.ParamMode.Result AND mode # MSIR.ParamMode.Copied THEN
      RETURN;
    END;
    IF t = NIL OR MSIR.Kind(t) # MSIR.TypeKind.Ptr THEN RETURN END;
    elt := MSIR.EltType(t);
    IF mode = MSIR.ParamMode.Result
      THEN Wr.PutText(wr, " noalias captures(none) writable");
      ELSE Wr.PutText(wr, " readonly captures(none)");
    END;
    IF LLSize(elt) > 0 THEN  (* LLVM refuses dereferenceable(0) *)
      Wr.PutText(wr, " dereferenceable(" & Fmt.Int(LLSize(elt)) & ")");
    END;
    IF MSIR.Kind(elt) = MSIR.TypeKind.IWide THEN
      a := Target.Word.align DIV 8;
    ELSE
      a := MSIR.TypeAlign(elt) DIV 8;
    END;
    IF a > 1 THEN Wr.PutText(wr, " align " & Fmt.Int(a)) END;
  END LLParamAttrs;

PROCEDURE EmitParamList(wr: Wr.T;  p: MSIR.Proc) =
  VAR n := MSIR.ProcParamCount(p);  t: MSIR.T;
  BEGIN
    Wr.PutText(wr, "(");
    FOR i := 0 TO n - 1 DO
      IF i > 0 THEN Wr.PutText(wr, ", ") END;
      t := MSIR.ValueType(MSIR.ProcParam(p, i));
      LLType(wr, t);
      LLParamAttrs(wr, MSIR.ProcParamMode(p, i), t);
      Wr.PutText(wr, " ");
      LLOpVal(wr, MSIR.ProcParam(p, i));
    END;
    Wr.PutText(wr, ")");
  END EmitParamList;

PROCEDURE EmitParamTypeList(wr: Wr.T;  p: MSIR.Proc) =
  (* Just types, no names — for declare statements *)
  VAR n := MSIR.ProcParamCount(p);  t: MSIR.T;
  BEGIN
    Wr.PutText(wr, "(");
    FOR i := 0 TO n - 1 DO
      IF i > 0 THEN Wr.PutText(wr, ", ") END;
      t := MSIR.ValueType(MSIR.ProcParam(p, i));
      LLType(wr, t);
      LLParamAttrs(wr, MSIR.ProcParamMode(p, i), t);
    END;
    Wr.PutText(wr, ")");
  END EmitParamTypeList;

(* Argument v of a call, passed as a parameter of mode mode whose type
   is formal (v's own type if NIL: a call through a procedure value, or an
   argument past a procedure's parameters). *)
PROCEDURE LLArg(wr: Wr.T;  v: MSIR.Value;  mode: MSIR.ParamMode;
                formal: MSIR.T := NIL) =
  BEGIN
    IF mode = MSIR.ParamMode.Result OR mode = MSIR.ParamMode.Copied THEN
      LLType(wr, MSIR.ValueType(v));
      LLParamAttrs(wr, mode, MSIR.ValueType(v));
      Wr.PutText(wr, " ");
      LLOpVal(wr, v);
    ELSIF mode = MSIR.ParamMode.ByValue THEN
      IF formal = NIL THEN formal := MSIR.ValueType(v) END;
      Wr.PutText(wr, ArgText(v, formal));
    ELSE
      LLTypedVal(wr, v);
    END;
  END LLArg;

(* A by-value argument v to a parameter of type formal, with the
   extension the target's convention gives it. *)
PROCEDURE ArgText(v: MSIR.Value;  formal: MSIR.T): TEXT =
  VAR tw := TextWr.New();
  BEGIN
    IF v # NIL AND MSIR.GetValueKind(v) IN SET OF MSIR.ValueKind {
         MSIR.ValueKind.ConstStruct, MSIR.ValueKind.ConstAggArray } THEN
      LLConstType(tw, v);
    ELSE
      LLType(tw, MSIR.ValueType(v));
    END;
    Wr.PutText(tw, ParamExt(formal) & " ");
    LLOpVal(tw, v);
    RETURN TextWr.ToText(tw);
  END ArgText;

(* The mode of argument k of a direct call of callee. *)
PROCEDURE CalleeMode(callee: MSIR.Proc;  k: INTEGER): MSIR.ParamMode =
  BEGIN
    IF k < MSIR.ProcParamCount(callee) THEN RETURN MSIR.ProcParamMode(callee, k) END;
    RETURN MSIR.ParamMode.ByValue;
  END CalleeMode;

(* The type of parameter k of callee; NIL past its last. *)
PROCEDURE CalleeType(callee: MSIR.Proc;  k: INTEGER): MSIR.T =
  BEGIN
    IF k < MSIR.ProcParamCount(callee) THEN
      RETURN MSIR.ValueType(MSIR.ProcParam(callee, k));
    END;
    RETURN NIL;
  END CalleeType;

(*------------------------------------- EXTERNAL procedures: C's convention *)

(* A C function (MSIR.ProcIsExternal) takes and returns records by value
   as the target's C ABI says, which MSIRCAbi classifies: in registers as
   integer and floating-point pieces, on the stack (byval), or through a
   pointer to a copy (sret for a result).  Arrays and sets, which C does
   not pass by value, m3front makes Copied and Result (#1655).  Its
   declaration states that signature.  At a call, each such argument is
   stored to a buffer in the caller's frame and passed from it as the
   classification says, and such a result is read back through one; the
   buffers are allocas in the entry block (EmitCAbiBuffers).  A call
   through a procedure value uses the Modula-3 convention (G7). *)

TYPE CSig = REF RECORD
  proc   : MSIR.Proc;
  any    : BOOLEAN;                        (* any large value *)
  large  : REF ARRAY OF BOOLEAN;           (* parameter i is large *)
  pinfo  : REF ARRAY OF MSIRCAbi.Info;
  rLarge : BOOLEAN;
  rinfo  : MSIRCAbi.Info;
END;

(* p's classification if p is a C function with a large value in its
   signature; NIL otherwise.  Stops the compilation, naming p, if the
   target's convention cannot place one. *)
PROCEDURE CSigOf(p: MSIR.Proc): CSig =
  VAR n: INTEGER;  sig: CSig;  err: TEXT;  types: REF ARRAY OF MSIR.T;
      rt: MSIR.T;
  BEGIN
    IF p = NIL OR NOT MSIR.ProcIsExternal(p) THEN RETURN NIL END;
    FOR k := 0 TO cSigN - 1 DO
      IF cSigs[k].proc = p THEN
        IF cSigs[k].any THEN RETURN cSigs[k] ELSE RETURN NIL END;
      END;
    END;
    n := MSIR.ProcParamCount(p);
    rt := MSIR.ProcResultType(p);
    sig := NEW(CSig, proc := p, any := FALSE,
               large := NEW(REF ARRAY OF BOOLEAN, n),
               pinfo := NEW(REF ARRAY OF MSIRCAbi.Info, n));
    types := NEW(REF ARRAY OF MSIR.T, n);
    FOR i := 0 TO n - 1 DO
      types[i] := MSIR.ValueType(MSIR.ProcParam(p, i));
      sig.large[i] := MSIR.ProcParamMode(p, i) = MSIR.ParamMode.ByValue
                        AND MSIR.IsLarge(types[i]);
      sig.any := sig.any OR sig.large[i];
    END;
    sig.rLarge := MSIR.IsLarge(rt);
    sig.any := sig.any OR sig.rLarge;
    IF sig.any THEN
      err := MSIRCAbi.Classify(MSIRCAbi.ForTarget(), types^, rt,
                               sig.pinfo^, sig.rinfo);
      IF err # NIL THEN
        Process.Crash("MSIRToLLVM: " & MSIR.ModuleName(curEmitModule)
                        & ": EXTERNAL procedure " & MSIR.ProcName(p)
                        & ": a record by value: " & err);
      END;
    END;
    IF cSigs = NIL THEN
      cSigs := NEW(REF ARRAY OF CSig, 16);
    ELSIF cSigN >= NUMBER(cSigs^) THEN
      VAR bigger := NEW(REF ARRAY OF CSig, 2 * NUMBER(cSigs^));
      BEGIN
        SUBARRAY(bigger^, 0, cSigN) := SUBARRAY(cSigs^, 0, cSigN);
        cSigs := bigger;
      END;
    END;
    cSigs[cSigN] := sig;  INC(cSigN);
    IF sig.any THEN RETURN sig ELSE RETURN NIL END;
  END CSigOf;

PROCEDURE TypeText(t: MSIR.T): TEXT =
  VAR tw := TextWr.New();
  BEGIN
    LLType(tw, t);
    RETURN TextWr.ToText(tw);
  END TypeText;

PROCEDURE TypedValText(v: MSIR.Value): TEXT =
  VAR tw := TextWr.New();
  BEGIN
    LLTypedVal(tw, v);
    RETURN TextWr.ToText(tw);
  END TypedValText;

PROCEDURE PartText(READONLY pt: MSIRCAbi.Part): TEXT =
  BEGIN
    CASE pt.kind OF
    | MSIRCAbi.PartKind.Int   => RETURN "i" & Fmt.Int(8 * pt.bytes);
    | MSIRCAbi.PartKind.F32   => RETURN "float";
    | MSIRCAbi.PartKind.F64   => RETURN "double";
    | MSIRCAbi.PartKind.F32x2 => RETURN "<2 x float>";
    END;
  END PartText;

(* The one LLVM type of a Direct value's parts: an array of them if they
   are homogeneous, the pair if two (a result), else the part. *)
PROCEDURE PartsText(READONLY info: MSIRCAbi.Info): TEXT =
  BEGIN
    IF info.homogeneous THEN
      RETURN "[" & Fmt.Int(info.nParts) & " x " & PartText(info.parts[0]) & "]";
    ELSIF info.nParts = 1 THEN
      RETURN PartText(info.parts[0]);
    ELSE
      <* ASSERT info.nParts = 2 *>
      RETURN "{ " & PartText(info.parts[0]) & ", "
                  & PartText(info.parts[1]) & " }";
    END;
  END PartsText;

(* C's alignment of a value of type t, as a byval or sret pointer states
   it: x86-64 passes a byval aggregate at eight bytes at least. *)
PROCEDURE CAlignText(t: MSIR.T;  byval: BOOLEAN): TEXT =
  VAR a := MSIRCAbi.Align(t);
  BEGIN
    IF byval THEN a := MAX(a, 8) END;
    RETURN " align " & Fmt.Int(a);
  END CAlignText;

PROCEDURE CResultText(sig: CSig): TEXT =
  BEGIN
    IF NOT sig.rLarge THEN
      RETURN ResultExt(MSIR.ProcResultType(sig.proc))
               & TypeText(MSIR.ProcResultType(sig.proc));
    END;
    IF sig.rinfo.how = MSIRCAbi.How.Indirect THEN RETURN "void" END;
    RETURN PartsText(sig.rinfo);
  END CResultText;

(* A C function's declaration with its classified signature. *)
PROCEDURE EmitCDeclare(wr: Wr.T;  p: MSIR.Proc;  sig: CSig) =
  VAR first := TRUE;  t: MSIR.T;
  PROCEDURE Sep() =
    BEGIN
      IF NOT first THEN Wr.PutText(wr, ", ") END;
      first := FALSE;
    END Sep;
  BEGIN
    Wr.PutText(wr, "declare " & CResultText(sig) & " @" & LLSymbol(p) & "(");
    IF sig.rLarge AND sig.rinfo.how = MSIRCAbi.How.Indirect THEN
      t := MSIR.ProcResultType(p);
      Sep();
      Wr.PutText(wr, "ptr sret(" & TypeText(t) & ")" & CAlignText(t, FALSE));
    END;
    FOR i := 0 TO MSIR.ProcParamCount(p) - 1 DO
      t := MSIR.ValueType(MSIR.ProcParam(p, i));
      IF NOT sig.large[i] THEN
        Sep();  LLType(wr, t);  LLParamAttrs(wr, MSIR.ProcParamMode(p, i), t);
      ELSE
        WITH info = sig.pinfo[i] DO
          CASE info.how OF
          | MSIRCAbi.How.Direct =>
              IF info.homogeneous THEN
                Sep();  Wr.PutText(wr, PartsText(info));
              ELSE
                FOR j := 0 TO info.nParts - 1 DO
                  Sep();
                  Wr.PutText(wr, PartText(info.parts[j])
                                   & ExtAttr(info.parts[j].ext));
                END;
              END;
          | MSIRCAbi.How.ByVal =>
              Sep();
              Wr.PutText(wr, "ptr byval(" & TypeText(t) & ")" & CAlignText(t, TRUE));
          | MSIRCAbi.How.Indirect =>
              Sep();  Wr.PutText(wr, "ptr");
          END;
        END;
      END;
    END;
    Wr.PutText(wr, ")\n");
  END EmitCDeclare;

(* The calls of C functions with large values in p, numbered in the order
   EmitCAbiBuffers meets them; call n's buffers are %__cabi.<n>.<k> for
   argument k and %__cabi.<n>.r for the result. *)
VAR
  cCalls : REF ARRAY OF MSIR.Insn := NIL;
  cCallN : INTEGER := 0;

PROCEDURE CCallIndex(i: MSIR.Insn): INTEGER =
  BEGIN
    FOR n := 0 TO cCallN - 1 DO
      IF cCalls[n] = i THEN RETURN n END;
    END;
    <* ASSERT FALSE *>
  END CCallIndex;

PROCEDURE BufBytes(t: MSIR.T;  READONLY info: MSIRCAbi.Info): INTEGER =
  BEGIN
    RETURN MAX(MAX(MSIRCAbi.Size(t), info.extent), 1);
  END BufBytes;

(* At the head of p's entry block: the buffers of its calls of C functions
   with large values. *)
PROCEDURE EmitCAbiBuffers(wr: Wr.T;  p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  sig: CSig;  pre: TEXT;
  BEGIN
    cCallN := 0;
    FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
      b := MSIR.ProcBlock(p, bi);
      FOR j := 0 TO MSIR.BlockInsnCount(b) - 1 DO
        i := MSIR.BlockInsn(b, j);
        IF MSIR.InsnOp(i) = MSIR.Op.Call OR MSIR.InsnOp(i) = MSIR.Op.Invoke THEN
          sig := CSigOf(MSIR.InsnCallee(i));
          IF sig # NIL THEN
            IF cCalls = NIL THEN
              cCalls := NEW(REF ARRAY OF MSIR.Insn, 16);
            ELSIF cCallN >= NUMBER(cCalls^) THEN
              VAR bigger := NEW(REF ARRAY OF MSIR.Insn, 2 * NUMBER(cCalls^));
              BEGIN
                SUBARRAY(bigger^, 0, cCallN) := SUBARRAY(cCalls^, 0, cCallN);
                cCalls := bigger;
              END;
            END;
            cCalls[cCallN] := i;
            pre := "  %__cabi." & Fmt.Int(cCallN) & ".";
            FOR k := 0 TO LAST(sig.large^) DO
              IF sig.large[k] THEN
                Wr.PutText(wr, pre & Fmt.Int(k) & " = alloca ["
                  & Fmt.Int(BufBytes(MSIR.ValueType(MSIR.ProcParam(sig.proc, k)),
                                     sig.pinfo[k]))
                  & " x i8], align 16\n");
              END;
            END;
            IF sig.rLarge THEN
              Wr.PutText(wr, pre & "r = alloca ["
                & Fmt.Int(BufBytes(MSIR.ProcResultType(sig.proc), sig.rinfo))
                & " x i8], align 16\n");
            END;
            INC(cCallN);
          END;
        END;
      END;
    END;
  END EmitCAbiBuffers;

(* A call (invoke if normalB # NIL) of the C function callee, with sig. *)
PROCEDURE EmitCCall(wr: Wr.T;  i: MSIR.Insn;  res: MSIR.Value;
                    callee: MSIR.Proc;  sig: CSig;
                    normalB, unwindB: MSIR.Block;  locIdx: INTEGER) =
  VAR
    n     := CCallIndex(i);
    pre   := "%__cabi." & Fmt.Int(n) & ".";
    rbuf  := pre & "r";
    rt    := MSIR.ProcResultType(callee);
    args  := "";
    v     : MSIR.Value;
    t     : MSIR.T;
    buf, nm, addr, rv: TEXT;
    post  := sig.rLarge;
    dbg   := "";
  PROCEDURE Arg(a: TEXT) =
    BEGIN
      IF NOT Text.Empty(args) THEN args := args & ", " END;
      args := args & a;
    END Arg;
  BEGIN
    IF locIdx >= 0 THEN dbg := ", !dbg !" & Fmt.Int(locIdx) END;
    IF sig.rLarge AND sig.rinfo.how = MSIRCAbi.How.Indirect THEN
      Arg("ptr sret(" & TypeText(rt) & ")" & CAlignText(rt, FALSE) & " " & rbuf);
    END;
    FOR k := 0 TO MSIR.InsnOperandCount(i) - 1 DO
      v := MSIR.InsnOperand(i, k);
      IF k > LAST(sig.large^) THEN
        Arg(ArgText(v, MSIR.ValueType(v)));
      ELSIF NOT sig.large[k] THEN
        IF MSIR.ProcParamMode(callee, k) = MSIR.ParamMode.ByValue THEN
          Arg(ArgText(v, MSIR.ValueType(MSIR.ProcParam(callee, k))));
        ELSE
          Arg(TypedValText(v));
        END;
      ELSE
        t := MSIR.ValueType(MSIR.ProcParam(callee, k));
        buf := pre & Fmt.Int(k);
        IF WideSetReversed(MSIR.ValueType(v)) THEN
          EmitWideSetStore(wr, LLOpValStr(v), MSIR.ValueType(v), buf, "");
        ELSE
          Wr.PutText(wr, "  store " & TypedValText(v) & ", ptr " & buf & "\n");
        END;
        WITH info = sig.pinfo[k] DO
          CASE info.how OF
          | MSIRCAbi.How.Direct =>
              IF info.homogeneous THEN
                nm := "%__cabiv." & Fmt.Int(n) & "." & Fmt.Int(k);
                Wr.PutText(wr, "  " & nm & " = load " & PartsText(info)
                                 & ", ptr " & buf & "\n");
                Arg(PartsText(info) & " " & nm);
              ELSE
                FOR j := 0 TO info.nParts - 1 DO
                  nm := "%__cabiv." & Fmt.Int(n) & "." & Fmt.Int(k)
                          & "." & Fmt.Int(j);
                  addr := buf;
                  IF info.parts[j].offset > 0 THEN
                    addr := "%__cabia." & Fmt.Int(n) & "." & Fmt.Int(k)
                              & "." & Fmt.Int(j);
                    Wr.PutText(wr, "  " & addr & " = getelementptr i8, ptr "
                      & buf & ", i64 " & Fmt.Int(info.parts[j].offset) & "\n");
                  END;
                  Wr.PutText(wr, "  " & nm & " = load " & PartText(info.parts[j])
                                   & ", ptr " & addr & "\n");
                  Arg(PartText(info.parts[j]) & ExtAttr(info.parts[j].ext)
                        & " " & nm);
                END;
              END;
          | MSIRCAbi.How.ByVal =>
              Arg("ptr byval(" & TypeText(t) & ")" & CAlignText(t, TRUE) & " " & buf);
          | MSIRCAbi.How.Indirect =>
              Arg("ptr " & buf);
          END;
        END;
      END;
    END;

    Wr.PutText(wr, "  ");
    rv := NIL;
    IF NOT sig.rLarge THEN
      IF res # NIL THEN Wr.PutText(wr, MSIR.ValueName(res) & " = ") END;
    ELSIF sig.rinfo.how # MSIRCAbi.How.Indirect THEN
      rv := "%__cabir." & Fmt.Int(n);
      Wr.PutText(wr, rv & " = ");
    END;
    IF normalB = NIL THEN Wr.PutText(wr, "call ") ELSE Wr.PutText(wr, "invoke ") END;
    Wr.PutText(wr, CResultText(sig) & " @" & LLSymbol(callee) & "(" & args & ")");
    IF normalB = NIL THEN
      Wr.PutText(wr, dbg & "\n");
    ELSE
      Wr.PutText(wr, "\n          to label %");
      IF post
        THEN Wr.PutText(wr, "__cabi.cont." & Fmt.Int(n));
        ELSE Wr.PutText(wr, MSIR.BlockLabel(normalB));
      END;
      Wr.PutText(wr, " unwind label %" & MSIR.BlockLabel(unwindB) & dbg & "\n");
      IF post THEN Wr.PutText(wr, "__cabi.cont." & Fmt.Int(n) & ":\n") END;
    END;
    IF post THEN
      IF rv # NIL THEN
        Wr.PutText(wr, "  store " & CResultText(sig) & " " & rv & ", ptr "
                         & rbuf & "\n");
      END;
      IF res # NIL AND WideSetReversed(rt) THEN
        EmitWideSetLoad(wr, MSIR.ValueName(res), rt, rbuf, "");
      ELSIF res # NIL THEN
        Wr.PutText(wr, "  " & MSIR.ValueName(res) & " = load " & TypeText(rt)
                         & ", ptr " & rbuf & "\n");
      END;
      IF normalB # NIL THEN
        Wr.PutText(wr, "  br label %" & MSIR.BlockLabel(normalB) & "\n");
      END;
    END;
  END EmitCCall;

(*------------------------------------------------------- debug info *)

(* Split an absolute path into directory and basename.
   "/a/b/Main.m3" → dir="/a/b", base="Main.m3".
   A path with no slash → dir=".", base=path. *)
(* Map an MSIR TypeKind to a 0..NBT-1 basic-type slot, or -1 if unsupported.
   Ptr / GcRef / GcSlot map to the ADDRESS slot (slot 8); all other
   composite kinds return -1 so no type annotation is emitted.
   IMPORTANT: a DILocalVariable with no type combined with @llvm.dbg.declare
   crashes LLVM 22's DWARF emitter — every var that gets a declare call must
   have a type. *)
PROCEDURE BTypeIdx(kind: MSIR.TypeKind): INTEGER =
  BEGIN
    CASE kind OF
    | MSIR.TypeKind.I64                             => RETURN 0;   (* INTEGER *)
    | MSIR.TypeKind.W64                             => RETURN 1;   (* CARDINAL *)
    | MSIR.TypeKind.I32                             => RETURN 2;   (* INTEGER32 *)
    | MSIR.TypeKind.W32                             => RETURN 3;   (* CARDINAL32 *)
    | MSIR.TypeKind.I1                              => RETURN 4;   (* BOOLEAN *)
    | MSIR.TypeKind.F32                             => RETURN 5;   (* REAL *)
    | MSIR.TypeKind.F64                             => RETURN 6;   (* LONGREAL *)
    | MSIR.TypeKind.W8                              => RETURN 7;   (* CHAR *)
    | MSIR.TypeKind.Ptr,
      MSIR.TypeKind.GcRef,
      MSIR.TypeKind.GcSlot                          => RETURN 8;   (* ADDRESS *)
    ELSE                                               RETURN -1;
    END;
  END BTypeIdx;

(* Strip the leading '%' from an SSA name and the trailing '.slot' suffix
   used for spilled VALUE formals, yielding the M3 display name. *)
PROCEDURE StripVarName(ssaName: TEXT): TEXT =
  VAR n := ssaName;  len: INTEGER;
  BEGIN
    IF Text.Length(n) > 0 AND Text.GetChar(n, 0) = '%' THEN
      n := Text.Sub(n, 1);
    END;
    len := Text.Length(n);
    IF len > 5 AND Text.Equal(Text.Sub(n, len - 5), ".slot") THEN
      n := Text.Sub(n, 0, len - 5);
    ELSIF len > 6 AND Text.Equal(Text.Sub(n, len - 6), ".alias") THEN
      n := Text.Sub(n, 0, len - 6);  (* a WITH alias's slot *)
    END;
    (* Strip trailing .<digits> de-duplication suffix added by UniqueLocalName. *)
    len := Text.Length(n);
    IF len >= 2 THEN
      VAR i := len - 1;
      BEGIN
        WHILE i > 0 AND Text.GetChar(n, i) >= '0' AND Text.GetChar(n, i) <= '9' DO
          DEC(i);
        END;
        IF i > 0 AND i < len - 1 AND Text.GetChar(n, i) = '.' THEN
          n := Text.Sub(n, 0, i);
        END;
      END;
    END;
    RETURN n;
  END StripVarName;

(* Return TRUE for SSA names that are internal compiler temporaries and
   should not get DILocalVariable entries:
   - %__xxx  — double-underscore helpers (%__env, %__ll3, %__result_ptr …)
   - %t<digits>  — MSIR freshName-generated names (%t1, %t5 …) used for
                   unnamed allocas (closure env arrays, result-dispatch slots) *)
PROCEDURE IsInternalVarName(ssaName: TEXT): BOOLEAN =
  VAR len := Text.Length(ssaName);
  BEGIN
    IF len < 2 OR Text.GetChar(ssaName, 0) # '%' THEN RETURN FALSE END;
    (* %__xxx pattern *)
    IF len >= 3
       AND Text.GetChar(ssaName, 1) = '_'
       AND Text.GetChar(ssaName, 2) = '_' THEN
      RETURN TRUE;
    END;
    (* %t<digits> pattern — freshName temporaries *)
    IF Text.GetChar(ssaName, 1) = 't' AND len >= 3 THEN
      FOR k := 2 TO len - 1 DO
        IF Text.GetChar(ssaName, k) < '0' OR Text.GetChar(ssaName, k) > '9' THEN
          RETURN FALSE;
        END;
      END;
      RETURN TRUE;
    END;
    RETURN FALSE;
  END IsInternalVarName;

(* Return the DILocalVariable metadata index for the alloca result value,
   or -1 if not recorded. *)
PROCEDURE GetDbgVarMetaIdx(allocaVal: MSIR.Value): INTEGER =
  BEGIN
    FOR j := 0 TO dbgVarN - 1 DO
      IF dbgVars[j].allocaVal = allocaVal THEN
        RETURN dbgVars[j].metaIdx;
      END;
    END;
    RETURN -1;
  END GetDbgVarMetaIdx;

(* Return an existing DbgLocEntry index for (spIdx, line), or allocate a new
   one at metaN (incrementing metaN) and return it.  Returns -1 if the table
   is full. *)
PROCEDURE GetOrAddDbgLoc(spIdx, line: INTEGER;  VAR metaN: INTEGER): INTEGER =
  BEGIN
    FOR k := 0 TO dbgLocN - 1 DO
      IF dbgLocs[k].spIdx = spIdx AND dbgLocs[k].line = line THEN
        RETURN dbgLocs[k].metaIdx;
      END;
    END;
    IF NOT RoomForLoc() THEN RETURN -1 END;
    VAR idx := metaN;
    BEGIN
      dbgLocs[dbgLocN].spIdx   := spIdx;
      dbgLocs[dbgLocN].line    := line;
      dbgLocs[dbgLocN].metaIdx := idx;
      INC(dbgLocN);
      INC(metaN);
      RETURN idx;
    END;
  END GetOrAddDbgLoc;

(* Return the pre-built DILocation metadata index for (proc, line),
   or -1 if no entry exists (i.e. BuildDebugInfo never saw that line). *)
PROCEDURE GetDbgLocMetaIdx(p: MSIR.Proc;  line: INTEGER): INTEGER =
  VAR spIdx := GetProcMetaIdx(p);
  BEGIN
    IF spIdx < 0 OR line <= 0 THEN RETURN -1 END;
    FOR k := 0 TO dbgLocN - 1 DO
      IF dbgLocs[k].spIdx = spIdx AND dbgLocs[k].line = line THEN
        RETURN dbgLocs[k].metaIdx;
      END;
    END;
    RETURN -1;
  END GetDbgLocMetaIdx;

(* Emit insn i with its source location on every instruction it expands
   to, not only on calls: a line table without holes, so that stepping and
   breakpoints work by line, and inlined code keeps its lines after
   optimization.  The location goes at the end of each instruction line;
   a switch's goes after its closing bracket, and a landingpad, whose
   clauses follow on lines of their own, is left without one. *)
PROCEDURE EmitInsnDbg(wr: Wr.T;  i: MSIR.Insn) =
  VAR loc, txt, line, suffix: TEXT;  tw: TextWr.T;  n, start, e: INTEGER;
      inSwitch := FALSE;
  BEGIN
    IF NOT dbgEnabled OR curDbgLocIdx < 0 THEN EmitInsn(wr, i);  RETURN END;
    tw := TextWr.New();
    EmitInsn(tw, i);
    txt := TextWr.ToText(tw);
    loc := ", !dbg !" & Fmt.Int(InsnDbgLocIdx(i));
    n := Text.Length(txt);  start := 0;
    WHILE start < n DO
      e := Text.FindChar(txt, '\n', start);
      IF e < 0 THEN e := n END;
      line := Text.Sub(txt, start, e - start);
      suffix := "";
      IF inSwitch THEN
        IF Text.Equal(line, "  ]") THEN suffix := loc;  inSwitch := FALSE END;
      ELSIF Text.Length(line) > 2 AND Text.Equal(Text.Sub(line, 0, 2), "  ")
            AND Text.GetChar(line, 2) # ' ' AND Text.GetChar(line, 2) # ';'
            AND (Text.FindChar(line, '!') < 0
                 OR (HasText(line, ", !tbaa !") AND NOT HasText(line, "!dbg")))
            AND NOT HasText(line, " = phi ") THEN
        IF Text.GetChar(line, Text.Length(line) - 1) = '[' THEN
          inSwitch := TRUE;
        ELSIF NOT NextLineContinues(txt, e) THEN
          suffix := loc;
        END;
      END;
      Wr.PutText(wr, line & suffix);
      IF e < n THEN Wr.PutChar(wr, '\n') END;
      start := e + 1;
    END;
  END EmitInsnDbg;

(* TRUE if the line after position e (a newline) is a continuation: indented
   past an instruction's two spaces, as a landingpad's clauses are. *)
PROCEDURE NextLineContinues(txt: TEXT;  e: INTEGER): BOOLEAN =
  VAR n := Text.Length(txt);
  BEGIN
    RETURN e + 3 < n AND Text.GetChar(txt, e + 1) = ' '
       AND Text.GetChar(txt, e + 2) = ' ' AND Text.GetChar(txt, e + 3) = ' ';
  END NextLineContinues;

PROCEDURE HasText(t, sub: TEXT): BOOLEAN =
  VAR n := Text.Length(t);  m := Text.Length(sub);
  BEGIN
    FOR k := 0 TO n - m DO
      IF Text.Equal(Text.Sub(t, k, m), sub) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END HasText;

(* Return the best !dbg metadata index for instruction i:
   - per-line DILocation when the instruction has a known srcLine, else
   - curDbgLocIdx (the line:0 fallback for the current proc). *)
PROCEDURE InsnDbgLocIdx(i: MSIR.Insn): INTEGER =
  VAR sl := MSIR.InsnSrcLine(i);
  BEGIN
    IF sl > 0 AND dbgEnabled AND curEmitProc # NIL AND NOT inDbgPrologue THEN
      VAR idx := GetDbgLocMetaIdx(curEmitProc, sl);
      BEGIN
        IF idx >= 0 THEN RETURN idx END;
      END;
    END;
    RETURN curDbgLocIdx;
  END InsnDbgLocIdx;

(* Total bit size of an MSIR type for DWARF size: and member offset computation. *)
PROCEDURE TotalBitsOf(t: MSIR.T): INTEGER =
  VAR bw := MSIR.BitWidth(t);
  BEGIN
    IF t = NIL THEN RETURN Target.Address.size END;
    IF bw > 0 THEN RETURN bw END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.I1 => RETURN 1;
    | MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot =>
        RETURN Target.Address.size;
    | MSIR.TypeKind.Struct =>
        VAR n := MSIR.StructFieldCount(t);  maxEnd := 0;
        BEGIN
          FOR i := 0 TO n - 1 DO
            VAR f  := MSIR.StructField(t, i);
                fe := f.offset + TotalBitsOf(f.type);
            BEGIN
              IF fe > maxEnd THEN maxEnd := fe END;
            END;
          END;
          RETURN maxEnd;
        END;
    | MSIR.TypeKind.FixedArray =>
        RETURN MSIR.FixedArrayLen(t) * TotalBitsOf(MSIR.FixedArrayElt(t));
    | MSIR.TypeKind.Object =>
        (* Walk the full super chain + own fields to find the last field end. *)
        VAR maxEnd := Target.Address.size;  (* vtable ptr at offset 0 *)
            cur    := t;
        BEGIN
          WHILE cur # NIL DO
            FOR i := 0 TO MSIR.ObjectFieldCount(cur) - 1 DO
              VAR f  := MSIR.ObjectField(cur, i);
                  fe := f.offset + TotalBitsOf(f.type);
              BEGIN
                IF fe > maxEnd THEN maxEnd := fe END;
              END;
            END;
            cur := MSIR.ObjectSuper(cur);
          END;
          RETURN maxEnd;
        END;
    ELSE RETURN Target.Address.size;
    END;
  END TotalBitsOf;

PROCEDURE GetOrBuildOpenArrayDvType(rank: INTEGER; VAR metaN: INTEGER): INTEGER =
  (* Build a DICompositeType(DW_TAG_structure_type) representing the open-array
     dope vector { ptr data, i64 count0, i64 count1, ... }.
     Deduplication is by rank since the dope layout depends only on rank. *)
  VAR eidx     : INTEGER;
      AP       := Target.Address.size;
      totalBits := (1 + rank) * AP;
      addrRef  := dbgBtBase + 8;   (* ADDRESS *)
      intRef   := dbgBtBase + 0;   (* INTEGER *)
      nEmitted : INTEGER;
      cname    : TEXT;
  BEGIN
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 3 AND dbgTypes[k].dbg = NIL
         AND dbgTypes[k].totalBits = totalBits THEN
        RETURN dbgTypes[k].metaIdx;
      END;
    END;
    IF NOT RoomForType() THEN RETURN addrRef END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := NIL;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;   INC(metaN);
    dbgTypes[eidx].baseTypeRef   := -1;
    dbgTypes[eidx].kind          := 3;   (* OpenArray dope vector *)
    dbgTypes[eidx].childBase     := dbgChildN;
    dbgTypes[eidx].totalBits     := totalBits;
    nEmitted := 0;
    (* Field 0: data pointer *)
    IF RoomForChild() THEN
      dbgChildren[dbgChildN].kind    := 0;   (* member *)
      dbgChildren[dbgChildN].name    := "data";
      dbgChildren[dbgChildN].typeRef := addrRef;
      dbgChildren[dbgChildN].size    := AP;
      dbgChildren[dbgChildN].offset  := 0;
      dbgChildren[dbgChildN].metaIdx := metaN;
      INC(dbgChildN);  INC(metaN);  INC(nEmitted);
    END;
    (* Fields 1..rank: element counts *)
    FOR k := 0 TO rank - 1 DO
      IF RoomForChild() THEN
        IF rank = 1 THEN cname := "count"
        ELSE cname := "count" & Fmt.Int(k)
        END;
        dbgChildren[dbgChildN].kind    := 0;
        dbgChildren[dbgChildN].name    := cname;
        dbgChildren[dbgChildN].typeRef := intRef;
        dbgChildren[dbgChildN].size    := AP;
        dbgChildren[dbgChildN].offset  := AP * (k + 1);
        dbgChildren[dbgChildN].metaIdx := metaN;
        INC(dbgChildN);  INC(metaN);  INC(nEmitted);
      END;
    END;
    dbgTypes[eidx].childCount := nEmitted;
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildOpenArrayDvType;

PROCEDURE GetOrBuildObjectStructType(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  (* Build a DW_TAG_structure_type for an OBJECT type body.
     Flattens the full super chain: __vtable at 0, then all inherited and own fields.
     Returns the metadata index of the DICompositeType node (kind=4).
     Deduplicates by MSIR.T pointer identity. *)
  VAR eidx     : INTEGER;
      AP       := Target.Address.size;
      addrRef  := dbgBtBase + 8;  (* ADDRESS *)
      nEmitted : INTEGER;
      cur      : MSIR.T;
  BEGIN
    (* Dedup: check all existing kind=4 entries. *)
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 4 AND dbgTypes[k].msirType = t THEN
        RETURN dbgTypes[k].metaIdx;
      END;
    END;
    IF NOT RoomForType() THEN RETURN addrRef END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := t;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;   INC(metaN);
    dbgTypes[eidx].baseTypeRef   := -1;
    dbgTypes[eidx].kind          := 4;  (* Object struct *)
    dbgTypes[eidx].totalBits     := TotalBitsOf(t);
    nEmitted := 0;
    (* Two-pass: pre-register all field types so their sub-children land before this
       object type's childBase in dbgChildren[], preventing metadata ID collisions. *)
    CONST MaxDepth = 32;
    CONST MaxF     = 256;
    VAR chain  : ARRAY [0..MaxDepth-1] OF MSIR.T;
        depth  : INTEGER := 0;
        trefs  : ARRAY [0..MaxF-1]    OF INTEGER;
        fi     : INTEGER := 0;
    BEGIN
      (* Build inheritance chain (leaf → root). *)
      cur := t;
      WHILE cur # NIL AND depth < MaxDepth DO
        chain[depth] := cur;  INC(depth);
        cur := MSIR.ObjectSuper(cur);
      END;
      (* Pass 1: pre-register all field types (root-first order). *)
      FOR lvl := depth - 1 TO 0 BY -1 DO
        cur := chain[lvl];
        FOR i := 0 TO MSIR.ObjectFieldCount(cur) - 1 DO
          IF fi < MaxF THEN
            VAR f := MSIR.ObjectField(cur, i);
            BEGIN
              trefs[fi] := GetDbgTypeRef(f.type, metaN);
              INC(fi);
            END;
          END;
        END;
      END;
      (* Pass 2: set childBase after nested types, then add vtable + field members. *)
      dbgTypes[eidx].childBase := dbgChildN;
      IF RoomForChild() THEN
        dbgChildren[dbgChildN].kind    := 0;   (* member *)
        dbgChildren[dbgChildN].name    := "__vtable";
        dbgChildren[dbgChildN].typeRef := addrRef;
        dbgChildren[dbgChildN].size    := AP;
        dbgChildren[dbgChildN].offset  := 0;
        dbgChildren[dbgChildN].metaIdx := metaN;
        INC(dbgChildN);  INC(metaN);  INC(nEmitted);
      END;
      fi := 0;
      FOR lvl := depth - 1 TO 0 BY -1 DO
        cur := chain[lvl];
        FOR i := 0 TO MSIR.ObjectFieldCount(cur) - 1 DO
          VAR f := MSIR.ObjectField(cur, i);
          BEGIN
            IF fi < MaxF AND RoomForChild() THEN
              dbgChildren[dbgChildN].kind    := 0;
              dbgChildren[dbgChildN].name    := f.name;
              dbgChildren[dbgChildN].typeRef := trefs[fi];
              dbgChildren[dbgChildN].size    := TotalBitsOf(f.type);
              dbgChildren[dbgChildN].offset  := f.offset;
              dbgChildren[dbgChildN].metaIdx := metaN;
              INC(dbgChildN);  INC(metaN);  INC(nEmitted);
            END;
            INC(fi);
          END;
        END;
      END;
    END;
    dbgTypes[eidx].childCount := nEmitted;
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildObjectStructType;

PROCEDURE GetOrBuildObjectPtrType(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  (* Build a DW_TAG_pointer_type → object struct for GcRef(Object(...)).
     Returns the metadata index of the DIDerivedType(pointer) node (kind=5).
     Deduplicates by the struct metaIdx it points to. *)
  VAR structIdx : INTEGER;
      eidx      : INTEGER;
  BEGIN
    structIdx := GetOrBuildObjectStructType(t, metaN);
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 5 AND dbgTypes[k].baseTypeRef = structIdx THEN
        RETURN dbgTypes[k].metaIdx;
      END;
    END;
    IF NOT RoomForType() THEN RETURN dbgBtBase + 8 END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := t;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := -1;
    dbgTypes[eidx].baseTypeRef   := structIdx;
    dbgTypes[eidx].kind          := 5;  (* Object pointer *)
    dbgTypes[eidx].childBase     := 0;
    dbgTypes[eidx].childCount    := 0;
    dbgTypes[eidx].totalBits     := Target.Address.size;
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildObjectPtrType;

PROCEDURE GetDbgTypeRef(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  (* Return the metadata index of the DWARF type for t.
     For basic scalar/pointer types returns a DIBasicType index.
     For Struct/FixedArray/Enum/OpenArray/Object builds and returns a composite.
     For unknown kinds returns ADDRESS as fallback (index 8 in basic table). *)
  VAR btI: INTEGER;
  BEGIN
    IF t = NIL OR dbgBtBase < 0 THEN RETURN -1 END;
    (* GcRef to Object: DW_TAG_pointer_type → object body struct. Must check
       before BTypeIdx so we don't short-circuit to ADDRESS. *)
    IF MSIR.Kind(t) = MSIR.TypeKind.GcRef
       AND MSIR.Kind(MSIR.EltType(t)) = MSIR.TypeKind.Object
    THEN
      RETURN GetOrBuildObjectPtrType(MSIR.EltType(t), metaN);
    END;
    btI := BTypeIdx(MSIR.Kind(t));
    IF btI >= 0 THEN RETURN dbgBtBase + btI END;
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.Struct     => RETURN GetOrBuildStructType(t, metaN);
    | MSIR.TypeKind.FixedArray => RETURN GetOrBuildFixedArrayType(t, metaN);
    | MSIR.TypeKind.Enum       => RETURN GetOrBuildEnumType(t, metaN);
    | MSIR.TypeKind.OpenArray  => RETURN GetOrBuildOpenArrayDvType(MSIR.OpenArrayRank(t), metaN);
    ELSE RETURN dbgBtBase + 8;  (* ADDRESS fallback *)
    END;
  END GetDbgTypeRef;

(* A fresh type entry, with the fields every kind shares cleared: the
   tables are reused from module to module. *)
PROCEDURE NewDbgType(kind: INTEGER;  d: MSIR.DbgT;  VAR metaN: INTEGER): INTEGER =
  VAR eidx: INTEGER;
  BEGIN
    EVAL RoomForType();
    eidx := dbgTypeN;
    INC(dbgTypeN);
    dbgTypes[eidx] := DbgTypeEntry{msirType := NIL, metaIdx := metaN,
                                   elemsTupleIdx := -1, baseTypeRef := -1,
                                   kind := kind, childBase := dbgChildN,
                                   childCount := 0, totalBits := 0,
                                   dbg := d, name := NIL, enc := NIL,
                                   annIdx := -1};
    INC(metaN);
    IF d # NIL THEN
      dbgTypes[eidx].name := MSIR.DbgName(d);
      (* The source type's UID as an m3.uid annotation (DW_TAG_LLVM_annotation)
         on the types that can carry one, so tools can map a DWARF type back
         to the runtime's typecell (RTTypeSRC.FindType). *)
      IF MSIR.DbgUID(d) # 0 AND kind IN SET OF [0..15]{0, 2, 7, 8} THEN
        dbgTypes[eidx].annIdx := metaN;  INC(metaN, 2);
      END;
    END;
    RETURN eidx;
  END NewDbgType;

CONST DbgEncName = ARRAY MSIR.DbgEncoding OF TEXT {
  "DW_ATE_signed", "DW_ATE_unsigned", "DW_ATE_boolean", "DW_ATE_float",
  "DW_ATE_unsigned_char", "DW_ATE_address" };

(* The metadata index of the DWARF type for a front end's debug type d,
   built on demand.  An entry is registered before its parts are built, so
   recursive types (a record holding a REF to itself) terminate. *)
PROCEDURE GetDbgTypeRefD(d: MSIR.DbgT;  VAR metaN: INTEGER): INTEGER =
  VAR eidx: INTEGER;
  BEGIN
    IF d = NIL OR dbgBtBase < 0 THEN RETURN -1 END;
    IF MSIR.DbgKindOf(d) = MSIR.DbgKind.FromType AND MSIR.DbgOpenOf(d) = NIL THEN
      RETURN GetDbgTypeRef(MSIR.DbgMSIRType(d), metaN);
    END;
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].dbg = d THEN RETURN dbgTypes[k].metaIdx END;
    END;
    IF NOT RoomForType() THEN RETURN dbgBtBase + 8 END;
    IF MSIR.DbgOpenOf(d) # NIL THEN RETURN OpenArrayOf(d, metaN) END;
    CASE MSIR.DbgKindOf(d) OF
    | MSIR.DbgKind.Basic =>
        IF MSIR.DbgSetOf(d) # NIL AND IsSmallSet(d, eidx, metaN) THEN
          RETURN dbgTypes[eidx].metaIdx;
        ELSIF MSIR.DbgEnc(d) = MSIR.DbgEncoding.Float AND MSIR.DbgBits(d) > 64 THEN
          (* gdb takes a float this wide for the x87's unless it has C's name *)
          eidx := NewDbgType(7, d, metaN);
          VAR b := NewDbgType(6, NIL, metaN);
          BEGIN
            dbgTypes[b].name := "_Float128";
            dbgTypes[b].enc := DbgEncName[MSIR.DbgEnc(d)];
            dbgTypes[b].totalBits := MSIR.DbgBits(d);
            dbgTypes[eidx].baseTypeRef := dbgTypes[b].metaIdx;
          END;
          RETURN dbgTypes[eidx].metaIdx;
        END;
        eidx := NewDbgType(6, d, metaN);
        dbgTypes[eidx].enc := DbgEncName[MSIR.DbgEnc(d)];
        dbgTypes[eidx].totalBits := MSIR.DbgBits(d);
    | MSIR.DbgKind.Alias =>
        eidx := NewDbgType(7, d, metaN);
        (* through a temporary: the call may grow dbgTypes *)
        VAR r := GetDbgTypeRefD(MSIR.DbgBase(d), metaN);
        BEGIN dbgTypes[eidx].baseTypeRef := r END;
    | MSIR.DbgKind.Pointer =>
        eidx := NewDbgType(8, d, metaN);
        (* through a temporary: the call may grow dbgTypes *)
        VAR r := GetDbgTypeRefD(MSIR.DbgBase(d), metaN);
        BEGIN dbgTypes[eidx].baseTypeRef := r END;
    | MSIR.DbgKind.Proc =>
        eidx := NewDbgType(9, d, metaN);
    | MSIR.DbgKind.Enum =>
        eidx := NewDbgType(2, d, metaN);
        dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
        dbgTypes[eidx].totalBits := MSIR.DbgBits(d);
        dbgTypes[eidx].childBase := dbgChildN;
        FOR i := 0 TO MSIR.DbgLabelCount(d) - 1 DO
          IF RoomForChild() THEN
            dbgChildren[dbgChildN] := DbgChildEntry{kind := 2,
                name := MSIR.DbgLabel(d, i), typeRef := -1, size := 0,
                offset := 0, count := 0, value := i, metaIdx := metaN,
                bitField := FALSE};
            INC(dbgChildN);  INC(metaN);  INC(dbgTypes[eidx].childCount);
          END;
        END;
    | MSIR.DbgKind.Array =>
        IF MSIR.DbgArrayStride(d) > 0 AND MSIR.DbgArrayStride(d) < Target.Integer.size
           AND MSIR.DbgArrayCount(d) <= MaxPackedElts THEN
          RETURN PackedArray(d, metaN);
        END;
        eidx := NewDbgType(1, d, metaN);
        dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
        (* through a temporary: the call may grow dbgTypes *)
        VAR r := GetDbgTypeRefD(MSIR.DbgBase(d), metaN);
        BEGIN dbgTypes[eidx].baseTypeRef := r END;
        dbgTypes[eidx].totalBits :=
          MSIR.DbgArrayCount(d) * DbgTotalBits(MSIR.DbgBase(d));
        dbgTypes[eidx].childBase := dbgChildN;
        IF RoomForChild() THEN
          dbgChildren[dbgChildN] := DbgChildEntry{kind := 1, name := NIL,
              typeRef := -1, size := 0, offset := MSIR.DbgArrayLo(d),
              count := MSIR.DbgArrayCount(d), value := 0, metaIdx := metaN,
              bitField := FALSE};
          INC(dbgChildN);  INC(metaN);
          dbgTypes[eidx].childCount := 1;
        END;
    | MSIR.DbgKind.Struct =>
        eidx := NewDbgType(0, d, metaN);
        dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
        dbgTypes[eidx].totalBits := MSIR.DbgBits(d);
        VAR n := MSIR.DbgFieldCount(d);
            trefs := NEW(REF ARRAY OF INTEGER, n);
            f: MSIR.DbgField;
        BEGIN
          (* field types first: their own children must not interleave *)
          FOR i := 0 TO n - 1 DO
            trefs[i] := GetDbgTypeRefD(MSIR.DbgFieldAt(d, i).type, metaN);
          END;
          dbgTypes[eidx].childBase := dbgChildN;
          FOR i := 0 TO n - 1 DO
            IF RoomForChild() THEN
              f := MSIR.DbgFieldAt(d, i);
              dbgChildren[dbgChildN] := DbgChildEntry{kind := 0,
                  name := f.name, typeRef := trefs[i], size := f.bitSize,
                  offset := f.bitOffset, count := 0, value := 0,
                  metaIdx := metaN,
                  bitField := f.bitSize # DbgTotalBits(f.type)};
              INC(dbgChildN);  INC(metaN);  INC(dbgTypes[eidx].childCount);
            END;
          END;
        END;
    ELSE
        RETURN dbgBtBase + 8;
    END;
    RETURN dbgTypes[eidx].metaIdx;
  END GetDbgTypeRefD;

CONST MaxPackedElts = 256;

(* An array of elements packed narrower than their type: a record with a bit
   field for each, named as its element is ("[3]"), which every debugger and
   every LLVM understands (not so an array type's DW_AT_bit_stride). *)
PROCEDURE PackedArray(d: MSIR.DbgT;  VAR metaN: INTEGER): INTEGER =
  VAR eidx := NewDbgType(0, d, metaN);  n := MSIR.DbgArrayCount(d);
      stride := MSIR.DbgArrayStride(d);  elt: INTEGER;
  BEGIN
    dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
    dbgTypes[eidx].totalBits :=
      (n * stride + Target.Byte - 1) DIV Target.Byte * Target.Byte;
    elt := GetDbgTypeRefD(MSIR.DbgBase(d), metaN);
    dbgTypes[eidx].childBase := dbgChildN;
    FOR i := 0 TO n - 1 DO
      IF RoomForChild() THEN
        dbgChildren[dbgChildN] := DbgChildEntry{kind := 0,
            name := "[" & Fmt.Int(MSIR.DbgArrayLo(d) + i) & "]", typeRef := elt,
            size := stride, offset := i * stride, count := 0, value := 0,
            metaIdx := metaN, bitField := TRUE};
        INC(dbgChildN);  INC(metaN);  INC(dbgTypes[eidx].childCount);
      END;
    END;
    RETURN dbgTypes[eidx].metaIdx;
  END PackedArray;

(* Is d, a set that fits a word, of a type whose elements can be named?
   Then eidx is its entry: an enumeration with a value for each element, its
   bit in the set, which debuggers print as the elements or'd together. *)
PROCEDURE IsSmallSet(d: MSIR.DbgT;  VAR eidx, metaN: INTEGER): BOOLEAN =
  VAR dom := MSIR.DbgSetOf(d);  e := dom;  lo, hi: Target.Int;  uid: INTEGER;
      first, last := 0;  name: TEXT;

  PROCEDURE Add (name: TEXT;  value: INTEGER) =
    BEGIN
      IF RoomForChild() THEN
        dbgChildren[dbgChildN] := DbgChildEntry{kind := 2, name := name,
            typeRef := -1, size := 0, offset := 0, count := 0, value := value,
            metaIdx := metaN, bitField := TRUE};
        INC(dbgChildN);  INC(metaN);  INC(dbgTypes[eidx].childCount);
      END;
    END Add;

  BEGIN
    WHILE MSIR.DbgKindOf(e) = MSIR.DbgKind.Alias DO e := MSIR.DbgBase(e) END;
    IF MSIR.DbgSubrange(dom, lo, hi, uid) THEN
      IF NOT (TInt.ToInt(lo, first) AND TInt.ToInt(hi, last)) THEN RETURN FALSE END;
    ELSIF MSIR.DbgKindOf(e) = MSIR.DbgKind.Enum THEN
      last := MSIR.DbgLabelCount(e) - 1;
    ELSE
      RETURN FALSE;
    END;
    IF last < first OR last - first >= MSIR.DbgBits(d) THEN RETURN FALSE END;
    eidx := NewDbgType(2, d, metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
    dbgTypes[eidx].totalBits := MSIR.DbgBits(d);
    dbgTypes[eidx].childBase := dbgChildN;
    (* its values are unsigned: LLVM takes that from the type under it *)
    VAR b := NewDbgType(6, NIL, metaN);
    BEGIN
      dbgTypes[b].name := "SET";
      dbgTypes[b].enc := DbgEncName[MSIR.DbgEncoding.Unsigned];
      dbgTypes[b].totalBits := MSIR.DbgBits(d);
      dbgTypes[eidx].baseTypeRef := dbgTypes[b].metaIdx;
    END;
    Add("{}", 0);
    FOR i := first TO last DO
      IF MSIR.DbgKindOf(e) = MSIR.DbgKind.Enum AND i < MSIR.DbgLabelCount(e) THEN
        name := MSIR.DbgLabel(e, i);
      ELSIF MSIR.DbgKindOf(e) = MSIR.DbgKind.Basic
            AND MSIR.DbgEnc(e) = MSIR.DbgEncoding.Char
            AND i >= ORD(' ') AND i <= ORD('~') AND i # ORD('"') AND i # ORD('\\') THEN
        name := "'" & Text.FromChar(VAL(i, CHAR)) & "'";
      ELSE
        name := Fmt.Int(i);
      END;
      Add(name, Word.Shift(1, i - first));
    END;
    RETURN TRUE;
  END IsSmallSet;

PROCEDURE EnumValue(READONLY ch: DbgChildEntry): TEXT =
  BEGIN
    IF ch.bitField THEN RETURN Fmt.Unsigned(ch.value, 10) & ", isUnsigned: true" END;
    RETURN Fmt.Int(ch.value);
  END EnumValue;

(* The open array type d, described by its dope.  lldb can't follow a dope
   from an array type, so for Darwin it is the dope's record, whose first
   field points to the elements; elsewhere it is an array (kind 10) whose
   elements and sizes the debugger reads through the dope. *)
PROCEDURE OpenArrayOf(d: MSIR.DbgT;  VAR metaN: INTEGER): INTEGER =
  VAR rank := 1;  elt := MSIR.DbgOpenOf(d);  eidx, r, p, base: INTEGER;  e: MSIR.DbgT;
      packed := MSIR.DbgArrayStride(d) > 0;

  PROCEDURE Member (name: TEXT;  typeRef, size, offset: INTEGER) =
    BEGIN
      IF RoomForChild() THEN
        dbgChildren[dbgChildN] := DbgChildEntry{kind := 0, name := name,
            typeRef := typeRef, size := size, offset := offset, count := 0,
            value := 0, metaIdx := metaN, bitField := FALSE};
        INC(dbgChildN);  INC(metaN);
      END;
    END Member;

  BEGIN
    LOOP
      e := elt;
      WHILE MSIR.DbgKindOf(e) = MSIR.DbgKind.Alias DO e := MSIR.DbgBase(e) END;
      IF MSIR.DbgOpenOf(e) = NIL THEN EXIT END;
      packed := packed OR MSIR.DbgArrayStride(e) > 0;
      elt := MSIR.DbgOpenOf(e);  INC(rank);
    END;
    IF packed THEN
      (* no address for an element *)
      RETURN GetOrBuildOpenArrayDvType(rank, metaN);
    ELSIF OnDarwin() THEN
      eidx := NewDbgType(3, d, metaN);
      dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
      dbgTypes[eidx].totalBits := Target.Address.size + rank * Target.Integer.size;
      r := GetDbgTypeRefD(elt, metaN);
      p := NewDbgType(8, NIL, metaN);
      dbgTypes[p].baseTypeRef := r;
      base := dbgChildN;
      Member("data", dbgTypes[p].metaIdx, Target.Address.size, 0);
      FOR k := 0 TO rank - 1 DO
        VAR n := "count";
        BEGIN
          IF rank > 1 THEN n := n & Fmt.Int(k) END;
          Member(n, dbgBtBase, Target.Integer.size,
                 Target.Address.size + k * Target.Integer.size);
        END;
      END;
      dbgTypes[eidx].childBase := base;
      dbgTypes[eidx].childCount := dbgChildN - base;
    ELSE
      eidx := NewDbgType(10, d, metaN);
      dbgTypes[eidx].elemsTupleIdx := metaN;  INC(metaN);
      dbgTypes[eidx].childCount := rank;     (* their subranges' nodes: *)
      dbgTypes[eidx].totalBits := metaN;  INC(metaN, rank);
      r := GetDbgTypeRefD(elt, metaN);
      dbgTypes[eidx].baseTypeRef := r;
    END;
    RETURN dbgTypes[eidx].metaIdx;
  END OpenArrayOf;

PROCEDURE OnDarwin(): BOOLEAN =
  BEGIN
    RETURN Target.System_name # NIL
       AND (Text.Equal(Target.System_name, "ARM64_DARWIN")
            OR Text.Equal(Target.System_name, "AMD64_DARWIN"));
  END OnDarwin;

(* Kind 10: its elements are where the dope's first word points, and the
   size of dimension k is its word k + 1. *)
PROCEDURE EmitOpenArrayType(wr: Wr.T;  READONLY e: DbgTypeEntry) =
  BEGIN
    Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
      & " = !DICompositeType(tag: DW_TAG_array_type, baseType: !"
      & Fmt.Int(e.baseTypeRef) & ", elements: !" & Fmt.Int(e.elemsTupleIdx)
      & ", dataLocation: !DIExpression(DW_OP_push_object_address, DW_OP_deref))\n");
    Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
    FOR k := 0 TO e.childCount - 1 DO
      IF k > 0 THEN Wr.PutText(wr, ", ") END;
      Wr.PutText(wr, "!" & Fmt.Int(e.totalBits + k));
    END;
    Wr.PutText(wr, "}\n");
    FOR k := 0 TO e.childCount - 1 DO
      Wr.PutText(wr, "!" & Fmt.Int(e.totalBits + k)
        & " = !DISubrange(lowerBound: 0, upperBound: !DIExpression("
        & "DW_OP_push_object_address, DW_OP_plus_uconst, "
        & Fmt.Int((M3RT.OA_sizes + k * Target.Integer.size) DIV Target.Byte)
        & ", DW_OP_deref, DW_OP_constu, 1, DW_OP_minus))\n");
    END;
  END EmitOpenArrayType;

(* A type entry's annotations field, and its nodes. *)
PROCEDURE Annotations(READONLY e: DbgTypeEntry): TEXT =
  BEGIN
    IF e.annIdx < 0 OR e.dbg = NIL THEN RETURN "" END;
    RETURN ", annotations: !" & Fmt.Int(e.annIdx);
  END Annotations;

PROCEDURE EmitAnnotations(wr: Wr.T;  READONLY e: DbgTypeEntry) =
  BEGIN
    IF e.annIdx < 0 OR e.dbg = NIL THEN RETURN END;
    Wr.PutText(wr, "!" & Fmt.Int(e.annIdx) & " = !{!" & Fmt.Int(e.annIdx + 1) & "}\n");
    Wr.PutText(wr, "!" & Fmt.Int(e.annIdx + 1) & " = !{!\"m3.uid\", !\"0x"
      & Fmt.Unsigned(Word.And(MSIR.DbgUID(e.dbg), 16_FFFFFFFF)) & "\"}\n");
  END EmitAnnotations;

(* The size in bits of a front end's debug type (0 if unknown). *)
PROCEDURE DbgTotalBits(d: MSIR.DbgT): INTEGER =
  BEGIN
    IF d = NIL THEN RETURN 0 END;
    CASE MSIR.DbgKindOf(d) OF
    | MSIR.DbgKind.Basic, MSIR.DbgKind.Enum, MSIR.DbgKind.Struct =>
        RETURN MSIR.DbgBits(d);
    | MSIR.DbgKind.Alias => RETURN DbgTotalBits(MSIR.DbgBase(d));
    | MSIR.DbgKind.Pointer, MSIR.DbgKind.Proc => RETURN Target.Address.size;
    | MSIR.DbgKind.Array =>
        RETURN MSIR.DbgArrayCount(d) * DbgTotalBits(MSIR.DbgBase(d));
    | MSIR.DbgKind.FromType => RETURN TotalBitsOf(MSIR.DbgMSIRType(d));
    END;
  END DbgTotalBits;

(* A parameter's display name: without the "a." the lowering gives it. *)
PROCEDURE ParamDisplayName(nm: TEXT): TEXT =
  BEGIN
    IF Text.Length(nm) > 2 AND (Text.Equal(Text.Sub(nm, 0, 2), "a.")
                                OR Text.Equal(Text.Sub(nm, 0, 2), "c.")) THEN
      RETURN Text.Sub(nm, 2);
    END;
    RETURN nm;
  END ParamDisplayName;

PROCEDURE SameStructType(a, b: MSIR.T): BOOLEAN =
  VAR na := MSIR.StructName(a);  nb := MSIR.StructName(b);
  BEGIN
    IF a = b THEN RETURN TRUE END;   (* identical object *)
    IF MSIR.TypeUID(a) # 0 AND MSIR.TypeUID(a) = MSIR.TypeUID(b) THEN
      RETURN TRUE
    END;
    (* Name + field-count match: reliable for named M3 record types. *)
    IF na = NIL OR nb = NIL THEN RETURN FALSE END;
    RETURN Text.Equal(na, nb)
        AND MSIR.StructFieldCount(a) = MSIR.StructFieldCount(b);
  END SameStructType;

PROCEDURE GetOrBuildStructType(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  VAR eidx: INTEGER;
  BEGIN
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 0 AND dbgTypes[k].dbg = NIL
         AND SameStructType(dbgTypes[k].msirType, t) THEN
        RETURN dbgTypes[k].metaIdx
      END;
    END;
    IF NOT RoomForType() THEN RETURN dbgBtBase + 8 END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := t;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;   INC(metaN);
    dbgTypes[eidx].baseTypeRef   := -1;
    dbgTypes[eidx].kind          := 0;  (* Struct *)
    (* Two-pass: pre-register all field types so their sub-children land before this
       struct's childBase in dbgChildren[], preventing metadata ID collisions when
       nested composite types (FixedArray, Enum) add their own children. *)
    CONST MaxF = 256;
    VAR n        := MSIR.StructFieldCount(t);
        nf       := MIN(n, MaxF);
        trefs    : ARRAY [0..MaxF-1] OF INTEGER;
        nEmitted : INTEGER := 0;
    BEGIN
      (* Pass 1: register all field types (may add their sub-children to dbgChildren). *)
      FOR i := 0 TO nf - 1 DO
        VAR f := MSIR.StructField(t, i);
        BEGIN
          trefs[i] := GetDbgTypeRef(f.type, metaN);
        END;
      END;
      (* Pass 2: set childBase after nested types, then add DIDerivedType members. *)
      dbgTypes[eidx].childBase := dbgChildN;
      FOR i := 0 TO nf - 1 DO
        (* Unnamed fields are padding (MSIRType.TranslateRecord). *)
        IF NOT Text.Empty(MSIR.StructField(t, i).name) AND RoomForChild() THEN
          VAR f := MSIR.StructField(t, i);
          BEGIN
            dbgChildren[dbgChildN].kind    := 0;   (* member *)
            dbgChildren[dbgChildN].name    := f.name;
            dbgChildren[dbgChildN].typeRef := trefs[i];
            dbgChildren[dbgChildN].size    := TotalBitsOf(f.type);
            dbgChildren[dbgChildN].offset  := f.offset;
            dbgChildren[dbgChildN].metaIdx := metaN;
            INC(dbgChildN);  INC(metaN);  INC(nEmitted);
          END;
        END;
      END;
      dbgTypes[eidx].childCount := nEmitted;
      dbgTypes[eidx].totalBits  := TotalBitsOf(t);
    END;
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildStructType;

PROCEDURE GetOrBuildFixedArrayType(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  VAR eidx  : INTEGER;
      elt   := MSIR.FixedArrayElt(t);
      len   := MSIR.FixedArrayLen(t);
      lo    := MSIR.FixedArrayLo(t);
      eltRef: INTEGER;
      uid   := MSIR.TypeUID(t);
  BEGIN
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 1 AND dbgTypes[k].dbg = NIL THEN
        VAR kt := dbgTypes[k].msirType;
        BEGIN
          IF kt = t THEN RETURN dbgTypes[k].metaIdx END;
          IF uid # 0 AND MSIR.TypeUID(kt) = uid THEN
            RETURN dbgTypes[k].metaIdx
          END;
          IF MSIR.FixedArrayLen(kt) = len
             AND MSIR.FixedArrayLo(kt) = lo
             AND MSIR.FixedArrayElt(kt) = elt THEN
            RETURN dbgTypes[k].metaIdx
          END;
        END;
      END;
    END;
    IF NOT RoomForType() THEN RETURN dbgBtBase + 8 END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := t;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;   INC(metaN);
    dbgTypes[eidx].kind          := 1;  (* FixedArray *)
    eltRef := GetDbgTypeRef(elt, metaN);   (* BEFORE childBase: element-type sub-children *)
    dbgTypes[eidx].baseTypeRef   := eltRef;  (* must not land in our [childBase..] range *)
    dbgTypes[eidx].childBase     := dbgChildN;
    (* One DISubrange child: count = len, lowerBound in offset field. *)
    IF RoomForChild() THEN
      dbgChildren[dbgChildN].kind    := 1;   (* subrange *)
      dbgChildren[dbgChildN].count   := len;
      dbgChildren[dbgChildN].offset  := lo;  (* lower bound of index type *)
      dbgChildren[dbgChildN].metaIdx := metaN;
      INC(dbgChildN);  INC(metaN);
      dbgTypes[eidx].childCount := 1;
    ELSE
      dbgTypes[eidx].childCount := 0;
    END;
    dbgTypes[eidx].totalBits := TotalBitsOf(t);
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildFixedArrayType;

PROCEDURE GetOrBuildEnumType(t: MSIR.T; VAR metaN: INTEGER): INTEGER =
  VAR eidx  : INTEGER;
      n     := MSIR.EnumLabelCount(t);
      uid   := MSIR.TypeUID(t);
      nm    := MSIR.StructName(t);
  BEGIN
    FOR k := 0 TO dbgTypeN - 1 DO
      IF dbgTypes[k].kind = 2 AND dbgTypes[k].dbg = NIL THEN
        VAR kt := dbgTypes[k].msirType;
        BEGIN
          IF kt = t THEN RETURN dbgTypes[k].metaIdx END;
          IF uid # 0 AND MSIR.TypeUID(kt) = uid THEN RETURN dbgTypes[k].metaIdx END;
          IF nm # NIL AND Text.Equal(MSIR.StructName(kt), nm)
             AND MSIR.EnumLabelCount(kt) = n THEN
            RETURN dbgTypes[k].metaIdx
          END;
        END;
      END;
    END;
    IF NOT RoomForType() THEN RETURN dbgBtBase + 8 END;
    eidx := dbgTypeN;  INC(dbgTypeN);
    dbgTypes[eidx].msirType      := t;
    dbgTypes[eidx].metaIdx       := metaN;   INC(metaN);
    dbgTypes[eidx].elemsTupleIdx := metaN;   INC(metaN);
    dbgTypes[eidx].baseTypeRef   := -1;
    dbgTypes[eidx].kind          := 2;  (* Enum *)
    dbgTypes[eidx].childBase     := dbgChildN;
    VAR nEmitted := 0;
    BEGIN
      FOR i := 0 TO n - 1 DO
        IF RoomForChild() THEN
          dbgChildren[dbgChildN].kind    := 2;   (* enumerator *)
          dbgChildren[dbgChildN].name    := MSIR.EnumLabel(t, i);
          dbgChildren[dbgChildN].value   := i;   (* ordinal = position *)
          dbgChildren[dbgChildN].metaIdx := metaN;
          INC(dbgChildN);  INC(metaN);  INC(nEmitted);
        END;
      END;
      dbgTypes[eidx].childCount := nEmitted;
      dbgTypes[eidx].totalBits  := MSIR.BitWidth(t);
    END;
    RETURN dbgTypes[eidx].metaIdx;
  END GetOrBuildEnumType;

(* A path as the contents of an LLVM string. *)
PROCEDURE LLPath(path: TEXT): TEXT =
  VAR r := "";  c: CHAR;
  BEGIN
    FOR i := 0 TO Text.Length(path) - 1 DO
      c := Text.GetChar(path, i);
      IF    c = '\\' THEN r := r & "\\5C";
      ELSIF c = '"'  THEN r := r & "\\22";
      ELSE r := r & Text.FromChar(c);
      END;
    END;
    RETURN r;
  END LLPath;

(* Return the metadata index for 'file', adding it if not yet seen.
   nextMetaN is incremented only when a new file is registered. *)
PROCEDURE GetOrAddDbgFile(file: TEXT;  VAR nextMetaN: INTEGER): INTEGER =
  BEGIN
    FOR i := 0 TO dbgFileN - 1 DO
      IF Text.Equal(dbgFiles[i].name, file) THEN
        RETURN dbgFiles[i].metaIdx;
      END;
    END;
    IF NOT RoomForFile() THEN RETURN -1 END;
    VAR idx := nextMetaN;
    BEGIN
      dbgFiles[dbgFileN].name    := file;
      dbgFiles[dbgFileN].metaIdx := idx;
      INC(dbgFileN);
      INC(nextMetaN);
      RETURN idx;
    END;
  END GetOrAddDbgFile;

(* Return the DIFile metadata index for the given proc's srcFile,
   or dbgFiles[0].metaIdx as a fallback. *)
PROCEDURE GetProcFileIdx(p: MSIR.Proc): INTEGER =
  VAR f := MSIR.ProcSrcFile(p);
  BEGIN
    IF f # NIL THEN
      FOR i := 0 TO dbgFileN - 1 DO
        IF Text.Equal(dbgFiles[i].name, f) THEN RETURN dbgFiles[i].metaIdx END;
      END;
    END;
    IF dbgFileN > 0 THEN RETURN dbgFiles[0].metaIdx END;
    RETURN -1;
  END GetProcFileIdx;

(* Return the DISubprogram metadata index for proc p, or -1 if not recorded. *)
PROCEDURE GetProcMetaIdx(p: MSIR.Proc): INTEGER =
  BEGIN
    FOR i := 0 TO dbgEntryN - 1 DO
      IF dbgEntries[i].proc = p THEN RETURN dbgEntries[i].metaIdx END;
    END;
    RETURN -1;
  END GetProcMetaIdx;

(* Return the DILocation(line:0) index for proc p, or -1 if not recorded. *)
PROCEDURE GetProcLocIdx(p: MSIR.Proc): INTEGER =
  BEGIN
    FOR i := 0 TO dbgEntryN - 1 DO
      IF dbgEntries[i].proc = p THEN RETURN dbgEntries[i].locIdx END;
    END;
    RETURN -1;
  END GetProcLocIdx;

(* Pre-pass: assign metadata indices to all procs that have source locations,
   and scan alloca instructions to build DILocalVariable entries.

   Index layout (all module-global):
     0,1  = module flags (Dwarf version, Debug Info Version)
     2    = distinct !DICompileUnit
     3..3+F-1          = F !DIFile nodes
     3+F               = !DINamespace (one per module)
     3+F+1             = !{null}
     3+F+2             = !DISubroutineType(types: !{null})
     3+F+3..3+F+3+NBT-1 = NBT !DIBasicType nodes
     spBase=3+F+3+NBT  = distinct !DISubprogram[0]
     spBase+1          = !DILocation[0]
     spBase+2k, spBase+2k+1 = subprogram/location for k-th proc
     varBase = spBase+2*P  = !DILocalVariable[0..V-1]  *)
PROCEDURE BuildDebugInfo(m: MSIR.Module) =
  VAR metaN: INTEGER := 3;   (* 0,1,2 reserved for flags + CU *)
  BEGIN
    dbgEnabled  := FALSE;
    dbgEntryN   := 0;
    dbgFileN    := 0;
    dbgVarN     := 0;
    dbgLocN     := 0;
    dbgTypeN    := 0;
    dbgChildN   := 0;
    dbgNsIdx    := -1;
    dbgNlIdx    := -1;
    dbgStIdx    := -1;
    dbgBtBase   := -1;
    dbgRetainedN := 0;
    dbgRetainedIdx := -1;
    dbgGlobalN := 0;
    dbgGlobalsIdx := -1;
    (* The tables are reused: clear the fields the older builders leave. *)
    FOR k := 0 TO LAST(dbgTypes^) DO
      dbgTypes[k].dbg := NIL;  dbgTypes[k].name := NIL;  dbgTypes[k].enc := NIL;
      dbgTypes[k].annIdx := -1;
    END;
    FOR k := 0 TO LAST(dbgChildren^) DO dbgChildren[k].bitField := FALSE END;

    (* First pass: collect unique source files. *)
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p := MSIR.ModuleProc(m, i);
          f := MSIR.ProcSrcFile(p);
          l := MSIR.ProcSrcLine(p);
      BEGIN
        IF f # NIL AND l > 0 THEN
          dbgEnabled := TRUE;
          EVAL GetOrAddDbgFile(f, metaN);
        END;
      END;
    END;
    IF NOT dbgEnabled THEN RETURN END;

    (* Reserve namespace, null-list, subroutine-type, and basic-type slots. *)
    dbgNsIdx  := metaN;  INC(metaN);
    dbgNlIdx  := metaN;  INC(metaN);
    dbgStIdx  := metaN;  INC(metaN);
    dbgBtBase := metaN;  INC(metaN, NBT);

    (* Second pass: assign per-proc DISubprogram + DILocation indices. *)
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p := MSIR.ModuleProc(m, i);
          f := MSIR.ProcSrcFile(p);
          l := MSIR.ProcSrcLine(p);
      BEGIN
        IF f # NIL AND l > 0 AND RoomForEntry() THEN
          dbgEntries[dbgEntryN].proc    := p;
          dbgEntries[dbgEntryN].metaIdx := metaN;  INC(metaN);
          dbgEntries[dbgEntryN].locIdx  := metaN;  INC(metaN);
          INC(dbgEntryN);
        END;
      END;
    END;

    (* Third pass: collect alloca instructions for DILocalVariable entries.
       GetDbgTypeRef builds composite DWARF types on demand, allocating metaN
       indices for Struct/FixedArray types and their child nodes.
       Only allocas whose element type maps to a DWARF type are tracked. *)
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p       := MSIR.ModuleProc(m, i);
          spIdx   := GetProcMetaIdx(p);
          fileIdx := GetProcFileIdx(p);
          pline   := MSIR.ProcSrcLine(p);
      BEGIN
        IF spIdx >= 0 THEN
          FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
            VAR b := MSIR.ProcBlock(p, bi);
            BEGIN
              FOR ii := 0 TO MSIR.BlockInsnCount(b) - 1 DO
                VAR insn := MSIR.BlockInsn(b, ii);
                BEGIN
                  IF MSIR.InsnOp(insn) = MSIR.Op.Alloca THEN
                    VAR res         := MSIR.InsnResult(insn);
                        nm          := MSIR.ValueName(res);
                        elt         := MSIR.InsnTargetType(insn);
                        dt          := MSIR.AllocaDbgType(insn);
                        typeMetaIdx : INTEGER;
                    BEGIN
                      (* The front end's debug type when it gave one, else
                         one derived from the MSIR type. *)
                      IF dt # NIL
                        THEN typeMetaIdx := GetDbgTypeRefD(dt, metaN);
                        ELSE typeMetaIdx := GetDbgTypeRef(elt, metaN);
                      END;
                      (* Only track allocas with a known DWARF type.
                         A DILocalVariable without type: crashes LLVM 22's
                         DWARF emitter when paired with @llvm.dbg.declare. *)
                      IF NOT IsInternalVarName(nm)
                         AND typeMetaIdx >= 0
                         AND RoomForVar()
                      THEN
                        dbgVars[dbgVarN].allocaVal   := res;
                        dbgVars[dbgVarN].varName     := StripVarName(nm);
                        dbgVars[dbgVarN].spIdx       := spIdx;
                        dbgVars[dbgVarN].fileIdx     := fileIdx;
                        dbgVars[dbgVarN].line        := pline;
                        IF MSIR.AllocaDbgLine(insn) > 0 THEN
                          dbgVars[dbgVarN].line := MSIR.AllocaDbgLine(insn);
                        END;
                        dbgVars[dbgVarN].typeMetaIdx := typeMetaIdx;
                        dbgVars[dbgVarN].metaIdx     := metaN;
                        dbgVars[dbgVarN].isParam     := FALSE;
                        dbgVars[dbgVarN].argNo       := MSIR.AllocaDbgArg(insn);
                        dbgVars[dbgVarN].artificial  := FALSE;
                        INC(dbgVarN);
                        INC(metaN);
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

    (* Third-pass addendum: track READONLY/VAR open-array formal params.
       These are ptr-to-dope-vector params; llvm.dbg.declare on the ptr value
       itself tells the debugger where the dope vector lives. *)
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p       := MSIR.ModuleProc(m, i);
          spIdx   := GetProcMetaIdx(p);
          fileIdx := GetProcFileIdx(p);
          pline   := MSIR.ProcSrcLine(p);
      BEGIN
        IF spIdx >= 0 THEN
          FOR pi := 0 TO MSIR.ProcParamCount(p) - 1 DO
            VAR pval  := MSIR.ProcParam(p, pi);
                nm    := MSIR.ProcParamName(p, pi);
                ptype := MSIR.ValueType(pval);
                pmode := MSIR.ProcParamMode(p, pi);
                dvT   : MSIR.T;
                typeMetaIdx: INTEGER;
            BEGIN
              IF pmode = MSIR.ParamMode.Result
                 AND MSIR.ProcResultDbg(p) # NIL
                 AND RoomForVar()
              THEN
                (* The hidden result parameter, as M3C presents it: the
                   procedure returns void, and an artificial "_result"
                   is the record it points to. *)
                typeMetaIdx := GetDbgTypeRefD(MSIR.ProcResultDbg(p), metaN);
                dbgVars[dbgVarN].allocaVal   := pval;
                dbgVars[dbgVarN].varName     := "_result";
                dbgVars[dbgVarN].spIdx       := spIdx;
                dbgVars[dbgVarN].fileIdx     := fileIdx;
                dbgVars[dbgVarN].line        := pline;
                dbgVars[dbgVarN].typeMetaIdx := typeMetaIdx;
                dbgVars[dbgVarN].metaIdx     := metaN;
                dbgVars[dbgVarN].isParam     := TRUE;
                dbgVars[dbgVarN].byValue     := FALSE;
                dbgVars[dbgVarN].argNo       := pi + 1;
                dbgVars[dbgVarN].artificial  := TRUE;
                INC(dbgVarN);  INC(metaN);
              ELSIF MSIR.ParamDbgValue(p, pi) # NIL AND RoomForVar()
                 AND (Target.endian = Target.Endian.Little
                      OR DbgTotalBits(MSIR.ParamDbgValue(p, pi))
                           = TotalBitsOf(ptype))
              THEN
                (* an enclosing procedure's variable, its value *)
                typeMetaIdx := GetDbgTypeRefD(MSIR.ParamDbgValue(p, pi), metaN);
                dbgVars[dbgVarN] := DbgVarEntry{allocaVal := pval,
                    varName := ParamDisplayName(nm), spIdx := spIdx,
                    fileIdx := fileIdx, line := pline,
                    typeMetaIdx := typeMetaIdx, metaIdx := metaN,
                    isParam := TRUE, byValue := TRUE, argNo := pi + 1,
                    artificial := FALSE};
                INC(dbgVarN);  INC(metaN);
              ELSIF NOT IsInternalVarName("%" & nm)
                 AND MSIR.ParamDbgType(p, pi) # NIL
                 AND MSIR.Kind(ptype) = MSIR.TypeKind.Ptr
                 AND RoomForVar()
              THEN
                (* A formal passed by reference: declare the variable it
                   points to, with the front end's debug type. *)
                typeMetaIdx := GetDbgTypeRefD(MSIR.ParamDbgType(p, pi), metaN);
                dbgVars[dbgVarN].allocaVal   := pval;
                dbgVars[dbgVarN].varName     := ParamDisplayName(nm);
                dbgVars[dbgVarN].spIdx       := spIdx;
                dbgVars[dbgVarN].fileIdx     := fileIdx;
                dbgVars[dbgVarN].line        := pline;
                IF MSIR.ParamDbgLine(p, pi) > 0 THEN
                  dbgVars[dbgVarN].line := MSIR.ParamDbgLine(p, pi);
                END;
                dbgVars[dbgVarN].typeMetaIdx := typeMetaIdx;
                dbgVars[dbgVarN].metaIdx     := metaN;
                dbgVars[dbgVarN].isParam     := TRUE;
                dbgVars[dbgVarN].byValue     := FALSE;
                dbgVars[dbgVarN].argNo       := pi + 1;
                dbgVars[dbgVarN].artificial  := FALSE;
                INC(dbgVarN);  INC(metaN);
              ELSIF NOT IsInternalVarName("%" & nm)
                 AND (pmode = MSIR.ParamMode.Readonly OR pmode = MSIR.ParamMode.Var)
                 AND MSIR.Kind(ptype) = MSIR.TypeKind.Ptr
                 AND MSIR.Kind(MSIR.EltType(ptype)) = MSIR.TypeKind.OpenArray
                 AND RoomForVar()
              THEN
                dvT         := MSIR.EltType(ptype);
                typeMetaIdx := GetOrBuildOpenArrayDvType(MSIR.OpenArrayRank(dvT), metaN);
                dbgVars[dbgVarN].allocaVal   := pval;
                dbgVars[dbgVarN].varName     := ParamDisplayName(nm);
                dbgVars[dbgVarN].spIdx       := spIdx;
                dbgVars[dbgVarN].fileIdx     := fileIdx;
                dbgVars[dbgVarN].line        := pline;
                dbgVars[dbgVarN].typeMetaIdx := typeMetaIdx;
                dbgVars[dbgVarN].metaIdx     := metaN;
                dbgVars[dbgVarN].isParam     := TRUE;
                dbgVars[dbgVarN].byValue     := FALSE;
                dbgVars[dbgVarN].argNo       := pi + 1;
                dbgVars[dbgVarN].artificial  := FALSE;
                INC(dbgVarN);  INC(metaN);
              END;
            END;
          END;
        END;
      END;
    END;

    (* Fourth pass: collect unique (spIdx, srcLine) pairs from all instructions.
       These become per-line DILocation nodes used as !dbg annotations. *)
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      VAR p     := MSIR.ModuleProc(m, i);
          spIdx := GetProcMetaIdx(p);
      BEGIN
        IF spIdx >= 0 THEN
          FOR bi := 0 TO MSIR.ProcBlockCount(p) - 1 DO
            VAR b := MSIR.ProcBlock(p, bi);
            BEGIN
              FOR ii := 0 TO MSIR.BlockInsnCount(b) - 1 DO
                VAR insn := MSIR.BlockInsn(b, ii);
                    sl   := MSIR.InsnSrcLine(insn);
                BEGIN
                  IF sl > 0 THEN
                    EVAL GetOrAddDbgLoc(spIdx, sl, metaN);
                  END;
                END;
              END;
            END;
          END;
        END;
      END;
    END;

    (* Types kept though no variable uses them: object types with a
       typecell here, so a debugger can show an object under its dynamic
       type.  They go in the compile unit's retainedTypes. *)
    VAR n := MSIR.ModuleRetainedDbgTypeCount(m);  r: INTEGER;  dup: BOOLEAN;
    BEGIN
      IF n > 0 THEN
        dbgRetained := NEW(REF ARRAY OF INTEGER, n);
        FOR i := 0 TO n - 1 DO
          r := GetDbgTypeRefD(MSIR.ModuleRetainedDbgType(m, i), metaN);
          dup := r < 0 OR (dbgBtBase <= r AND r < dbgBtBase + NBT);
          FOR j := 0 TO dbgRetainedN - 1 DO
            IF dbgRetained[j] = r THEN dup := TRUE END;
          END;
          IF NOT dup THEN
            dbgRetained[dbgRetainedN] := r;  INC(dbgRetainedN);
          END;
        END;
        IF dbgRetainedN > 0 THEN dbgRetainedIdx := metaN;  INC(metaN) END;
      END;
    END;

    (* Global variables: a DIGlobalVariable each, located by an expression
       on the LLVM global that holds it (the module's info struct, at the
       variable's offset, or a global of its own). *)
    VAR n := MSIR.ModuleDbgGlobalCount(m);  e: DbgGlobalEntry;  d: MSIR.DbgT;
        dup: BOOLEAN;
    BEGIN
      IF n > 0 THEN
        dbgGlobals := NEW(REF ARRAY OF DbgGlobalEntry, n);
        FOR i := 0 TO n - 1 DO
          MSIR.ModuleDbgGlobal(m, i, e.name, d, e.line, e.sym, e.byteOff);
          e.typeRef := GetDbgTypeRefD(d, metaN);
          dup := e.typeRef < 0 OR e.name = NIL OR e.sym = NIL;
          FOR j := 0 TO dbgGlobalN - 1 DO
            IF Text.Equal(dbgGlobals[j].sym, e.sym)
               AND dbgGlobals[j].byteOff = e.byteOff THEN dup := TRUE END;
          END;
          IF NOT dup THEN
            e.gveIdx := metaN;  INC(metaN, 2);
            dbgGlobals[dbgGlobalN] := e;  INC(dbgGlobalN);
          END;
        END;
        IF dbgGlobalN > 0 THEN dbgGlobalsIdx := metaN;  INC(metaN) END;
      END;
    END;
  END BuildDebugInfo;

(* The !dbg attachments for the global variables held in the LLVM global
   sym (without its "@"). *)
PROCEDURE EmitGlobalDbg(wr: Wr.T;  sym: TEXT) =
  BEGIN
    IF NOT dbgEnabled THEN RETURN END;
    FOR j := 0 TO dbgGlobalN - 1 DO
      IF Text.Equal(dbgGlobals[j].sym, sym) THEN
        Wr.PutText(wr, ", !dbg !" & Fmt.Int(dbgGlobals[j].gveIdx));
      END;
    END;
  END EmitGlobalDbg;

PROCEDURE DwarfLanguage(): TEXT =
  BEGIN
    IF RTParams.IsPresent("msirdwarfm3") THEN RETURN "DW_LANG_Modula3" END;
    RETURN "DW_LANG_C99";
  END DwarfLanguage;

(* Does i, in a procedure's first block, put a parameter in its slot? *)
PROCEDURE TakesParam(i: MSIR.Insn): BOOLEAN =
  BEGIN
    CASE MSIR.InsnOp(i) OF
    | MSIR.Op.Store =>
        RETURN MSIR.GetValueKind(MSIR.InsnOperand(i, 0)) = MSIR.ValueKind.Param
           AND IsAlloca(MSIR.InsnOperand(i, 1));
    | MSIR.Op.Call =>
        RETURN MSIR.InsnOperandCount(i) = 3
           AND Text.Equal(MSIR.ProcName(MSIR.InsnCallee(i)), "memcpy")
           AND MSIR.GetValueKind(MSIR.InsnOperand(i, 1)) = MSIR.ValueKind.Param
           AND IsAlloca(MSIR.InsnOperand(i, 0));
    ELSE RETURN FALSE;
    END;
  END TakesParam;

PROCEDURE IsAlloca(v: MSIR.Value): BOOLEAN =
  VAR d := MSIR.ValueDefInsn(v);
  BEGIN
    RETURN d # NIL AND MSIR.InsnOp(d) = MSIR.Op.Alloca;
  END IsAlloca;

(* After the allocas that start p: a slot for each parameter that is, or
   points to, a source variable, since a register's value is lost to the
   debugger at the first call (an optimizer removes the slots); then the
   declarations of p's variables, formals first, in source order, the order
   in which debuggers list them. *)
PROCEDURE DeclareDbgVars(wr: Wr.T;  p: MSIR.Proc) =
  VAR sp := GetProcMetaIdx(p);  n := 0;  i: MSIR.Insn;  key: INTEGER;
      order := NEW(REF ARRAY OF RECORD key: INTEGER;  text: TEXT END,
                   dbgVarN + dbgWaiting.size());

  PROCEDURE Add (var: INTEGER;  slot, expr: TEXT) =
    VAR k := n;
    BEGIN
      key := dbgVars[var].argNo;
      IF key = 0 THEN key := 100000 + dbgVars[var].line END;
      WHILE k > 0 AND order[k - 1].key > key DO order[k] := order[k - 1];  DEC(k) END;
      order[k].key := key;
      order[k].text := "  call void @llvm.dbg.declare(metadata ptr " & slot
        & ", metadata !" & Fmt.Int(dbgVars[var].metaIdx)
        & ", metadata !DIExpression(" & expr & ")), !dbg !"
        & Fmt.Int(curDbgLocIdx) & "\n";
      INC(n);
    END Add;

  BEGIN
    FOR j := 0 TO dbgVarN - 1 DO
      IF dbgVars[j].isParam AND dbgVars[j].spIdx = sp THEN
        VAR slot := "%dbg." & Fmt.Int(j);  v := dbgVars[j].allocaVal;
        BEGIN
          Wr.PutText(wr, "  " & slot & " = alloca ");
          LLType(wr, MSIR.ValueType(v));
          Wr.PutText(wr, "\n  store ");
          LLTypedVal(wr, v);
          Wr.PutText(wr, ", ptr " & slot & "\n");
          IF dbgVars[j].byValue THEN Add(j, slot, "") ELSE Add(j, slot, "DW_OP_deref") END;
        END;
      END;
    END;
    FOR k := 0 TO dbgWaiting.size() - 1 DO
      i := dbgWaiting.get(k);
      FOR j := 0 TO dbgVarN - 1 DO
        IF dbgVars[j].allocaVal = MSIR.InsnResult(i) THEN
          IF MSIR.AllocaDbgIndirect(i)
            THEN Add(j, MSIR.ValueName(MSIR.InsnResult(i)), "DW_OP_deref");
            ELSE Add(j, MSIR.ValueName(MSIR.InsnResult(i)), "");
          END;
          EXIT;
        END;
      END;
    END;
    FOR k := 0 TO n - 1 DO Wr.PutText(wr, order[k].text) END;
    dbgWaiting := NIL;
  END DeclareDbgVars;

(* Emit all DWARF metadata nodes at the end of the module .ll output. *)
PROCEDURE EmitDebugMetadata(wr: Wr.T) =
  CONST
    (* name / DW_ATE encoding / bit size for the NBT fixed basic types.
       Indices must match BTypeIdx().
       Slot 8 = ADDRESS: used for Ptr/GcRef/GcSlot allocas — ensures every
       DILocalVariable that gets an @llvm.dbg.declare call has a type,
       which is required by LLVM 22's DWARF emitter. *)
    BName = ARRAY [0..NBT-1] OF TEXT {
      "INTEGER", "CARDINAL", "INTEGER32", "CARDINAL32",
      "BOOLEAN", "REAL",     "LONGREAL",  "CHAR",    "ADDRESS" };
    BAte  = ARRAY [0..NBT-1] OF TEXT {
      "DW_ATE_signed",      "DW_ATE_unsigned",     "DW_ATE_signed",       "DW_ATE_unsigned",
      "DW_ATE_boolean",     "DW_ATE_float",        "DW_ATE_float",        "DW_ATE_unsigned_char",
      "DW_ATE_address" };
    BBits = ARRAY [0..NBT-1] OF INTEGER { 64, 64, 32, 32, 1, 32, 64, 8, 64 };
  VAR cuFileIdx: INTEGER;
      dir: TEXT;
  BEGIN
    IF dbgFileN = 0 OR dbgEntryN = 0 THEN RETURN END;
    cuFileIdx := dbgFiles[0].metaIdx;
    Wr.PutText(wr, "\n; DWARF debug metadata\n");

    (* DISubprogram nodes: name = short display name, linkageName = mangled linker name,
       scope = DINamespace so LLDB exposes Module::Proc lookup. *)
    FOR k := 0 TO dbgEntryN - 1 DO
      VAR p       := dbgEntries[k].proc;
          spIdx   := dbgEntries[k].metaIdx;
          dispName := MSIR.ProcName(p);
          mangName := LLSymbol(p);
          fileIdx := GetProcFileIdx(p);
          line    := MSIR.ProcSrcLine(p);
      BEGIN
        Wr.PutText(wr, "!" & Fmt.Int(spIdx)
          & " = distinct !DISubprogram(name: \""     & dispName
          & "\", linkageName: \""                    & mangName
          & "\", scope: !"                           & Fmt.Int(dbgNsIdx)
          & ", file: !"                              & Fmt.Int(fileIdx)
          & ", line: "                               & Fmt.Int(line)
          & ", type: !"                              & Fmt.Int(dbgStIdx)
          & ", scopeLine: "                          & Fmt.Int(line)
          & ", unit: !2, spFlags: DISPFlagDefinition)\n");
      END;
    END;

    (* DILocation(line:0) nodes — one per proc, used as !dbg on call/invoke
       to satisfy LLVM's "inlinable call must have !dbg" check. *)
    FOR k := 0 TO dbgEntryN - 1 DO
      Wr.PutText(wr, "!" & Fmt.Int(dbgEntries[k].locIdx)
        & " = !DILocation(line: 0, column: 0, scope: !"
        & Fmt.Int(dbgEntries[k].metaIdx) & ")\n");
    END;

    (* DILocalVariable nodes — one per tracked alloca. *)
    FOR j := 0 TO dbgVarN - 1 DO
      VAR e := dbgVars[j];
      BEGIN
        Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
          & " = !DILocalVariable(name: \""   & e.varName
          & "\", scope: !"                   & Fmt.Int(e.spIdx)
          & ", file: !"                      & Fmt.Int(e.fileIdx)
          & ", line: "                       & Fmt.Int(e.line)
          & ", type: !"                      & Fmt.Int(e.typeMetaIdx));
        IF e.argNo > 0 THEN Wr.PutText(wr, ", arg: " & Fmt.Int(e.argNo)) END;
        IF e.artificial THEN Wr.PutText(wr, ", flags: DIFlagArtificial") END;
        Wr.PutText(wr, ")\n");
      END;
    END;

    (* Phase 4: composite type nodes — !DICompositeType + elements tuple + children. *)
    FOR k := 0 TO dbgTypeN - 1 DO
      VAR e  := dbgTypes[k];
          nm : TEXT := NIL;
      BEGIN
        IF e.name # NIL THEN
          nm := e.name;
        ELSIF dbgTypes[k].msirType # NIL THEN
          nm := MSIR.StructName(dbgTypes[k].msirType);
        END;
        IF nm = NIL THEN nm := "" END;
        IF e.kind = 0 THEN
          (* Struct: DW_TAG_structure_type with per-field DIDerivedType children *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DICompositeType(tag: DW_TAG_structure_type"
            & ", name: \""  & nm & "\""
            & ", size: "    & Fmt.Int(e.totalBits)
            & ", elements: !" & Fmt.Int(e.elemsTupleIdx)
            & Annotations(e) & ")\n");
          EmitAnnotations(wr, e);
          (* elements tuple *)
          Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
          FOR c := 0 TO e.childCount - 1 DO
            IF c > 0 THEN Wr.PutText(wr, ", ") END;
            Wr.PutText(wr, "!" & Fmt.Int(dbgChildren[e.childBase + c].metaIdx));
          END;
          Wr.PutText(wr, "}\n");
          (* member nodes *)
          FOR c := 0 TO e.childCount - 1 DO
            VAR ch := dbgChildren[e.childBase + c];
                chName := ch.name;
            BEGIN
              IF chName = NIL THEN chName := "" END;
              Wr.PutText(wr, "!" & Fmt.Int(ch.metaIdx)
                & " = !DIDerivedType(tag: DW_TAG_member"
                & ", name: \""  & chName & "\"");
              IF ch.typeRef >= 0 THEN
                Wr.PutText(wr, ", baseType: !" & Fmt.Int(ch.typeRef));
              END;
              Wr.PutText(wr, ", size: "   & Fmt.Int(ch.size)
                & ", offset: " & Fmt.Int(ch.offset));
              IF ch.bitField THEN
                (* extraData: the start of the word holding the field *)
                Wr.PutText(wr, ", flags: DIFlagBitField, extraData: i64 "
                  & Fmt.Int((ch.offset DIV Target.Integer.size)
                              * Target.Integer.size));
              END;
              Wr.PutText(wr, ")\n");
            END;
          END;
        ELSIF e.kind = 1 THEN
          (* FixedArray: DW_TAG_array_type with one DISubrange child *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DICompositeType(tag: DW_TAG_array_type");
          IF e.baseTypeRef >= 0 THEN
            Wr.PutText(wr, ", baseType: !" & Fmt.Int(e.baseTypeRef));
          END;
          Wr.PutText(wr, ", size: "    & Fmt.Int(e.totalBits)
            & ", elements: !" & Fmt.Int(e.elemsTupleIdx) & ")\n");
          (* elements tuple *)
          Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
          IF e.childCount > 0 THEN
            Wr.PutText(wr, "!" & Fmt.Int(dbgChildren[e.childBase].metaIdx));
          END;
          Wr.PutText(wr, "}\n");
          (* single DISubrange child *)
          IF e.childCount > 0 THEN
            VAR ch := dbgChildren[e.childBase];
            BEGIN
              Wr.PutText(wr, "!" & Fmt.Int(ch.metaIdx)
                & " = !DISubrange(count: " & Fmt.Int(ch.count));
              IF ch.offset # 0 THEN
                Wr.PutText(wr, ", lowerBound: " & Fmt.Int(ch.offset));
              END;
              Wr.PutText(wr, ")\n");
            END;
          END;
        ELSIF e.kind = 2 THEN
          (* Enum: DW_TAG_enumeration_type with DIEnumerator children *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DICompositeType(tag: DW_TAG_enumeration_type"
            & ", name: \""    & nm & "\"");
          IF e.baseTypeRef >= 0 THEN
            Wr.PutText(wr, ", baseType: !" & Fmt.Int(e.baseTypeRef));
          END;
          Wr.PutText(wr, ", size: "      & Fmt.Int(e.totalBits)
            & ", elements: !" & Fmt.Int(e.elemsTupleIdx)
            & Annotations(e) & ")\n");
          EmitAnnotations(wr, e);
          Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
          FOR c := 0 TO e.childCount - 1 DO
            IF c > 0 THEN Wr.PutText(wr, ", ") END;
            Wr.PutText(wr, "!" & Fmt.Int(dbgChildren[e.childBase + c].metaIdx));
          END;
          Wr.PutText(wr, "}\n");
          FOR c := 0 TO e.childCount - 1 DO
            VAR ch := dbgChildren[e.childBase + c];
            BEGIN
              Wr.PutText(wr, "!" & Fmt.Int(ch.metaIdx)
                & " = !DIEnumerator(name: \"" & ch.name & "\""
                & ", value: " & EnumValue(ch) & ")\n");
            END;
          END;
        ELSIF e.kind = 10 THEN
          EmitOpenArrayType(wr, e);
        ELSIF e.kind = 3 THEN
          (* kind = 3: OpenArray dope-vector — DW_TAG_structure_type with
             {data: ADDRESS, count: INTEGER} or {data, count0, count1, ...} fields *)
          VAR rank := e.totalBits DIV Target.Address.size - 1;
          BEGIN
            Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
              & " = !DICompositeType(tag: DW_TAG_structure_type"
              & ", name: \"__dope_" & Fmt.Int(rank) & "\""
              & ", size: "          & Fmt.Int(e.totalBits)
              & ", elements: !"     & Fmt.Int(e.elemsTupleIdx) & ")\n");
            Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
            FOR c := 0 TO e.childCount - 1 DO
              IF c > 0 THEN Wr.PutText(wr, ", ") END;
              Wr.PutText(wr, "!" & Fmt.Int(dbgChildren[e.childBase + c].metaIdx));
            END;
            Wr.PutText(wr, "}\n");
            FOR c := 0 TO e.childCount - 1 DO
              VAR ch := dbgChildren[e.childBase + c];
              BEGIN
                Wr.PutText(wr, "!" & Fmt.Int(ch.metaIdx)
                  & " = !DIDerivedType(tag: DW_TAG_member"
                  & ", name: \""  & ch.name & "\""
                  & ", baseType: !" & Fmt.Int(ch.typeRef)
                  & ", size: "    & Fmt.Int(ch.size)
                  & ", offset: "  & Fmt.Int(ch.offset) & ")\n");
              END;
            END;
          END;
        ELSIF e.kind = 4 THEN
          (* kind = 4: Object body — DW_TAG_structure_type with vtable ptr + all fields. *)
          VAR objName := MSIR.ObjectName(e.msirType);
          BEGIN
            IF objName = NIL THEN objName := "OBJECT" END;
            Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
              & " = !DICompositeType(tag: DW_TAG_structure_type"
              & ", name: \""    & objName & "\""
              & ", size: "      & Fmt.Int(e.totalBits)
              & ", elements: !" & Fmt.Int(e.elemsTupleIdx) & ")\n");
            Wr.PutText(wr, "!" & Fmt.Int(e.elemsTupleIdx) & " = !{");
            FOR c := 0 TO e.childCount - 1 DO
              IF c > 0 THEN Wr.PutText(wr, ", ") END;
              Wr.PutText(wr, "!" & Fmt.Int(dbgChildren[e.childBase + c].metaIdx));
            END;
            Wr.PutText(wr, "}\n");
            FOR c := 0 TO e.childCount - 1 DO
              VAR ch := dbgChildren[e.childBase + c];
              BEGIN
                Wr.PutText(wr, "!" & Fmt.Int(ch.metaIdx)
                  & " = !DIDerivedType(tag: DW_TAG_member"
                  & ", name: \""  & ch.name & "\""
                  & ", baseType: !" & Fmt.Int(ch.typeRef)
                  & ", size: "    & Fmt.Int(ch.size)
                  & ", offset: "  & Fmt.Int(ch.offset) & ")\n");
              END;
            END;
          END;
        ELSIF e.kind = 5 THEN
          (* kind = 5: Object pointer — DW_TAG_pointer_type → object body struct. *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DIDerivedType(tag: DW_TAG_pointer_type"
            & ", baseType: !" & Fmt.Int(e.baseTypeRef)
            & ", size: "      & Fmt.Int(Target.Address.size) & ")\n");
        ELSIF e.kind = 6 THEN
          (* kind = 6: a named basic type (BOOLEAN, CHAR, a set's word) *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DIBasicType(name: \"" & nm & "\""
            & ", size: " & Fmt.Int(e.totalBits)
            & ", encoding: " & e.enc & ")\n");
        ELSIF e.kind = 7 THEN
          (* kind = 7: a named type or subrange, as a typedef of its base *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DIDerivedType(tag: DW_TAG_typedef, name: \"" & nm & "\"");
          IF e.baseTypeRef >= 0 THEN
            Wr.PutText(wr, ", baseType: !" & Fmt.Int(e.baseTypeRef));
          END;
          Wr.PutText(wr, Annotations(e) & ")\n");
          EmitAnnotations(wr, e);
        ELSIF e.kind = 8 THEN
          (* kind = 8: a reference: DW_TAG_pointer_type to its referent *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DIDerivedType(tag: DW_TAG_pointer_type");
          IF Text.Length(nm) > 0 THEN Wr.PutText(wr, ", name: \"" & nm & "\"") END;
          IF e.baseTypeRef >= 0 THEN
            Wr.PutText(wr, ", baseType: !" & Fmt.Int(e.baseTypeRef));
          ELSE
            Wr.PutText(wr, ", baseType: null");
          END;
          Wr.PutText(wr, ", size: " & Fmt.Int(Target.Address.size)
            & Annotations(e) & ")\n");
          EmitAnnotations(wr, e);
        ELSIF e.kind = 9 THEN
          (* kind = 9: a procedure value: pointer to a subroutine type *)
          Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
            & " = !DIDerivedType(tag: DW_TAG_pointer_type");
          IF Text.Length(nm) > 0 THEN Wr.PutText(wr, ", name: \"" & nm & "\"") END;
          Wr.PutText(wr, ", baseType: !" & Fmt.Int(dbgStIdx)
            & ", size: " & Fmt.Int(Target.Address.size) & ")\n");
        END;
      END;
    END;

    (* Per-line DILocation nodes (Phase 3 — one per unique (subprogram, line) pair). *)
    FOR k := 0 TO dbgLocN - 1 DO
      VAR e := dbgLocs[k];
      BEGIN
        Wr.PutText(wr, "!" & Fmt.Int(e.metaIdx)
          & " = !DILocation(line: " & Fmt.Int(e.line)
          & ", column: 0, scope: !"  & Fmt.Int(e.spIdx) & ")\n");
      END;
    END;

    (* DIFile nodes: a file's name as cm3 was given it, relative to the
       build directory, where the compiler runs (as a C compiler does). *)
    TRY dir := Process.GetWorkingDirectory();
    EXCEPT OSError.E => dir := ".";
    END;
    FOR j := 0 TO dbgFileN - 1 DO
      Wr.PutText(wr, "!" & Fmt.Int(dbgFiles[j].metaIdx)
        & " = !DIFile(filename: \"" & LLPath(dbgFiles[j].name)
        & "\", directory: \""       & LLPath(dir) & "\")\n");
    END;

    (* DINamespace — wraps all procs in the module so LLDB exposes Module::Proc. *)
    Wr.PutText(wr, "!" & Fmt.Int(dbgNsIdx)
      & " = !DINamespace(name: \""  & MSIR.ModuleName(curEmitModule)
      & "\", scope: !2)\n");

    (* Null-list and shared void-return subroutine type. *)
    Wr.PutText(wr, "!" & Fmt.Int(dbgNlIdx) & " = !{null}\n");
    Wr.PutText(wr, "!" & Fmt.Int(dbgStIdx)
      & " = !DISubroutineType(types: !" & Fmt.Int(dbgNlIdx) & ")\n");

    (* Fixed set of DIBasicType nodes (indices BTypeIdx → btBase+k). *)
    FOR k := 0 TO NBT - 1 DO
      Wr.PutText(wr, "!" & Fmt.Int(dbgBtBase + k)
        & " = !DIBasicType(name: \""  & BName[k]
        & "\", size: "                & Fmt.Int(BBits[k])
        & ", encoding: "              & BAte[k]  & ")\n");
    END;

    (* Compile unit and module-level flags. *)
    (* DW_LANG_C99 by default: lldb, having no Modula-3 plugin, shows no
       variables for DW_LANG_Modula3 code, and C mode shows them all
       (MSIR-ROADMAP.md §3).  @M3msirdwarfm3 restores DW_LANG_Modula3, for
       a debugger that understands it. *)
    VAR retained := "";
    BEGIN
      FOR j := 0 TO dbgGlobalN - 1 DO
        WITH e = dbgGlobals[j] DO
          Wr.PutText(wr, "!" & Fmt.Int(e.gveIdx)
            & " = !DIGlobalVariableExpression(var: !" & Fmt.Int(e.gveIdx + 1));
          IF e.byteOff # 0 THEN
            Wr.PutText(wr, ", expr: !DIExpression(DW_OP_plus_uconst, "
                           & Fmt.Int(e.byteOff) & "))\n");
          ELSE
            Wr.PutText(wr, ", expr: !DIExpression())\n");
          END;
          Wr.PutText(wr, "!" & Fmt.Int(e.gveIdx + 1)
            & " = distinct !DIGlobalVariable(name: \"" & e.name
            & "\", scope: !" & Fmt.Int(dbgNsIdx)
            & ", file: !" & Fmt.Int(cuFileIdx)
            & ", line: " & Fmt.Int(e.line)
            & ", type: !" & Fmt.Int(e.typeRef)
            & ", isLocal: false, isDefinition: true)\n");
        END;
      END;
      IF dbgGlobalsIdx >= 0 THEN
        retained := ", globals: !" & Fmt.Int(dbgGlobalsIdx);
        Wr.PutText(wr, "!" & Fmt.Int(dbgGlobalsIdx) & " = !{");
        FOR j := 0 TO dbgGlobalN - 1 DO
          IF j > 0 THEN Wr.PutText(wr, ", ") END;
          Wr.PutText(wr, "!" & Fmt.Int(dbgGlobals[j].gveIdx));
        END;
        Wr.PutText(wr, "}\n");
      END;
      IF dbgRetainedIdx >= 0 THEN
        retained := retained & ", retainedTypes: !" & Fmt.Int(dbgRetainedIdx);
        Wr.PutText(wr, "!" & Fmt.Int(dbgRetainedIdx) & " = !{");
        FOR j := 0 TO dbgRetainedN - 1 DO
          IF j > 0 THEN Wr.PutText(wr, ", ") END;
          Wr.PutText(wr, "!" & Fmt.Int(dbgRetained[j]));
        END;
        Wr.PutText(wr, "}\n");
      END;
      Wr.PutText(wr, "!2 = distinct !DICompileUnit("
        & "language: " & DwarfLanguage() & ", file: !" & Fmt.Int(cuFileIdx)
        & ", producer: \"CM3 MSIR\", isOptimized: false"
        & ", runtimeVersion: 0, emissionKind: FullDebug" & retained & ")\n");
    END;
    Wr.PutText(wr, "!0 = !{i32 2, !\"Dwarf Version\", i32 4}\n");
    Wr.PutText(wr, "!1 = !{i32 2, !\"Debug Info Version\", i32 3}\n");
    Wr.PutText(wr, "!llvm.module.flags = !{!0, !1}\n");
    Wr.PutText(wr, "!llvm.dbg.cu = !{!2}\n");
  END EmitDebugMetadata;

(* TRUE if p is the current module's body, which its binder calls. *)
PROCEDURE IsModuleBody(p: MSIR.Proc): BOOLEAN =
  VAR mn: TEXT;  sym := LLSymbol(p);
  BEGIN
    IF curEmitModule = NIL THEN RETURN FALSE END;
    mn := MSIR.ModuleName(curEmitModule);
    RETURN Text.Equal(sym, mn & "__" & mn & "_M3")
        OR Text.Equal(sym, mn & "__" & mn & "_I3");
  END IsModuleBody;

PROCEDURE EmitProc(wr: Wr.T;  p: MSIR.Proc) =
  VAR
    nb    := MSIR.ProcBlockCount(p);
    rtype := MSIR.ProcResultType(p);
  BEGIN
    auxN := 0;   (* reset per-function auxiliary counter *)

    IF nb = 0 THEN
      (* External declaration — no body *)
      VAR sig := CSigOf(p);
      BEGIN
        IF sig # NIL THEN EmitCDeclare(wr, p, sig);  RETURN END;
      END;
      Wr.PutText(wr, "declare ");
      IF ReturnsFresh(p) THEN Wr.PutText(wr, "noalias ") END;
      Wr.PutText(wr, ResultExt(rtype));
      LLType(wr, rtype);
      Wr.PutText(wr, " @");
      Wr.PutText(wr, LLSymbol(p));
      EmitParamTypeList(wr, p);
      Wr.PutText(wr, "\n");
      RETURN;
    END;

    Wr.PutText(wr, "\ndefine ");
    IF MSIR.ProcGetLinkage(p) = MSIR.Linkage.Internal THEN
      Wr.PutText(wr, "internal ");
    END;
    Wr.PutText(wr, ResultExt(rtype));
    LLType(wr, rtype);
    Wr.PutText(wr, " @");
    Wr.PutText(wr, LLSymbol(p));
    EmitParamList(wr, p);
    (* The module body runs once, so inlining it into the binder gains
       nothing, and the binder has no DISubprogram: inlined there, the body
       and everything inlined into it would lose their debug information. *)
    IF IsModuleBody(p) THEN Wr.PutText(wr, " noinline") END;
    (* Otherwise LLVM takes a load through a pointer to show that it is not
       null, deletes a NIL check that follows, and then the load too if
       nothing uses it (MSIR-design B113). *)
    Wr.PutText(wr, " null_pointer_is_valid");
    (* Always emit personality so C++ exceptions can propagate through MSIR
       frames without triggering terminate() in nounwind functions. *)
    Wr.PutText(wr, " personality ptr @__gxx_personality_v0");
    VAR dbgIdx := GetProcMetaIdx(p); BEGIN
      IF dbgIdx >= 0 THEN
        Wr.PutText(wr, " !dbg !" & Fmt.Int(dbgIdx));
      END;
    END;
    Wr.PutText(wr, " {\n");

    curDbgLocIdx := GetProcLocIdx(p);
    curEmitProc  := p;
    FindBigCopies(p);

    (* Inline the entry block (block 0) so param declares land inside it.
       @llvm.dbg.declare instructions must be inside a basic block, not before
       the first block label. *)
    VAR b0 := MSIR.ProcBlock(p, 0);
        n0 := MSIR.BlockInsnCount(b0);
    BEGIN
      Wr.PutText(wr, MSIR.BlockLabel(b0) & ":\n");
      EmitCAbiBuffers(wr, p);
      dbgPrologueEnd := -1;
      IF dbgEnabled AND curDbgLocIdx >= 0 THEN
        dbgWaiting := NEW(RefSeq.T).init();
        FOR k := 0 TO n0 - 1 DO
          IF TakesParam(MSIR.BlockInsn(b0, k)) THEN dbgPrologueEnd := k END;
        END;
      END;
      FOR k := 0 TO n0 - 1 DO
        VAR i := MSIR.BlockInsn(b0, k);
        BEGIN
          IF dbgWaiting # NIL AND MSIR.InsnOp(i) # MSIR.Op.Alloca THEN
            DeclareDbgVars(wr, p);
          END;
          inDbgPrologue := k <= dbgPrologueEnd;
          EmitInsnDbg(wr, i);
        END;
      END;
      inDbgPrologue := FALSE;
      dbgWaiting := NIL;
      IF n0 = 0 OR NOT MSIR.BlockIsTerminated(b0) THEN
        Wr.PutText(wr, "  unreachable\n");
      END;
    END;

    FOR bi := 1 TO nb - 1 DO
      EmitBlock(wr, MSIR.ProcBlock(p, bi));
    END;
    curDbgLocIdx := -1;
    curEmitProc  := NIL;

    Wr.PutText(wr, "}\n");
  END EmitProc;

(*----------------------------------------------------- global emission *)

PROCEDURE EmitGlobal(wr: Wr.T;  g: MSIR.Global;  m: MSIR.Module) =
  VAR t := MSIR.GlobalType(g);
  BEGIN
    IF MSIR.GlobalByteOffset(g) >= 0 AND NOT MSIR.GlobalIsExternal(g) THEN
      (* Struct-embedded: alias is emitted by the typed-alias loop; skip here. *)
      RETURN;
    END;
    Wr.PutText(wr, "@");
    IF MSIR.GlobalIsExternal(g) THEN
      Wr.PutText(wr, MSIR.GlobalName(g));
      Wr.PutText(wr, " = external global ");
      IF MSIR.GlobalIsTraced(g) OR t = NIL OR MSIR.Kind(t) = MSIR.TypeKind.Void THEN
        Wr.PutText(wr, "ptr");
      ELSE
        LLType(wr, t);
      END;
    ELSE
      Wr.PutText(wr, MSIR.GlobalName(g));
      (* An interface variable's backing global is emitted by BOTH the interface
         unit and its same-name implementation module (MODULE Z EXPORTS Z) — two
         strong defs are a link-time duplicate (e.g. RTHeapRep.align in m3core).
         Such globals are flagged weak by the front end (GlobalSetWeak) so the
         interface's strong def wins and the module's is a safe BSS fallback.
         Module-PRIVATE globals are NOT flagged, so they stay strong and remain
         externally referenceable (e.g. a C test harness referencing Main.gCounter). *)
      IF MSIR.GlobalIsPrivate(g) THEN
        (* Compiler-generated, per-unit data (e.g. Formal's constdope_N):
           every unit numbers its own from 0, so external linkage gives
           duplicate definitions at link time. *)
        Wr.PutText(wr, " = internal global ");
      ELSIF MSIR.GlobalIsWeak(g) THEN
        Wr.PutText(wr, " = weak global ");
      ELSE
        Wr.PutText(wr, " = global ");
      END;
      VAR nb := MSIR.GlobalBackingBytes(g);
      BEGIN
        IF nb > 0 THEN
          (* Indirect-global backing storage: emit as a byte array of the
             declared size (zero-initialized, matching the CG's BSS bss_var). *)
          Wr.PutText(wr, "[" & Fmt.Int(nb) & " x i8] zeroinitializer");
        ELSIF MSIR.GlobalIsTraced(g) THEN
          Wr.PutText(wr, "ptr null");  (* traced ref slot starts as null ptr *)
        ELSIF t = NIL OR MSIR.Kind(t) = MSIR.TypeKind.Void THEN
          Wr.PutText(wr, "ptr null");  (* void-typed untraced slot — treat as ptr *)
        ELSE
          LLType(wr, t);
          Wr.PutText(wr, " zeroinitializer");
        END;
      END;
    END;
    IF NOT MSIR.GlobalIsExternal(g) THEN EmitGlobalDbg(wr, MSIR.GlobalName(g)) END;
    Wr.PutText(wr, "\n");
  END EmitGlobal;

(*------------------------------------------------------- declare emit *)

(* p is one of the module's allocators (MSIR.RtHook NewTracedRef to
   NewUntracedArray), whose result is
   memory nothing else reaches (O25): LLVM's noalias, as for malloc. *)
PROCEDURE ReturnsFresh(p: MSIR.Proc): BOOLEAN =
  BEGIN
    IF curEmitModule = NIL OR p = NIL THEN RETURN FALSE END;
    FOR h := MSIR.RtHook.NewTracedRef TO MSIR.RtHook.NewUntracedArray DO
      IF MSIR.ModuleRtHook(curEmitModule, h) = p THEN
        RETURN MSIR.ProcResultType(p) # NIL
           AND IsPtrKind(MSIR.Kind(MSIR.ProcResultType(p)));
      END;
    END;
    RETURN FALSE;
  END ReturnsFresh;

PROCEDURE EmitDeclare(wr: Wr.T;  p: MSIR.Proc) =
  VAR rtype := MSIR.ProcResultType(p);
      sig   := CSigOf(p);
  BEGIN
    IF sig # NIL THEN EmitCDeclare(wr, p, sig);  RETURN END;
    Wr.PutText(wr, "declare ");
    IF ReturnsFresh(p) THEN Wr.PutText(wr, "noalias ") END;
    Wr.PutText(wr, ResultExt(rtype));
    LLType(wr, rtype);
    Wr.PutText(wr, " @");
    Wr.PutText(wr, LLSymbol(p));
    EmitParamTypeList(wr, p);
    Wr.PutText(wr, "\n");
  END EmitDeclare;

(*----------------------------------------------- TypeCell / ObjectTypeCell emission *)

PROCEDURE EmitTextLiterals(wr: Wr.T;  m: MSIR.Module) =
  (* Emit TextLiteral.T globals for every string literal in the module.
     Layout of each @textlit_N:
       { i{AP} gc_header, ptr method_list, i{IP} cnt, [len+1 x i8] chars }
     Literal data comes from the module's text literal table (the
     ModuleTextLit procedures), which the front end fills as it compiles
     each literal. *)
  VAR
    GcHeader := Word.Shift(TEXT_typecode,
                           M3RT.RH_shift(M3RT.RH_typecode_offset,
                                         M3RT.RH_typecode_size));
    ip       := "i" & Fmt.Int(Target.Integer.size);
    ap       := "i" & Fmt.Int(Target.Address.size);
  VAR n := MSIR.ModuleTextLitCount(m);
  BEGIN
    IF n = 0 THEN RETURN END;
    Wr.PutText(wr, "\n; TEXT literal globals\n");

    (* declare lines for the 5 TextLiteral vtable methods.
       Names come from the MSIR.Proc stubs set by MSIREmit via RunTyme.LookUpProc;
       the stubs are also added to the externs list in CollectExterns so
       EmitDeclare emits their full signatures. *)

    Wr.PutText(wr, "@textlit_methods = internal constant [5 x ptr] [\n");
    FOR i := 0 TO 4 DO
      VAR p    := MSIR.ModuleRtHook(m, VAL(ORD(MSIR.RtHook.TextLitInfo) + i, MSIR.RtHook));
          name : TEXT;
      BEGIN
        name := LLHookName(p);
        Wr.PutText(wr, "  ptr @" & name);
      END;
      IF i < 4 THEN Wr.PutText(wr, ",") END;
      Wr.PutText(wr, "\n");
    END;
    Wr.PutText(wr, "]\n");

    FOR uid := 0 TO n - 1 DO
      VAR
        chars      := MSIR.ModuleTextLitChars(m, uid);
        cnt        := MSIR.ModuleTextLitCnt(m, uid);
        len        := ABS(cnt);
        wide       := cnt < 0;
        wcharBytes : INTEGER;
        byteCount  : INTEGER;
      BEGIN
        IF wide
          THEN wcharBytes := Target.WideCharSize() DIV Target.Char.size;
          ELSE wcharBytes := 1;
        END;
        byteCount := len * wcharBytes + wcharBytes;
        Wr.PutText(wr, "@textlit_" & Fmt.Int(uid) & " = internal constant { " & ap & ", ptr, " & ip & ", ["
                       & Fmt.Int(byteCount) & " x i8] } { " & ap & " "
                       & Fmt.Int(GcHeader)
                       & ", ptr @textlit_methods, " & ip & " " & Fmt.Int(cnt) & ", ["
                       & Fmt.Int(byteCount) & " x i8] c\"");
        (* Emit body bytes: for 8-bit, 1 byte/char; for wide, wcharBytes bytes/char *)
        FOR j := 0 TO len * wcharBytes - 1 DO
          VAR c := ORD(Text.GetChar(chars, j));
          BEGIN
            IF c >= 32 AND c < 127 AND c # ORD('"') AND c # ORD('\\') THEN
              Wr.PutChar(wr, VAL(c, CHAR));
            ELSE
              Wr.PutText(wr, "\\");
              Wr.PutText(wr, Fmt.Pad(Fmt.Unsigned(c, 16), 2, '0'));
            END;
          END;
        END;
        (* Null terminator: wcharBytes zero bytes *)
        FOR k := 0 TO wcharBytes - 1 DO Wr.PutText(wr, "\\00") END;
        Wr.PutText(wr, "\" }\n");
      END;
    END;
  END EmitTextLiterals;

PROCEDURE EmitConstArrays(wr: Wr.T;  m: MSIR.Module) =
  VAR n := MSIR.ModuleConstArrayCount(m);
  BEGIN
    IF n = 0 THEN RETURN END;
    Wr.PutText(wr, "\n; CONST array globals\n");
    FOR i := 0 TO n - 1 DO
      VAR
        ca  := MSIR.ModuleConstArray(m, i);
        cnt := MSIR.ConstArrayEltCount(ca);
      BEGIN
        IF MSIR.ConstArrayIsWritable(ca) THEN
          Wr.PutText(wr, "@" & MSIR.ConstArrayName(ca)
                         & " = private global [" & Fmt.Int(cnt) & " x ");
        ELSE
          Wr.PutText(wr, "@" & MSIR.ConstArrayName(ca)
                         & " = private constant [" & Fmt.Int(cnt) & " x ");
        END;
        IF cnt > 0
           AND MSIR.GetValueKind(MSIR.ConstArrayElt(ca, 0))
                 IN SET OF MSIR.ValueKind { MSIR.ValueKind.ConstStruct,
                                            MSIR.ValueKind.ConstAggArray } THEN
          (* the elements' type as LLTypedVal writes it (see LLConstType) *)
          LLConstType(wr, MSIR.ConstArrayElt(ca, 0));
        ELSE
          LLType(wr, MSIR.ConstArrayEltType(ca));
        END;
        Wr.PutText(wr, "] [");
        IF cnt = 0 THEN
          Wr.PutText(wr, "]\n");
        ELSE
          Wr.PutText(wr, "\n");
          FOR j := 0 TO cnt - 1 DO
            Wr.PutText(wr, "  ");
            LLTypedVal(wr, MSIR.ConstArrayElt(ca, j));
            IF j < cnt - 1 THEN Wr.PutText(wr, ",") END;
            Wr.PutText(wr, "\n");
          END;
          Wr.PutText(wr, "]\n");
        END;
      END;
    END;
  END EmitConstArrays;

(* FieldKind: abstract category driving the RT0 struct layout walker.
   Walker converts each kind to its LLVM type and natural-alignment size,
   inserting [N x i8] padding fields where the ABI requires it. *)
TYPE FieldKind = { I8, I64, IP, Ptr };

(* Logical field indices for RT0.Typecell — no slots for padding. *)
CONST
  TC_typecode   = 0;   TC_selfID    = 1;   TC_fp         = 2;
  TC_traced     = 3;   TC_kind      = 4;   TC_link_state = 5;
  TC_dataAlign  = 6;   TC_dataSize  = 7;   TC_type_map   = 8;
  TC_gc_map     = 9;   TC_type_desc = 10;  TC_initProc   = 11;
  TC_brand_ptr  = 12;  TC_name      = 13;  TC_next       = 14;
  TC_nBase      = 15;

(* RT0.ObjectTypecell extension field indices (relative to TC_nBase). *)
CONST
  OTCe_parentID       = 0;
  OTCe_linkProc       = 1;
  OTCe_dataOffset     = 2;
  OTCe_methodOffset   = 3;
  OTCe_methodSize     = 4;
  OTCe_defaultMethods = 5;
  OTCe_parent         = 6;
  OTC_nExt            = 7;

(* RT0.ArrayTypecell extension field indices (relative to TC_nBase). *)
CONST
  ATCe_nDimensions = 0;
  ATCe_elementSize = 1;
  ATC_nExt         = 2;

(* RT0.TypeLink field indices. *)
CONST
  TL_defn     = 0;
  TL_typecode = 1;
  TL_nFields  = 2;

(* Field-kind arrays: one entry per logical field, parallel to field values.
   Walker inserts alignment padding between fields automatically. *)
CONST TCKinds = ARRAY [0 .. TC_nBase - 1] OF FieldKind {
  FieldKind.IP,   (* typecode *)
  FieldKind.IP,   (* selfID *)
  FieldKind.I64,  (* fp *)
  FieldKind.I8,   (* traced *)
  FieldKind.I8,   (* kind *)
  FieldKind.I8,   (* link_state *)
  FieldKind.I8,   (* dataAlignment *)
  FieldKind.IP,   (* dataSize *)
  FieldKind.Ptr,  (* type_map *)
  FieldKind.Ptr,  (* gc_map *)
  FieldKind.Ptr,  (* type_desc *)
  FieldKind.Ptr,  (* initProc *)
  FieldKind.Ptr,  (* brand_ptr *)
  FieldKind.Ptr,  (* name *)
  FieldKind.Ptr   (* next *)
};

CONST OTCExtKinds = ARRAY [0 .. OTC_nExt - 1] OF FieldKind {
  FieldKind.IP,   (* parentID *)
  FieldKind.Ptr,  (* linkProc *)
  FieldKind.IP,   (* dataOffset *)
  FieldKind.IP,   (* methodOffset *)
  FieldKind.IP,   (* methodSize *)
  FieldKind.Ptr,  (* defaultMethods *)
  FieldKind.Ptr   (* parent *)
};

CONST ATCExtKinds = ARRAY [0 .. ATC_nExt - 1] OF FieldKind {
  FieldKind.IP,   (* nDimensions *)
  FieldKind.IP    (* elementSize *)
};

CONST TLKinds = ARRAY [0 .. TL_nFields - 1] OF FieldKind {
  FieldKind.Ptr,  (* defn *)
  FieldKind.IP    (* typecode *)
};

PROCEDURE EmitMapBytes(wr: Wr.T;  name: TEXT;  gm: MSIR.GcMapBytes): TEXT =
  (* Emit `gm` as an internal [N x i8] constant named `name` and return
     "@name"; return "null" (emitting nothing) when gm is NIL or empty. *)
  BEGIN
    IF gm = NIL OR NUMBER(gm^) = 0 THEN RETURN "null" END;
    Wr.PutText(wr, "@" & name & " = internal constant ["
                 & Fmt.Int(NUMBER(gm^)) & " x i8] [");
    FOR i := 0 TO LAST(gm^) DO
      IF i > 0 THEN Wr.PutText(wr, ", ") END;
      Wr.PutText(wr, "i8 " & Fmt.Int(gm[i]));
    END;
    Wr.PutText(wr, "]\n");
    RETURN "@" & name;
  END EmitMapBytes;

PROCEDURE EmitBrand(wr: Wr.T;  name: TEXT;  d: MSIR.TypeDesc): TEXT =
  (* Emit the RT0 brand record for d as Brand.Compile lays it out (an INTEGER
     count of the characters' bytes, then the characters and a NUL character)
     and return "@name"; "null" when d is not branded. *)
  VAR
    cb    : INTEGER;
    chars := MSIR.TypeDescBrand(d, cb);
    n, k  : INTEGER;
    ipT   := RTFieldLLType(FieldKind.IP);
  BEGIN
    IF chars = NIL THEN RETURN "null" END;
    n := NUMBER(chars^);
    k := n + cb;
    Wr.PutText(wr, "@" & name & " = internal constant { " & ipT & ", ["
                 & Fmt.Int(k) & " x i8] } { " & ipT & " " & Fmt.Int(n)
                 & ", [" & Fmt.Int(k) & " x i8] [");
    FOR i := 0 TO k - 1 DO
      IF i > 0 THEN Wr.PutText(wr, ", ") END;
      IF i < n THEN Wr.PutText(wr, "i8 " & Fmt.Int(chars[i]));
               ELSE Wr.PutText(wr, "i8 0") END;
    END;
    Wr.PutText(wr, "] }\n");
    RETURN "@" & name;
  END EmitBrand;

(* A typecell's fingerprint (RT0.Typecell.fp, a Fingerprint.T) is eight
   bytes, the TypeDesc's in order, as MSIRToM3CG and MSIRToC write them.
   TCKinds makes the field an i64, so its constant is the i64 those bytes
   are in the target's byte order: byte k at bit MSIRLayout.OddIntShift (k,
   8), the least significant on a little-endian target and the most
   significant on a big-endian one.  Written in hex with LLVM's u0x
   prefix for an unsigned integer. *)
PROCEDURE FPHex(d: MSIR.TypeDesc): TEXT =
  VAR s := "u0x";  b: ARRAY [0..7] OF INTEGER;
  BEGIN
    FOR k := 0 TO 7 DO
      b[MSIRLayout.OddIntShift(k, 8) DIV 8] := MSIR.TypeDescFPByte(d, k);
    END;
    FOR j := 7 TO 0 BY -1 DO
      s := s & Fmt.Pad(Fmt.Int(b[j], 16), 2, '0');
    END;
    RETURN s;
  END FPHex;

PROCEDURE RTFieldSize(fk: FieldKind): INTEGER =
  BEGIN
    CASE fk OF
    | FieldKind.I8  => RETURN 1;
    | FieldKind.I64 => RETURN 8;
    | FieldKind.IP  => RETURN Target.Integer.bytes;
    | FieldKind.Ptr => RETURN Target.Address.bytes;
    END;
  END RTFieldSize;

PROCEDURE RTFieldLLType(fk: FieldKind): TEXT =
  BEGIN
    CASE fk OF
    | FieldKind.I8  => RETURN "i8";
    | FieldKind.I64 => RETURN "i64";
    | FieldKind.IP  => RETURN "i" & Fmt.Int(Target.Integer.size);
    | FieldKind.Ptr => RETURN "ptr";
    END;
  END RTFieldLLType;

(* D24: the field-kind tables above are the LLVM view of RT0 records whose
   canonical layout is M3RT's.  Check once per compiler run that the padded
   offsets the walker produces equal M3RT's, so a change on either side fails
   loudly instead of emitting typecells the runtime misreads. *)
VAR rtLayoutChecked := FALSE;

CONST EDKinds = ARRAY [0 .. 2] OF FieldKind {
  FieldKind.IP,   (* uid *)
  FieldKind.Ptr,  (* name *)
  FieldKind.IP    (* implicit *)
};

PROCEDURE PadOffsets(READONLY kinds: ARRAY OF FieldKind;  start: INTEGER;
                     VAR offs: ARRAY OF INTEGER): INTEGER =
  (* Byte offset of each field after natural-alignment padding, starting at
     byte 'start'; returns the end offset. *)
  VAR off := start;
  BEGIN
    FOR i := 0 TO LAST(kinds) DO
      VAR sz := RTFieldSize(kinds[i]);
      BEGIN
        INC(off, (-off) MOD sz);
        offs[i] := off;
        INC(off, sz);
      END;
    END;
    RETURN off;
  END PadOffsets;

PROCEDURE CheckLayout(what: TEXT;  READONLY kinds: ARRAY OF FieldKind;
                      start: INTEGER;  READONLY rt: ARRAY OF INTEGER;
                      rtSize: INTEGER): INTEGER =
  (* 'rt' and 'rtSize' are M3RT offsets in bits; 'start' and the result are
     bytes.  Returns the end offset. *)
  VAR
    offs := NEW(REF ARRAY OF INTEGER, NUMBER(kinds));
    B    := Target.Char.size;
    end  : INTEGER;
  BEGIN
    IF NUMBER(rt) # NUMBER(kinds) THEN
      Process.Crash("MSIRToLLVM: " & what & " has " & Fmt.Int(NUMBER(kinds))
                    & " fields, M3RT " & Fmt.Int(NUMBER(rt)));
    END;
    end := PadOffsets(kinds, start, offs^);
    FOR i := 0 TO LAST(kinds) DO
      IF offs[i] * B # rt[i] THEN
        Process.Crash("MSIRToLLVM: " & what & " field " & Fmt.Int(i)
                      & " at byte " & Fmt.Int(offs[i]) & ", M3RT says "
                      & Fmt.Int(rt[i] DIV B));
      END;
    END;
    IF end * B # rtSize THEN
      Process.Crash("MSIRToLLVM: " & what & " ends at byte " & Fmt.Int(end)
                    & ", M3RT size " & Fmt.Int(rtSize DIV B));
    END;
    RETURN end;
  END CheckLayout;

PROCEDURE CheckRTLayouts() =
  VAR
    tcEnd : INTEGER;
    miKinds : ARRAY [0 .. MSIR.MI_nFields - 1] OF FieldKind;
  BEGIN
    tcEnd := CheckLayout("RT0.Typecell", TCKinds, 0,
      ARRAY OF INTEGER {
        M3RT.TC_typecode, M3RT.TC_selfID, M3RT.TC_fp, M3RT.TC_traced,
        M3RT.TC_kind, M3RT.TC_link_state, M3RT.TC_dataAlignment,
        M3RT.TC_dataSize, M3RT.TC_type_map, M3RT.TC_gc_map,
        M3RT.TC_type_desc, M3RT.TC_initProc, M3RT.TC_brand, M3RT.TC_name,
        M3RT.TC_next }, M3RT.TC_SIZE);
    EVAL CheckLayout("RT0.ObjectTypecell", OTCExtKinds, tcEnd,
      ARRAY OF INTEGER {
        M3RT.OTC_parentID, M3RT.OTC_linkProc, M3RT.OTC_dataOffset,
        M3RT.OTC_methodOffset, M3RT.OTC_methodSize,
        M3RT.OTC_defaultMethods, M3RT.OTC_parent }, M3RT.OTC_SIZE);
    EVAL CheckLayout("RT0.ArrayTypecell", ATCExtKinds, tcEnd,
      ARRAY OF INTEGER { M3RT.ATC_nDimensions, M3RT.ATC_elementSize },
      M3RT.ATC_SIZE);
    FOR k := 0 TO LAST(miKinds) DO
      IF MIIsInt[k] THEN miKinds[k] := FieldKind.IP
                    ELSE miKinds[k] := FieldKind.Ptr END;
    END;
    EVAL CheckLayout("RT0.ModuleInfo", miKinds, 0,
      ARRAY OF INTEGER {
        M3RT.MI_file, M3RT.MI_type_cells, M3RT.MI_type_cell_ptrs,
        M3RT.MI_full_rev, M3RT.MI_part_rev, M3RT.MI_proc_info,
        M3RT.MI_try_scopes, M3RT.MI_var_map, M3RT.MI_gc_map,
        M3RT.MI_imports, M3RT.MI_link_state, M3RT.MI_binder,
        M3RT.MI_gc_flags }, M3RT.MI_SIZE);
    EVAL CheckLayout("RT0.ExceptionDesc", EDKinds, 0,
      ARRAY OF INTEGER { M3RT.ED_uid, M3RT.ED_name, M3RT.ED_implicit },
      M3RT.ED_SIZE);
  END CheckRTLayouts;

PROCEDURE EmitRTStructType(wr: Wr.T; name: TEXT;
                            READONLY kinds: ARRAY OF FieldKind) =
  BEGIN
    EmitRTStructTypeExt(wr, name, kinds, SUBARRAY(kinds, 0, 0));
  END EmitRTStructType;

(* Emit an LLVM named struct type for base + optional extension fields,
   inserting [N x i8] padding to match the C ABI natural-alignment layout. *)
PROCEDURE EmitRTStructTypeExt(wr: Wr.T; name: TEXT;
                               READONLY base: ARRAY OF FieldKind;
                               READONLY ext:  ARRAY OF FieldKind) =
  VAR off := 0; first := TRUE;
  BEGIN
    Wr.PutText(wr, "%" & name & " = type { ");
    FOR i := 0 TO LAST(base) DO
      VAR fk := base[i]; sz := RTFieldSize(fk); pad := (-off) MOD sz;
      BEGIN
        IF pad > 0 THEN
          IF NOT first THEN Wr.PutText(wr, ", ") END;
          Wr.PutText(wr, "[" & Fmt.Int(pad) & " x i8]");
          first := FALSE; INC(off, pad);
        END;
        IF NOT first THEN Wr.PutText(wr, ", ") END;
        Wr.PutText(wr, RTFieldLLType(fk));
        first := FALSE; INC(off, sz);
      END;
    END;
    FOR i := 0 TO LAST(ext) DO
      VAR fk := ext[i]; sz := RTFieldSize(fk); pad := (-off) MOD sz;
      BEGIN
        IF pad > 0 THEN
          IF NOT first THEN Wr.PutText(wr, ", ") END;
          Wr.PutText(wr, "[" & Fmt.Int(pad) & " x i8]");
          first := FALSE; INC(off, pad);
        END;
        IF NOT first THEN Wr.PutText(wr, ", ") END;
        Wr.PutText(wr, RTFieldLLType(fk));
        first := FALSE; INC(off, sz);
      END;
    END;
    Wr.PutText(wr, " }\n");
  END EmitRTStructTypeExt;

PROCEDURE EmitRTStructFields(wr: Wr.T;
                              READONLY kinds: ARRAY OF FieldKind;
                              READONLY vals:  ARRAY OF TEXT) =
  BEGIN
    EmitRTStructFieldsExt(wr, kinds, vals, SUBARRAY(kinds, 0, 0), SUBARRAY(vals, 0, 0));
  END EmitRTStructFields;

(* Emit the initializer fields for a base + optional extension RT0 struct global,
   inserting zeroinitializer padding to maintain the natural-alignment layout. *)
PROCEDURE EmitRTStructFieldsExt(wr: Wr.T;
                                 READONLY baseKinds: ARRAY OF FieldKind;
                                 READONLY baseVals:  ARRAY OF TEXT;
                                 READONLY extKinds:  ARRAY OF FieldKind;
                                 READONLY extVals:   ARRAY OF TEXT) =
  VAR off := 0; first := TRUE;
  BEGIN
    FOR i := 0 TO LAST(baseKinds) DO
      VAR fk := baseKinds[i]; val := baseVals[i];
          sz := RTFieldSize(fk); pad := (-off) MOD sz;
      BEGIN
        IF pad > 0 THEN
          IF NOT first THEN Wr.PutText(wr, ",\n") END;
          Wr.PutText(wr, "  [" & Fmt.Int(pad) & " x i8] zeroinitializer");
          first := FALSE; INC(off, pad);
        END;
        IF NOT first THEN Wr.PutText(wr, ",\n") END;
        Wr.PutText(wr, "  " & RTFieldLLType(fk) & " " & val);
        first := FALSE; INC(off, sz);
      END;
    END;
    FOR i := 0 TO LAST(extKinds) DO
      VAR fk := extKinds[i]; val := extVals[i];
          sz := RTFieldSize(fk); pad := (-off) MOD sz;
      BEGIN
        IF pad > 0 THEN
          IF NOT first THEN Wr.PutText(wr, ",\n") END;
          Wr.PutText(wr, "  [" & Fmt.Int(pad) & " x i8] zeroinitializer");
          first := FALSE; INC(off, pad);
        END;
        IF NOT first THEN Wr.PutText(wr, ",\n") END;
        Wr.PutText(wr, "  " & RTFieldLLType(fk) & " " & val);
        first := FALSE; INC(off, sz);
      END;
    END;
    Wr.PutText(wr, "\n");
  END EmitRTStructFieldsExt;

PROCEDURE IsMethodProcDefined(m: MSIR.Module;  name: TEXT): BOOLEAN =
  (* Return TRUE if a proc with LLVM symbol equal to 'name' is defined in m. *)
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      IF Text.Equal(LLSymbol(MSIR.ModuleProc(m, i)), name) THEN
        RETURN TRUE;
      END;
    END;
    RETURN FALSE;
  END IsMethodProcDefined;

(* Declare method procedure mname (if any) unless this module defines it
   or declared has it already; declared records it. *)
PROCEDURE DeclareMethod(wr: Wr.T;  m: MSIR.Module;  declared: RefSeq.T;
                        mname: TEXT) =
  BEGIN
    IF mname = NIL OR IsMethodProcDefined(m, mname) THEN RETURN END;
    FOR di := 0 TO declared.size() - 1 DO
      IF Text.Equal(NARROW(declared.get(di), TEXT), mname) THEN RETURN END;
    END;
    Wr.PutText(wr, "declare void @" & mname & "()\n");
    declared.addhi(mname);
  END DeclareMethod;

PROCEDURE EmitTypeCells(wr: Wr.T;  m: MSIR.Module;  externs: RefSeq.T) =
  (* RT0.TypeKind ordinals: { Unknown=0, Ref=1, Obj=2, Array=3 } *)
  CONST TK_Obj = ORD(M3RT.TypeKind.Obj);  TK_Array = ORD(M3RT.TypeKind.Array);
  VAR n := MSIR.ModuleTypeDescCount(m);
      declaredMethods := NEW(RefSeq.T).init();  (* dedup declare void @m() *)
  BEGIN
    (* Pre-populate declaredMethods with externs already declared by CollectExterns
       so that EmitTypeCells does not re-declare the same symbol with a conflicting
       (void @name()) signature. *)
    IF externs # NIL THEN
      FOR ei := 0 TO externs.size() - 1 DO
        VAR ep: MSIR.Proc := externs.get(ei);  sym: TEXT; BEGIN
          sym := LLSymbol(ep);
          declaredMethods.addhi(sym);
        END;
      END;
    END;
    IF n = 0 THEN RETURN END;

    Wr.PutText(wr, "\n; TypeCell / ObjectTypeCell globals\n");
    EmitRTStructType(wr, "TC_t", TCKinds);
    EmitRTStructTypeExt(wr, "OTC_t", TCKinds, OTCExtKinds);
    EmitRTStructTypeExt(wr, "ATC_t", TCKinds, ATCExtKinds);

    FOR k := 0 TO n - 1 DO
      VAR
        d        := MSIR.ModuleTypeDesc(m, k);
        nm       := MSIR.TypeDescName(d);
        knd      := MSIR.TypeDescKind(d);
        isObj    := knd = TK_Obj;
        isArr    := knd = TK_Array;
        structNm : TEXT;
        nameSym  : TEXT := NIL;
        nextVal  : TEXT;
        tcVals    : ARRAY [0 .. TC_nBase - 1] OF TEXT;
        extVals   : REF ARRAY OF TEXT := NIL;
      BEGIN
        IF k < n - 1
          THEN nextVal := "@" & MSIR.TypeDescName(MSIR.ModuleTypeDesc(m, k+1));
          ELSE nextVal := "null";
        END;

        IF isObj THEN
          structNm := "OTC_t";
          extVals  := NEW(REF ARRAY OF TEXT, OTC_nExt);
        ELSIF isArr THEN
          structNm := "ATC_t";
          extVals  := NEW(REF ARRAY OF TEXT, ATC_nExt);
        ELSE
          structNm := "TC_t";
        END;

        (* TC_name, for every kind (as InitTypecell) *)
        VAR uName := MSIR.TypeDescUserName(d);
        BEGIN
          IF uName # NIL THEN
            nameSym := "@" & nm & ".tc_name";
            Wr.PutText(wr, nameSym & " = private unnamed_addr constant ["
              & Fmt.Int(Text.Length(uName) + 1) & " x i8] c\""
              & uName & "\\00\"\n");
          END;
        END;

        (* OTC extension — emits ancillary globals *)
        IF isObj THEN
          VAR
            (* Byte offset of defaultMethods in RT0.ObjectTypecell (D24). *)
            OTC_defaultMethods_BYTES := M3RT.OTC_defaultMethods DIV Target.Char.size;
            nMethods := MSIR.TypeDescMethodCount(d);
            dmv      : TEXT := "null";
            lpv      : TEXT := "null";  (* linkProc value *)
          BEGIN
            IF MSIR.TypeDescUseLinkProc(d) AND MSIR.TypeDescMethodInitCount(d) > 0 THEN
              (* linkProc mode: store each method (own OR override) at its
                 DECLARING type's method base + method.offset.  defaultMethods
                 stays null so RTLinker allocates the vtable and copies the
                 parent's methods first; this linkProc then overlays our
                 overrides/own methods at the correct absolute slots.
                 declBase is a compile-time constant when known, else loaded
                 at runtime from the declaring type's typecell
                 OTC_methodOffset (via its TypeLink @tl_obj_<declUID>). *)
              VAR
                lpName  := nm & ".linkproc";
                nInit   := MSIR.TypeDescMethodInitCount(d);
                moBytes := M3RT.OTC_methodOffset DIV Target.Char.size;
              BEGIN
                lpv := "@" & lpName;
                (* Pass 1: declare the method procs not defined in this module. *)
                FOR j := 0 TO nInit - 1 DO
                  DeclareMethod(wr, m, declaredMethods, MSIR.TypeDescMethodInitProc(d, j));
                END;
                (* Pass 2: the linkProc body. *)
                Wr.PutText(wr, "define internal void @" & lpName
                               & "(ptr %tp) personality ptr @__gxx_personality_v0 {\n");
                Wr.PutText(wr, "entry:\n");
                Wr.PutText(wr, "  %dm.ptr = getelementptr inbounds i8, ptr %tp, i64 "
                               & Fmt.Int(OTC_defaultMethods_BYTES) & "\n");
                Wr.PutText(wr, "  %dm = load ptr, ptr %dm.ptr\n");
                FOR j := 0 TO nInit - 1 DO
                  VAR
                    mname := MSIR.TypeDescMethodInitProc(d, j);
                    off   := MSIR.TypeDescMethodInitOff(d, j);
                    sj    := Fmt.Int(j);
                  BEGIN
                    IF MSIR.TypeDescMethodInitBaseKnown(d, j) THEN
                      (* absolute byte offset is a compile-time constant *)
                      VAR ab := MSIR.TypeDescMethodInitBase(d, j) + off;
                      BEGIN
                        Wr.PutText(wr, "  %slot." & sj
                                       & " = getelementptr inbounds i8, ptr %dm, i64 "
                                       & Fmt.Int(ab) & "\n");
                      END;
                    ELSE
                      (* runtime: absolute = declaring cell's OTC_methodOffset + off *)
                      VAR du := Fmt.Int(MSIR.TypeDescMethodInitDeclUID(d, j));
                      BEGIN
                        Wr.PutText(wr, "  %dtc." & sj & " = load ptr, ptr @tl_obj_"
                                       & du & "\n");
                        Wr.PutText(wr, "  %dmo.ptr." & sj
                                       & " = getelementptr inbounds i8, ptr %dtc."
                                       & sj & ", i64 " & Fmt.Int(moBytes) & "\n");
                        Wr.PutText(wr, "  %dmo." & sj & " = load i64, ptr %dmo.ptr."
                                       & sj & "\n");
                        Wr.PutText(wr, "  %ab." & sj & " = add i64 %dmo." & sj
                                       & ", " & Fmt.Int(off) & "\n");
                        Wr.PutText(wr, "  %slot." & sj
                                       & " = getelementptr inbounds i8, ptr %dm, i64 %ab."
                                       & sj & "\n");
                      END;
                    END;
                    Wr.PutText(wr, "  store ptr @" & mname & ", ptr %slot."
                                   & sj & "\n");
                  END;
                END;
                Wr.PutText(wr, "  ret void\n}\n");
                (* defaultMethods (dmv) stays null. *)
              END;
            ELSIF nMethods > 0 THEN
              (* Detect whether any slot is NIL (= inherited slot unknown at
                 compile time).  If so, use linkProc mode: RTLinker allocates
                 the vtable, copies parent methods, then calls linkProc to fill
                 in our own slots.  If all slots are non-NIL (full vtable
                 known), use the original defaultMethods mode. *)
              VAR hasNil := FALSE;
              BEGIN
                FOR j := 0 TO nMethods - 1 DO
                  IF MSIR.TypeDescMethod(d, j) = NIL THEN hasNil := TRUE END;
                END;
                IF hasNil THEN
                  (* linkProc mode: emit declarations first (module level), then function. *)
                  VAR lpName := nm & ".linkproc";
                  BEGIN
                    lpv := "@" & lpName;
                    (* Pass 1: emit external declares for own methods (module level) *)
                    FOR j := 0 TO nMethods - 1 DO
                      DeclareMethod(wr, m, declaredMethods, MSIR.TypeDescMethod(d, j));
                    END;
                    (* Pass 2: emit the linkProc function body *)
                    Wr.PutText(wr, "define internal void @" & lpName
                                   & "(ptr %tp) personality ptr @__gxx_personality_v0 {\n");
                    Wr.PutText(wr, "entry:\n");
                    Wr.PutText(wr, "  %dm.ptr = getelementptr inbounds i8, ptr %tp, i64 "
                                   & Fmt.Int(OTC_defaultMethods_BYTES) & "\n");
                    Wr.PutText(wr, "  %dm = load ptr, ptr %dm.ptr\n");
                    FOR j := 0 TO nMethods - 1 DO
                      VAR mname := MSIR.TypeDescMethod(d, j);
                      BEGIN
                        IF mname # NIL THEN
                          Wr.PutText(wr, "  %slot." & Fmt.Int(j)
                                         & " = getelementptr ptr, ptr %dm, i64 "
                                         & Fmt.Int(j) & "\n");
                          Wr.PutText(wr, "  store ptr @" & mname & ", ptr %slot."
                                         & Fmt.Int(j) & "\n");
                        END;
                      END;
                    END;
                    Wr.PutText(wr, "  ret void\n}\n");
                  END;
                  (* defaultMethods stays null; RTLinker allocates and fills via linkProc. *)
                ELSE
                  (* Full vtable known: emit as constant defaultMethods. *)
                  dmv := "@" & nm & ".methods";
                  FOR j := 0 TO nMethods - 1 DO
                    DeclareMethod(wr, m, declaredMethods, MSIR.TypeDescMethod(d, j));
                  END;
                  Wr.PutText(wr, "@" & nm & ".methods = internal constant ["
                    & Fmt.Int(nMethods) & " x ptr] [");
                  FOR j := 0 TO nMethods - 1 DO
                    IF j > 0 THEN Wr.PutText(wr, ", ") END;
                    Wr.PutText(wr, "ptr @" & MSIR.TypeDescMethod(d, j));
                  END;
                  Wr.PutText(wr, "]\n");
                END;
              END;
            END;
            extVals[OTCe_parentID]       := Fmt.Int(MSIR.TypeDescParentUID(d));
            extVals[OTCe_linkProc]       := lpv;
            extVals[OTCe_dataOffset]     := "0";  (* sentinel: RTLinker fills in from parent *)
            extVals[OTCe_methodOffset]   := "0";  (* sentinel: RTLinker fills in from parent *)
            extVals[OTCe_methodSize]     := Fmt.Int(MSIR.TypeDescMethodBytes(d));
            extVals[OTCe_defaultMethods] := dmv;
            extVals[OTCe_parent]         := "null";
          END;
        END;

        (* ATC extension *)
        IF isArr THEN
          extVals[ATCe_nDimensions] := Fmt.Int(MSIR.TypeDescNDimensions(d));
          extVals[ATCe_elementSize] := Fmt.Int(MSIR.TypeDescElementSize(d));
        END;

        (* Typecell base fields *)
        tcVals[TC_typecode]   := "0";
        tcVals[TC_selfID]     := Fmt.Int(MSIR.TypeDescUID(d));
        tcVals[TC_fp]         := FPHex(d);
        tcVals[TC_traced]     := Fmt.Int(ORD(MSIR.TypeDescTraced(d)));
        tcVals[TC_kind]       := Fmt.Int(knd);
        tcVals[TC_link_state] := "0";
        tcVals[TC_dataAlign]  := Fmt.Int(MSIR.TypeDescAlign(d));
        tcVals[TC_dataSize]   := Fmt.Int(MSIR.TypeDescSize(d));
        (* TC_type_map / TC_gc_map / TC_type_desc: the front end supplies the
           exact RTMapOp / RTTipe byte programs (TipeMap / TipeDesc output,
           identical to the C backend's) on the TypeDesc.  Emit them
           verbatim.  A NIL/empty map means the corresponding field is null —
           which the GC reads as "pure" for non-OBJECT kinds (bitwise copy,
           no fixup).  Guessing the maps here from element sizes is NOT safe:
           an 8-byte element may be a pointer (REF ARRAY OF REFANY) or an
           integer (REF ARRAY OF INTEGER, p197 — the GC chased pickle ids as
           heap pointers). *)
        tcVals[TC_type_map]  := EmitMapBytes(wr, nm & "_type_map",
                                             MSIR.TypeDescTypeMap(d));
        tcVals[TC_gc_map]    := EmitMapBytes(wr, nm & "_gc_map",
                                             MSIR.TypeDescGcMap(d));
        tcVals[TC_type_desc] := EmitMapBytes(wr, nm & "_type_desc",
                                             MSIR.TypeDescPickleDesc(d));
        (* Set TC_initProc to the type's field-default init procedure if one
           was registered: OBJECT types (ObjectType.GenInitProc) and REF
           record/array types (RefType.GenInitProc).  The proc is defined
           (internal) in this same module, so no declare is needed. *)
        VAR ipName := MSIR.TypeDescInitProcName(d);
        BEGIN
          IF ipName # NIL THEN
            tcVals[TC_initProc] := "@" & ipName;
          ELSE
            tcVals[TC_initProc] := "null";
          END;
        END;
        tcVals[TC_brand_ptr]  := EmitBrand(wr, nm & "_brand", d);
        IF nameSym # NIL
          THEN tcVals[TC_name] := nameSym;
          ELSE tcVals[TC_name] := "null";
        END;
        tcVals[TC_next] := nextVal;

        Wr.PutText(wr, "@" & nm & " = internal global %" & structNm & " {\n");
        IF isObj THEN
          EmitRTStructFieldsExt(wr, TCKinds, tcVals, OTCExtKinds, extVals^);
        ELSIF isArr THEN
          EmitRTStructFieldsExt(wr, TCKinds, tcVals, ATCExtKinds, extVals^);
        ELSE
          EmitRTStructFields(wr, TCKinds, tcVals);
        END;
        Wr.PutText(wr, "}\n");
      END;
    END;
  END EmitTypeCells;

(*----------------------------------------------- TypeLink / cell_ptrs emission *)

(* Emit TypeLink globals (MI_type_cell_ptrs chain) and MSIR_InitTypeLinks.
   Chain: TypeLink[0].defn = null (terminus), TypeLink[k].defn = &TypeLink[k-1].
   MI_type_cell_ptrs points to TypeLink[n-1] (head).
   MSIR_InitTypeLinks is a harness helper: for each TypeLink that has a matching
   TypeDesc (same uid and kind prefix), stores the TypeCell address into defn. *)
(* The name of the TypeCell in m that type link tl names, or NIL: a
   TypeLink prefix matches a TypeDesc kind prefix (tl_ref_ -> tc_ref_,
   tl_arr_ -> tc_arr_, tl_obj_ -> tc_obj_). *)
PROCEDURE LinkCell(m: MSIR.Module;  tl: MSIR.TypeLink): TEXT =
  VAR nm := MSIR.TypeLinkName(tl);  uid := MSIR.TypeLinkUID(tl);
  BEGIN
    FOR j := 0 TO MSIR.ModuleTypeDescCount(m) - 1 DO
      VAR d := MSIR.ModuleTypeDesc(m, j);  dn := MSIR.TypeDescName(d);
      BEGIN
        IF MSIR.TypeDescUID(d) = uid
           AND Text.Length(nm) >= 6 AND Text.Length(dn) >= 6 THEN
          VAR prefix := Text.Sub(nm, 0, 6);  dnpfx := Text.Sub(dn, 0, 6);
          BEGIN
            IF (Text.Equal(prefix, "tl_ref") AND Text.Equal(dnpfx, "tc_ref"))
            OR (Text.Equal(prefix, "tl_arr") AND Text.Equal(dnpfx, "tc_arr"))
            OR (Text.Equal(prefix, "tl_obj") AND Text.Equal(dnpfx, "tc_obj")) THEN
              RETURN dn;
            END;
          END;
        END;
      END;
    END;
    RETURN NIL;
  END LinkCell;

PROCEDURE EmitTypeLinks(wr: Wr.T;  m: MSIR.Module;  forRuntime: BOOLEAN) =
  (* Interface units do not emit MSIR_InitTypeLinks — the implementation unit
     owns the TypeDesc registration for shared types.  Each implementation unit
     emits @MSIR_InitTypeLinks_<Mod>_M3 and registers it via @llvm.global_ctors
     so the linker merges all modules' initializers without symbol conflicts. *)
  VAR
    nLinks   := MSIR.ModuleTypeLinkCount(m);
    nDescs   := MSIR.ModuleTypeDescCount(m);
    isIface  := MSIR.ModuleIsInterface(m);
    initName := "MSIR_InitTypeLinks_" & MSIR.ModuleName(m) & "_M3";
  BEGIN
    IF forRuntime THEN
      (* In runtime mode (MSIRObj), the CM3 runtime handles TypeLink traversal and
         TypeCell registration.  Just emit the TypeLink globals; no ctors needed.
         Emit these for interface units too: an interface that declares an object
         type emits its TypeCell (@tc_obj) and its module-info references the
         paired TypeLink (@tl_obj) in type_cell_ptrs, and a field-default INIT
         proc loads @tl_obj to reach the runtime dataOffset.  Skipping typelinks
         for interfaces (the old `IF isIface THEN RETURN` at the top) left
         @tl_obj_<uid> undefined at llc time (RdClass/WrClass in libm3).  The
         interface/impl carry the SAME typelinks as `internal` globals — no link
         conflict.  Only the standalone-mode init ctor is interface-specific. *)
      IF nLinks > 0 THEN
        Wr.PutText(wr, "\n; TypeLink globals (MI_type_cell_ptrs chain)\n");
        EmitRTStructType(wr, "TypeLink_t", TLKinds);
        FOR k := 0 TO nLinks - 1 DO
          VAR
            tl      := MSIR.ModuleTypeLink(m, k);
            nm      := MSIR.TypeLinkName(tl);
            uid     := MSIR.TypeLinkUID(tl);
            prevVal : TEXT;
            tlVals  : ARRAY [0 .. TL_nFields - 1] OF TEXT;
          BEGIN
            IF k = 0
              THEN prevVal := "null";
              ELSE prevVal := "@" & MSIR.TypeLinkName(MSIR.ModuleTypeLink(m, k-1));
            END;
            tlVals[TL_defn]     := prevVal;
            tlVals[TL_typecode] := Fmt.Int(uid);
            Wr.PutText(wr, "@" & nm & " = internal global %TypeLink_t {\n");
            EmitRTStructFields(wr, TLKinds, tlVals);
            Wr.PutText(wr, "}\n");
          END;
        END;
      END;
      RETURN;
    END;

    (* Standalone harness mode: emit TypeLinks + MSIR_InitTypeLinks ctor.
       Interface units carry no init ctor (the implementation unit owns
       TypeDesc registration), so skip the standalone path for them. *)
    IF isIface THEN RETURN END;

    IF nLinks = 0 THEN
      (* No-op init — registered via ctors so link-time symbol is unique. *)
      Wr.PutText(wr, "\ndefine void @" & initName & "() {\n");
      Wr.PutText(wr, "entry:\n");
      Wr.PutText(wr, "  ret void\n");
      Wr.PutText(wr, "}\n");
      Wr.PutText(wr, "@llvm.global_ctors = appending global"
                     & " [1 x { i32, ptr, ptr }] ["
                     & " { i32, ptr, ptr } { i32 65535, ptr @" & initName & ", ptr null }"
                     & " ]\n");
      RETURN;
    END;

    Wr.PutText(wr, "\n; TypeLink globals (MI_type_cell_ptrs chain)\n");
    EmitRTStructType(wr, "TypeLink_t", TLKinds);

    (* Emit each TypeLink global.
       TypeLink[0].defn = null (chain terminus).
       TypeLink[k].defn = ptr @TypeLink[k-1] for k >= 1. *)
    FOR k := 0 TO nLinks - 1 DO
      VAR
        tl      := MSIR.ModuleTypeLink(m, k);
        nm      := MSIR.TypeLinkName(tl);
        uid     := MSIR.TypeLinkUID(tl);
        prevVal : TEXT;
        tlVals  : ARRAY [0 .. TL_nFields - 1] OF TEXT;
      BEGIN
        IF k = 0
          THEN prevVal := "null";
          ELSE prevVal := "@" & MSIR.TypeLinkName(MSIR.ModuleTypeLink(m, k-1));
        END;
        tlVals[TL_defn]     := prevVal;
        tlVals[TL_typecode] := Fmt.Int(uid);
        Wr.PutText(wr, "@" & nm & " = internal global %TypeLink_t {\n");
        EmitRTStructFields(wr, TLKinds, tlVals);
        Wr.PutText(wr, "}\n");
      END;
    END;

    (* A link to a type whose TypeCell is another unit's (REF INTEGER's is
       RTHooks') has no cell here, and no runtime to find it: give it a
       zeroed stand-in cell with a typecode of its own, so that NEW, TYPECODE
       and the inline ISTYPE and NARROW checks agree (a harness allocator
       treats a data size of 0 as a word). *)
    FOR k := 0 TO nLinks - 1 DO
      VAR tl := MSIR.ModuleTypeLink(m, k);
      BEGIN
        IF LinkCell(m, tl) = NIL THEN
          Wr.PutText(wr, "@" & MSIR.TypeLinkName(tl)
                         & ".cell = internal global [32 x i64] zeroinitializer\n");
        END;
      END;
    END;

    (* Emit per-module init: assign typecodes + store TypeCell addresses into defn.
       Each module emits a uniquely named function registered via @llvm.global_ctors. *)
    Wr.PutText(wr, "\ndefine void @" & initName & "() {\n");
    Wr.PutText(wr, "entry:\n");
    (* Assign sequential typecodes to all TypeDescs (harness-only fallback). *)
    VAR ip := "i" & Fmt.Int(Target.Integer.size);
    BEGIN
      FOR j := 0 TO nDescs - 1 DO
        VAR d := MSIR.ModuleTypeDesc(m, j);
        BEGIN
          Wr.PutText(wr, "  store " & ip & " " & Fmt.Int(j + 1)
                         & ", ptr @" & MSIR.TypeDescName(d) & "\n");
        END;
      END;
      FOR k := 0 TO nLinks - 1 DO
        VAR
          tl   := MSIR.ModuleTypeLink(m, k);
          nm   := MSIR.TypeLinkName(tl);
          tcNm := LinkCell(m, tl);
        BEGIN
          IF tcNm = NIL THEN
            tcNm := nm & ".cell";
            Wr.PutText(wr, "  store " & ip & " " & Fmt.Int(nDescs + k + 1)
                           & ", ptr @" & tcNm & "\n");
          END;
          Wr.PutText(wr, "  store ptr @" & tcNm & ", ptr @" & nm & "\n");
        END;
      END;
    END;
    Wr.PutText(wr, "  ret void\n");
    Wr.PutText(wr, "}\n");
    Wr.PutText(wr, "@llvm.global_ctors = appending global"
                   & " [1 x { i32, ptr, ptr }] ["
                   & " { i32, ptr, ptr } { i32 65535, ptr @" & initName & ", ptr null }"
                   & " ]\n");
  END EmitTypeLinks;

(*------------------------------------- full_rev and partial_rev emission *)

(* Emit the null-terminated RT0.Revelation array for the module's full REVEAL
   records (partial = FALSE) or its partial ones (partial = TRUE).  Returns
   the global name, or NIL if there are none of that kind.
   RTLinker.DeclareModuleTypes traverses m.full_rev calling NoteFullRevelation
   for each entry to map the opaque TypeLink UID to the revealed TypeCell
   slot; RTLinker.VerifyModuleTypes checks each m.partial_rev entry.
   typeDone: whether %RT0_RV_t has been defined. *)
PROCEDURE EmitRevelations(wr: Wr.T;  m: MSIR.Module;  modName, ip_t: TEXT;
                          partial: BOOLEAN;  VAR typeDone: BOOLEAN): TEXT =
  VAR nRev := 0;
      nm   : TEXT;
  BEGIN
    FOR i := 0 TO MSIR.ModuleRevelationCount(m) - 1 DO
      IF MSIR.RevelationIsPartial(MSIR.ModuleRevelation(m, i)) = partial THEN
        INC(nRev);
      END;
    END;
    IF nRev = 0 THEN RETURN NIL END;
    IF partial THEN
      nm := modName & "_M3_part_rev";
      Wr.PutText(wr, "\n; partial_rev — REVEAL T <: U records for RTLinker.VerifyModuleTypes\n");
    ELSE
      nm := modName & "_M3_full_rev";
      Wr.PutText(wr, "\n; full_rev — REVEAL records for RTLinker.NoteFullRevelation\n");
    END;
    (* RT0.Revelation = RECORD lhs_id, rhs_id: INTEGER END — terminated by { 0, 0 } *)
    IF NOT typeDone THEN
      Wr.PutText(wr, "%RT0_RV_t = type { " & ip_t & ", " & ip_t & " }\n");
      typeDone := TRUE;
    END;
    Wr.PutText(wr, "@" & nm & " = internal global ["
                       & Fmt.Int(nRev + 1) & " x %RT0_RV_t] [\n");
    FOR i := 0 TO MSIR.ModuleRevelationCount(m) - 1 DO
      VAR r := MSIR.ModuleRevelation(m, i);
      BEGIN
        IF MSIR.RevelationIsPartial(r) = partial THEN
          Wr.PutText(wr, "  %RT0_RV_t { " & ip_t & " " & Fmt.Int(MSIR.RevelationLhsUID(r))
                         & ", " & ip_t & " " & Fmt.Int(MSIR.RevelationRhsUID(r)) & " },\n");
        END;
      END;
    END;
    Wr.PutText(wr, "  %RT0_RV_t { " & ip_t & " 0, " & ip_t & " 0 }\n]\n");
    RETURN nm;
  END EmitRevelations;

(*----------------------------------------------- gc_map emission *)

TYPE GcMapBytes = REF ARRAY OF INTEGER;

PROCEDURE GcMapAddByte(VAR bytes: GcMapBytes; VAR n: INTEGER; b: INTEGER) =
  BEGIN
    IF n >= NUMBER(bytes^) THEN
      VAR nb := NEW(GcMapBytes, 2 * NUMBER(bytes^));
      BEGIN SUBARRAY(nb^, 0, NUMBER(bytes^)) := bytes^; bytes := nb END;
    END;
    bytes[n] := b;  INC(n);
  END GcMapAddByte;

PROCEDURE GcMapSkipTo(VAR bytes: GcMapBytes; VAR n, cursor: INTEGER;
                       target: INTEGER) =
  VAR delta := target - cursor;
  BEGIN
    WHILE delta > 0 DO
      IF delta <= 255 THEN
        GcMapAddByte(bytes, n, 42);  GcMapAddByte(bytes, n, delta);
        INC(cursor, delta);  delta := 0;
      ELSE
        GcMapAddByte(bytes, n, 43);
        GcMapAddByte(bytes, n, Word.And(delta, 16_ff));
        GcMapAddByte(bytes, n, Word.And(Word.RightShift(delta, 8), 16_ff));
        INC(cursor, delta);  delta := 0;
      END;
    END;
  END GcMapSkipTo;

(* Emit a TipeMap byte-array global for module global scanning.
   Returns TRUE if any traced globals exist (and the global was emitted). *)
PROCEDURE EmitGcMapGlobal(wr: Wr.T;  m: MSIR.Module;
                           modName: TEXT;  miBytes: INTEGER): BOOLEAN =
  VAR bytes: GcMapBytes := NEW(GcMapBytes, 64);  n := 0;  cursor := 0;
      nGlob := MSIR.ModuleGlobalCount(m);  hasTraced := FALSE;
      fb := MSIR.ModuleGcMap(m);
  BEGIN
    (* Front-end-provided map: authoritative full Type.GenMap descent over the
       module's traced globals — covers aggregates (ARRAY OF TEXT marked one
       Ref per element, not one per global) and indirect standalone globals
       (PushPtr at the t.offset slot, walk the backing storage, Return).  The
       legacy scan below misses both (Text.fromCharCache was never traced or
       updated → stale single-char TEXTs after a moving collection). *)
    IF fb # NIL THEN
      RETURN NOT Text.Equal(
                 EmitMapBytes(wr, modName & "_M3_gc_map", fb), "null");
    END;
    FOR i := 0 TO nGlob - 1 DO
      VAR g := MSIR.ModuleGlobal(m, i);
      BEGIN
        IF MSIR.GlobalByteOffset(g) >= 0 AND NOT MSIR.GlobalIsExternal(g)
           AND MSIR.GlobalIsTraced(g) THEN
          hasTraced := TRUE;
        END;
      END;
    END;
    IF NOT hasTraced THEN RETURN FALSE END;

    (* Skip past standard ModuleInfo fields. *)
    GcMapSkipTo(bytes, n, cursor, miBytes);

    (* Visit each traced struct-embedded global in allocation order. *)
    FOR i := 0 TO nGlob - 1 DO
      VAR g   := MSIR.ModuleGlobal(m, i);
          off := MSIR.GlobalByteOffset(g);
      BEGIN
        IF off >= 0 AND NOT MSIR.GlobalIsExternal(g) AND MSIR.GlobalIsTraced(g) THEN
          GcMapSkipTo(bytes, n, cursor, off);
          GcMapAddByte(bytes, n, 4);   (* Op.Ref: visit, advance cursor by address size *)
          INC(cursor, Target.Address.bytes);
        END;
      END;
    END;
    GcMapAddByte(bytes, n, 0);  (* Op.Stop *)

    Wr.PutText(wr, "@" & modName & "_M3_gc_map = internal constant ["
                   & Fmt.Int(n) & " x i8] c\"");
    FOR i := 0 TO n - 1 DO
      Wr.PutText(wr, "\\");
      Wr.PutText(wr, Fmt.Pad(Fmt.Unsigned(bytes[i], 16), 2, '0'));
    END;
    Wr.PutText(wr, "\"\n");
    RETURN TRUE;
  END EmitGcMapGlobal;

(*----------------------------------------------- module binder emission *)

(* RT0.ModuleInfo field indices (0-based, in declaration order). *)
CONST
  MI_file           = 0;
  MI_type_cells     = 1;
  MI_type_cell_ptrs = 2;
  MI_full_rev       = 3;
  MI_part_rev       = 4;
  MI_proc_info      = 5;
  MI_try_scopes     = 6;
  MI_var_map        = 7;
  MI_gc_map         = 8;
  MI_imports        = 9;
  MI_link_state     = 10;
  MI_binder         = 11;
  MI_gc_flags       = 12;

(* TRUE at each field index where the type is INTEGER (not ptr). *)
CONST MIIsInt = ARRAY [0..MSIR.MI_nFields-1] OF BOOLEAN {
  FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
  TRUE,   (* MI_link_state *)
  FALSE,
  TRUE    (* MI_gc_flags *)
};

(* Emit the RTLinker binder @<Mod>_M3 and RT0.ModuleInfo struct @<Mod>_M3_info.

   Binder convention (RT0.Binder):
     mode=0 : return MI pointer (AddUnit path — do NOT run body)
     mode≠0 : run module body then return MI pointer (RunMainBody path) *)
PROCEDURE NameInExterns(externs: RefSeq.T;  name: TEXT): BOOLEAN =
  BEGIN
    FOR i := 0 TO externs.size() - 1 DO
      VAR p: MSIR.Proc := NARROW(externs.get(i), MSIR.Proc);
          pn := MSIR.ProcName(p);
      BEGIN
        IF pn # NIL AND Text.Equal(pn, name) THEN RETURN TRUE END;
      END;
    END;
    RETURN FALSE;
  END NameInExterns;

PROCEDURE EmitModuleBinder(wr: Wr.T;  m: MSIR.Module;  externs: RefSeq.T) =
  VAR
    modName    := MSIR.ModuleName(m);
    binderName := modName & "_M3";
    infoName   := "@" & MSIR.ModuleInfoName(m);  (* _I3_info iface / _M3_info mod *)
    bodyName   := "@" & modName & "__" & modName & "_M3";
    bodyExists := FALSE;
    ap         := Target.Address.bytes;   (* bytes per field slot *)
    miBytes    := MSIR.MI_nFields * ap;   (* RT0.ModuleInfo total size in bytes *)
    nFields    := MSIR.MI_nFields;
    nImports   := MSIR.ModuleImportBinderCount(m);
    fieldName  : TEXT;
    fieldType  : TEXT;
    fieldVal   : TEXT;
    gcMapName   : TEXT := NIL;  (* NIL if no traced module globals *)
    procInfoName: TEXT := NIL;  (* NIL if the module defines no procs *)
    fullRevName : TEXT := NIL;  (* NIL if no full REVEAL records *)
    partRevName : TEXT := NIL;  (* NIL if no partial REVEAL records *)
    rvTypeDone  := FALSE;
    ip_t       := "i" & Fmt.Int(Target.Integer.size);   (* INTEGER type string *)
    ap_t       := "i" & Fmt.Int(Target.Address.size);   (* ADDRESS type string *)
  VAR isInterface  := MSIR.ModuleIsInterface(m);
      i3InImports  := FALSE;   (* TRUE if modName_I3 appears in import binders *)
  BEGIN
    IF isInterface THEN
      binderName := modName & "_I3";
      bodyName   := "@" & modName & "__" & modName & "_I3";
      (* An interface with VAR initializers (e.g. INTERFACE Remote with
         VAR VarVal := Arr{...}) compiles an init body proc named <Mod>_I3
         (LLVM symbol <Mod>__<Mod>_I3).  The binder must run it on mode # 0,
         exactly as the _M3 binder runs <Mod>__<Mod>_M3 — otherwise the
         interface globals stay zero-initialized and importers read 0. *)
      FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
        IF Text.Equal(MSIR.ProcName(MSIR.ModuleProc(m, i)), modName & "_I3") THEN
          bodyExists := TRUE;
        END;
      END;
    ELSE
      (* Check whether the implementation body proc was compiled (not abandoned). *)
      FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
        IF Text.Equal(MSIR.ProcName(MSIR.ModuleProc(m, i)), modName & "_M3") THEN
          bodyExists := TRUE;
        END;
      END;
      (* Check whether a separate interface unit (_I3) is listed in the imports.
         If so, that unit defines @<Mod>_I3; we only declare it here.
         If not (standalone implementation), we must define it ourselves. *)
      FOR k := 0 TO nImports - 1 DO
        IF Text.Equal(MSIR.ModuleImportBinder(m, k), modName & "_I3") THEN
          i3InImports := TRUE;
        END;
      END;
    END;

    (* Emit RT0.ImportInfo chain — one record per imported module binder.
       Each ImportInfo = { ptr import_ptr, ptr binder_fn, ptr next_ptr }.
       We define @<Mod>_I3 (the interface binder) first so it can be
       referenced without a preceding declare (which would conflict).
       All other binders are external and need explicit declare statements. *)
    (* Emit @<Mod>_I3, the module's own interface binder.  Emitted regardless of
       nImports so that an interface with no imports still provides its binder
       (a nImports=0 interface previously emitted nothing, which is what forced
       the weak-fallback workaround below and left importers with an undefined
       _I3 — commit d265a0cbd9).
       - Interface unit: STRONG definition (runs the init body on mode#0).
       - Non-interface unit that imports a separate interface (i3InImports): the
         separate interface unit owns @<Mod>_I3 (and, crucially, the interface's
         object typecells tc_obj, which live ONLY in that unit).  DECLARE _I3
         external here so the archive linker is FORCED to pull the interface
         unit.  A weak definition here would satisfy the reference, leave the
         interface unit (and its typecells) unlinked, and RTLinker's
         ResolveTypeLinks would then fail with MissingType at startup for any
         type declared in that interface (e.g. RTTipe.Subrange) — even though
         the module's own import chain names _I3, the weak binder returns THIS
         module's info, not the interface unit's typecell-bearing info.
       - Standalone non-interface unit (no separate interface): WEAK definition
         as a fallback binder. *)
    IF isInterface THEN
      Wr.PutText(wr, "\ndefine ptr @" & modName & "_I3(" & ip_t
                     & " %mode) personality ptr @__gxx_personality_v0 {\n");
      (* For an interface with an init body, run it on mode # 0 (mirrors the
         _M3 binder), so VAR initializers in the interface execute. *)
      IF bodyExists THEN
        Wr.PutText(wr, "entry:\n");
        Wr.PutText(wr, "  %do_body = icmp ne " & ip_t & " %mode, 0\n");
        Wr.PutText(wr, "  br i1 %do_body, label %run, label %done\n");
        Wr.PutText(wr, "run:\n");
        Wr.PutText(wr, "  call void " & bodyName & "()\n");
        Wr.PutText(wr, "  br label %done\n");
        Wr.PutText(wr, "done:\n");
      ELSE
        Wr.PutText(wr, "entry:\n");
      END;
      Wr.PutText(wr, "  ret ptr " & infoName & "\n");
      Wr.PutText(wr, "}\n");
    ELSIF i3InImports THEN
      (* Force the separate interface unit to be pulled from the archive by
         leaving _I3 an undefined external reference.  Skip if CollectExterns
         already emitted the declare (LLVM 22+ rejects duplicate declares). *)
      IF NOT NameInExterns(externs, modName & "_I3") THEN
        Wr.PutText(wr, "\ndeclare ptr @" & modName & "_I3(" & ip_t & ")\n");
      END;
    ELSE
      Wr.PutText(wr, "\ndefine weak ptr @" & modName & "_I3(" & ip_t & " %mode) {\n");
      Wr.PutText(wr, "entry:\n");
      Wr.PutText(wr, "  ret ptr " & infoName & "\n");
      Wr.PutText(wr, "}\n");
    END;

    IF nImports > 0 THEN
      Wr.PutText(wr, "\n; RT0.ImportInfo chain for " & modName & "\n");
      (* Declare external binders (skip modName_I3 and any already declared by
         CollectExterns — LLVM 22+ rejects duplicate declare statements). *)
      FOR k := 0 TO nImports - 1 DO
        VAR b := MSIR.ModuleImportBinder(m, k);
        BEGIN
          IF NOT Text.Equal(b, modName & "_I3") AND NOT NameInExterns(externs, b) THEN
            Wr.PutText(wr, "declare ptr @" & b & "(" & ip_t & ")\n");
          END;
        END;
      END;
      (* Emit ImportInfo records. *)
      FOR k := 0 TO nImports - 1 DO
        VAR
          b    := MSIR.ModuleImportBinder(m, k);
          name := modName & "_M3_imp." & Fmt.Int(k);
          next : TEXT;
        BEGIN
          IF k < nImports - 1
            THEN next := "@" & modName & "_M3_imp." & Fmt.Int(k + 1);
            ELSE next := "null";
          END;
          Wr.PutText(wr, "@" & name
                         & " = internal global { ptr, ptr, ptr } { ptr null, ptr @"
                         & b & ", ptr " & next & " }\n");
        END;
      END;
    END;

    (* Emit gc_map if there are any struct-embedded traced module globals. *)
    IF EmitGcMapGlobal(wr, m, modName, miBytes) THEN
      gcMapName := modName & "_M3_gc_map";
    END;

    (* Emit the full_rev and partial_rev arrays for REVEAL records
       (RTLinker.NoteFullRevelation, RTLinker.VerifyModuleTypes). *)
    fullRevName := EmitRevelations(wr, m, modName, ip_t, FALSE, rvTypeDone);
    partRevName := EmitRevelations(wr, m, modName, ip_t, TRUE, rvTypeDone);

    (* Emit named type — field types from MIIsInt array. *)
    Wr.PutText(wr, "\n");
    Wr.PutText(wr, "; RT0.ModuleInfo for " & modName
                   & " (" & Fmt.Int(nFields) & " fields, "
                   & Fmt.Int(miBytes) & " bytes)\n");
    Wr.PutText(wr, "%RT0_ModuleInfo_t = type { ");
    FOR k := 0 TO nFields - 1 DO
      IF k > 0 THEN Wr.PutText(wr, ", ") END;
      IF MIIsInt[k]
        THEN Wr.PutText(wr, ip_t);
        ELSE Wr.PutText(wr, "ptr");
      END;
    END;
    (* Append the user-global region as one opaque byte blob.  Globals are
       accessed by byte offset (StructFieldRef -> getelementptr i8) and via
       byte-offset aliases, never by struct-field index, so the region need not
       be individually typed — and a blob sized from the front-end's canonical
       offsets reproduces any reserved gap between the MI header and the first
       global (p289: a 40-byte gap meant importers read at +144 while a dense
       layout stored at +104). *)
    VAR embBytes := MSIR.ModuleGlobalStructSize(m) - miBytes;
    BEGIN
      IF embBytes > 0 THEN
        Wr.PutText(wr, ", [" & Fmt.Int(embBytes) & " x i8]");
      END;
    END;
    Wr.PutText(wr, " }\n");

    (* Source-file string for the RT0.ModuleInfo.file field (below).  Emitted as
       an internal string constant that MI_file points at, so RTError can print
       `file "..." line N` for unhandled exceptions / runtime errors. *)
    VAR srcFile := MSIR.ModuleSrcFile(m);
    BEGIN
      (* Fall back to the module name: RT0.ModuleInfo.file must never be NIL —
         RTError prints it, and introspective code (p269 UnsafeUtils) scans it
         without a NIL check. *)
      IF srcFile = NIL OR Text.Equal(srcFile, "") THEN srcFile := modName END;
      Wr.PutText(wr, "@" & modName & "_M3_srcfile = internal constant ["
                     & Fmt.Int(Text.Length(srcFile) + 1)
                     & " x i8] c\"" & srcFile & "\\00\"\n");
    END;

    (* RT0.ProcInfo table ({proc, name} pairs, proc=NIL terminated) for the
       MI_proc_info field.  Runtime services walk m.proc_info to map PCs to
       procedure names (RTProcedure.Init, stack dumps) and introspective code
       derefs it unconditionally (p269 UnsafeUtils.FindConstAreas: SEGV on a
       NIL table).  Every module proc is emitted with its defining symbol. *)
    VAR nMProcs := MSIR.ModuleProcCount(m);
    BEGIN
      IF nMProcs > 0 THEN
        procInfoName := modName & "_M3_procs";
        Wr.PutText(wr, "%RT0_PI_t = type { ptr, ptr }\n");
        FOR i := 0 TO nMProcs - 1 DO
          VAR pn := MSIR.ProcName(MSIR.ModuleProc(m, i));
          BEGIN
            Wr.PutText(wr, "@" & modName & "_M3_pnm_" & Fmt.Int(i)
                           & " = internal constant ["
                           & Fmt.Int(Text.Length(pn) + 1)
                           & " x i8] c\"" & pn & "\\00\"\n");
          END;
        END;
        Wr.PutText(wr, "@" & procInfoName & " = internal constant ["
                       & Fmt.Int(nMProcs + 1) & " x %RT0_PI_t] [");
        FOR i := 0 TO nMProcs - 1 DO
          (* the defining symbol: the module body's name, <Mod>_M3, is
             its binder's symbol *)
          VAR sym := LLSymbol(MSIR.ModuleProc(m, i));
          BEGIN
            Wr.PutText(wr, "%RT0_PI_t { ptr @" & sym
                           & ", ptr @" & modName & "_M3_pnm_" & Fmt.Int(i)
                           & " }, ");
          END;
        END;
        Wr.PutText(wr, "%RT0_PI_t { ptr null, ptr null }]\n");
      END;
    END;

    (* Emit global initializer — one CASE arm per RT0.ModuleInfo field.
       Interface units use internal linkage (mirrors C-mode 'static') to avoid
       duplicate-symbol conflicts with the implementation unit's exported info. *)
    IF isInterface
      THEN Wr.PutText(wr, infoName & " = internal global %RT0_ModuleInfo_t {\n");
      ELSE Wr.PutText(wr, infoName & " = global %RT0_ModuleInfo_t {\n");
    END;
    FOR k := 0 TO nFields - 1 DO
      CASE k OF
      | MI_file           => fieldType := "ptr"; fieldName := "file";
                             fieldVal := "@" & modName & "_M3_srcfile";
      | MI_type_cells     => fieldType := "ptr"; fieldName := "type_cells";
                             IF MSIR.ModuleTypeDescCount(m) > 0
                               THEN fieldVal := "@" & MSIR.TypeDescName(MSIR.ModuleTypeDesc(m, 0));
                               ELSE fieldVal := "null";
                             END;
      | MI_type_cell_ptrs => fieldType := "ptr"; fieldName := "type_cell_ptrs";
                             IF MSIR.ModuleTypeLinkCount(m) > 0
                               THEN fieldVal := "@" & MSIR.TypeLinkName(MSIR.ModuleTypeLink(m, MSIR.ModuleTypeLinkCount(m)-1));
                               ELSE fieldVal := "null";
                             END;
      | MI_full_rev       => fieldType := "ptr"; fieldName := "full_rev";
                             IF fullRevName # NIL
                               THEN fieldVal := "@" & fullRevName;
                               ELSE fieldVal := "null";
                             END;
      | MI_part_rev       => fieldType := "ptr"; fieldName := "part_rev";
                             IF partRevName # NIL
                               THEN fieldVal := "@" & partRevName;
                               ELSE fieldVal := "null";
                             END;
      | MI_proc_info      => fieldType := "ptr"; fieldName := "proc_info";
                             IF procInfoName # NIL
                               THEN fieldVal := "@" & procInfoName;
                               ELSE fieldVal := "null";
                             END;
      | MI_try_scopes     => fieldType := "ptr"; fieldVal := "null";           fieldName := "try_scopes";
      | MI_var_map        => fieldType := "ptr"; fieldName := "var_map";
                             IF gcMapName # NIL
                               THEN fieldVal := "@" & gcMapName;
                               ELSE fieldVal := "null";
                             END;
      | MI_gc_map         => fieldType := "ptr"; fieldName := "gc_map";
                             IF gcMapName # NIL
                               THEN fieldVal := "@" & gcMapName;
                               ELSE fieldVal := "null";
                             END;
      | MI_imports        => fieldType := "ptr"; fieldName := "imports";
                             IF nImports > 0
                               THEN fieldVal := "@" & modName & "_M3_imp.0";
                               ELSE fieldVal := "null";
                             END;
      | MI_link_state     => fieldType := ip_t; fieldVal := "0";               fieldName := "link_state";
      | MI_binder         => fieldType := "ptr"; fieldVal := "@" & binderName; fieldName := "binder";
      | MI_gc_flags       => fieldType := ip_t;
                             (* Which barriers the code carries, as the front
                                end set it (MSIR.SetModuleGcFlags; C: Module.m3):
                                GC_gen (1) the write barriers (gc.store, and
                                gc.dirty on aggregate copies, VAR-arg formation
                                and WITH-alias stores), GC_inc (2) the read
                                barriers (gc.load wherever the front end's
                                Expr.LoadNeedsBarrier says so, D30).
                                AuditReadBarriers (@M3msirrbaudit) checks that
                                every plain gc_ref load from non-local storage
                                carries the front end's no-barrier decision;
                                it reports only the LOOPHOLE'd collector/crash
                                internals that CG also leaves unbarriered
                                (RTCollector.PostHandleWeakRefs,
                                RTException.Crash). *)
                             fieldVal := Fmt.Int(MSIR.ModuleGcFlags(m));        fieldName := "gc_flags";
      ELSE                   fieldType := "ptr"; fieldVal := "null";            fieldName := "?";
      END;
      IF k < nFields - 1
        THEN Wr.PutText(wr, "  " & fieldType & " " & fieldVal & ",");
        ELSE (* Last standard field — comma only if the user-global blob follows. *)
             IF MSIR.ModuleGlobalStructSize(m) - miBytes > 0
               THEN Wr.PutText(wr, "  " & fieldType & " " & fieldVal & ",");
               ELSE Wr.PutText(wr, "  " & fieldType & " " & fieldVal);
             END;
      END;
      Wr.PutText(wr, "  ; " & fieldName & " (+" & Fmt.Int(k * ap) & ")\n");
    END;
    (* Zero-initialize the user-global blob as a single byte region.  Runtime
       module init bodies store the actual values via byte-offset GEPs. *)
    VAR embBytes := MSIR.ModuleGlobalStructSize(m) - miBytes;
    BEGIN
      IF embBytes > 0 THEN
        Wr.PutText(wr, "  [" & Fmt.Int(embBytes) & " x i8] zeroinitializer"
                       & "  ; user globals (" & Fmt.Int(embBytes) & " bytes)\n");
      END;
    END;
    Wr.PutText(wr, "}");
    EmitGlobalDbg(wr, MSIR.ModuleInfoName(m));
    Wr.PutText(wr, "\n");

    (* Emit aliases for struct-embedded globals so C/CG code can find them
       by their mangled names (e.g. @Main__gCounter). *)
    FOR i := 0 TO MSIR.ModuleGlobalCount(m) - 1 DO
      VAR g   := MSIR.ModuleGlobal(m, i);
          off := MSIR.GlobalByteOffset(g);
      BEGIN
        IF off >= 0 AND NOT MSIR.GlobalIsExternal(g) THEN
          VAR lltype: TEXT;  aliaslink := "";
          BEGIN
            IF MSIR.GlobalIsTraced(g)
              THEN lltype := "ptr";
              ELSE lltype := LLTypeStr(MSIR.GlobalType(g));
            END;
            (* An interface variable's alias is emitted by BOTH the interface
               unit and its same-name implementation module (MODULE Z EXPORTS Z),
               each pointing at the canonical t.offset within the (weak, layout-
               identical) @<Mod>_M3_info.  Two strong defs are a link-time
               duplicate.  The front end flags the module unit's copy weak
               (GlobalSetWeak) so the interface's strong def wins; a module-
               PRIVATE global alias is not flagged and stays strong (so external
               references resolve). *)
            IF MSIR.GlobalIsWeak(g) THEN aliaslink := "weak " END;
            Wr.PutText(wr, "@" & MSIR.GlobalName(g)
                           & " = " & aliaslink & "alias " & lltype
                           & ", ptr getelementptr inbounds (i8, ptr "
                           & infoName & ", " & ap_t & " " & Fmt.Int(off) & ")\n");
          END;
        END;
      END;
    END;
    (* NOTE: the @<Mod>_I3 interface binder is emitted unconditionally above
       (interface: strong define; module importing a separate interface: declare
       to force the archive to pull that unit; standalone module: weak define),
       so no per-nImports emission is needed here. *)

    (* Binder function: mode=0 → return MI; mode≠0 → run body + return MI.
       For interface modules, @<Mod>_I3 was already defined in the imports section
       and @<Mod>_M3 is only declared (external — provided by the implementation),
       so we skip defining the binder here to avoid a redefinition error. *)
    IF NOT isInterface THEN
      Wr.PutText(wr, "\ndefine ptr @" & binderName & "(" & ip_t
                     & " %mode) personality ptr @__gxx_personality_v0 {\n");
      IF bodyExists THEN
        Wr.PutText(wr, "entry:\n");
        Wr.PutText(wr, "  %do_body = icmp ne " & ip_t & " %mode, 0\n");
        Wr.PutText(wr, "  br i1 %do_body, label %run, label %done\n");
        Wr.PutText(wr, "run:\n");
        Wr.PutText(wr, "  call void " & bodyName & "()\n");
        Wr.PutText(wr, "  br label %done\n");
        Wr.PutText(wr, "done:\n");
      ELSE
        Wr.PutText(wr, "entry:\n");
      END;
      Wr.PutText(wr, "  ret ptr " & infoName & "\n");
      Wr.PutText(wr, "}\n");
    END;
  END EmitModuleBinder;

(* Emit an early global constructor that applies compile-time-constant record
   initializers to embedded user globals (recorded by Variable.DeclareGlobalMSIR).
   Needed in MSIRObj mode because @Mod_M3_info's user region is a zero blob, and
   globals like RTType's InfoMap tables (uids/types/brands) are read during
   RTLinker startup — before any module body runs.  A @llvm.global_ctors entry
   runs the initializer at image load, before main() → before InitRuntime.  The
   const value carries proper relocations (proc/text-literal pointers), so a
   single typed store per global suffices. *)
PROCEDURE EmitGlobalInitCtor(wr: Wr.T;  m: MSIR.Module) =
  VAR
    n        := MSIR.ModuleGlobalInitCount(m);
    modName  := MSIR.ModuleName(m);
    (* Interface-aware suffix: a MODULE Z EXPORTS Z produces both a Z_I3 and a
       Z_M3 unit; each with const-initialised globals emits its own ctor, so the
       ctor name and the info-struct it writes must be distinct per unit. *)
    unitSfx  := "_M3";
    ctorName : TEXT;
    ap_t     := "i" & Fmt.Int(Target.Address.size);
  BEGIN
    IF MSIR.ModuleIsInterface(m) THEN unitSfx := "_I3" END;
    ctorName := "MSIR_InitGlobals_" & modName & unitSfx;
    IF n = 0 THEN RETURN END;
    Wr.PutText(wr, "\n; const-initialised user globals (early ctor)\n");
    Wr.PutText(wr, "define void @" & ctorName & "() {\nentry:\n");
    FOR i := 0 TO n - 1 DO
      VAR off := MSIR.ModuleGlobalInitOffset(m, i);
          val := MSIR.ModuleGlobalInitValue(m, i);
          addr := "getelementptr inbounds (i8, ptr @"
                    & MSIR.ModuleInfoName(m) & ", " & ap_t & " "
                    & Fmt.Int(off) & ")";
      BEGIN
        IF WideSetReversed(MSIR.ValueType(val)) THEN
          EmitWideSetStore(wr, LLOpValStr(val), MSIR.ValueType(val), addr, "");
        ELSE
          Wr.PutText(wr, "  store ");
          LLTypedVal(wr, val);
          Wr.PutText(wr, ", ptr " & addr);
          LLAlign(wr, MSIR.ValueType(val));
          Wr.PutText(wr, "\n");
        END;
      END;
    END;
    Wr.PutText(wr, "  ret void\n}\n");
    Wr.PutText(wr, "@llvm.global_ctors = appending global"
                   & " [1 x { i32, ptr, ptr }] ["
                   & " { i32, ptr, ptr } { i32 65535, ptr @" & ctorName
                   & ", ptr null }"
                   & " ]\n");
  END EmitGlobalInitCtor;

(*------------------------------------------------------ module emission *)

PROCEDURE ModuleHasEH(m: MSIR.Module): BOOLEAN =
  BEGIN
    (* Always emit EH preamble since every function now gets personality for
       exception propagation. Check for procs to avoid empty modules. *)
    RETURN MSIR.ModuleProcCount(m) > 0;
  END ModuleHasEH;

PROCEDURE ProcHasGcOp(p: MSIR.Proc): BOOLEAN =
  VAR nb := MSIR.ProcBlockCount(p);
  BEGIN
    FOR bi := 0 TO nb - 1 DO
      VAR
        b  := MSIR.ProcBlock(p, bi);
        ni := MSIR.BlockInsnCount(b);
      BEGIN
        FOR ii := 0 TO ni - 1 DO
          VAR i := MSIR.BlockInsn(b, ii);  op := MSIR.InsnOp(i);
          BEGIN
            IF op = MSIR.Op.GcStore OR op = MSIR.Op.GcDirty
               OR op = MSIR.Op.GcLoadBlock THEN
              RETURN TRUE;
            END;
            (* an atomic store into a traced container has one too *)
            IF (op = MSIR.Op.AtomicStore OR op = MSIR.Op.AtomicRMW)
                 AND MSIR.InsnOperandCount(i) = 3
               OR op = MSIR.Op.AtomicCmpXchg AND MSIR.InsnOperandCount(i) = 4 THEN
              RETURN TRUE;
            END;
          END;
        END;
      END;
    END;
    RETURN FALSE;
  END ProcHasGcOp;

PROCEDURE ModuleHasGcOps(m: MSIR.Module): BOOLEAN =
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
      IF ProcHasGcOp(MSIR.ModuleProc(m, i)) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END ModuleHasGcOps;

PROCEDURE EmitOneTCEntry (wr: Wr.T;  ent: TCEntry) =
  (* Helper: emit one TYPECASE type table global.  Isolated so that all
     gc.loads of ent.uids stay in this proc's MSIR scope and do not leak
     pendingContainer into Module, avoiding a dominance violation on the
     subsequent pendingTC := NIL gc.store in Module. *)
  VAR n := NUMBER(ent.uids^);
  BEGIN
    Wr.PutText(wr, ent.name & " = internal global [" & Fmt.Int(n));
    Wr.PutText(wr, " x { ptr, i64 }] [");
    FOR k := 0 TO n - 1 DO
      IF k > 0 THEN Wr.PutText(wr, ", ") END;
      Wr.PutText(wr, "{ ptr, i64 } { ptr null, i64 " & Fmt.Int(ent.uids[k]) & " }");
    END;
    Wr.PutText(wr, "]\n");
  END EmitOneTCEntry;

PROCEDURE Module(wr: Wr.T;  m: MSIR.Module;  forRuntime: BOOLEAN := FALSE) =
  VAR
    externs    := NEW(RefSeq.T).init();
    triple     := MSIR.ModuleTriple(m);
    datalayout := MSIR.ModuleDataLayout(m);
    needsEH    : BOOLEAN;
    needsGC    : BOOLEAN;
  BEGIN
    IF NOT rtLayoutChecked THEN CheckRTLayouts (); rtLayoutChecked := TRUE END;
    cAbi := MSIRCAbi.ForTarget ();
    (* The runtime ops (D31-D36) to ordinary code and runtime calls, then
       EH scopes (D26) to the invoke / landing-pad form emitted below. *)
    (* every runtime procedure the module needs must be bound; checked
       before Expand, which removes the runtime ops Hooks looks for *)
    VAR u := MSIRRuntime.Unbound (m);
    BEGIN
      IF u # NIL THEN
        Process.Crash ("MSIRToLLVM: " & MSIR.ModuleName (m)
                         & ": runtime hook not bound: " & u);
      END;
    END;
    MSIRRuntime.Expand (m);
    MSIROnce.Mark (m);
    MSIREH.LowerModule (m);
    curEmitModule := m;
    cSigN         := 0;
    auxN          := 0;
    tcN           := 0;
    caseN           := 0;
    pendingTC     := NIL;
    pendingBlockMaps := NIL;
    tbaaNodes     := NIL;  tbaaUsed := FALSE;
    needsEH       := ModuleHasEH(m);
    needsGC       := ModuleHasGcOps(m);
    Wr.PutText(wr, "; ModuleID = '" & MSIR.ModuleName(m) & "'\n");
    Wr.PutText(wr, "source_filename = \"" & MSIR.ModuleName(m) & "\"\n");
    IF datalayout # NIL THEN
      Wr.PutText(wr, "target datalayout = \"" & datalayout & "\"\n");
    END;
    IF triple # NIL THEN
      Wr.PutText(wr, "target triple = \"" & triple & "\"\n");
    END;
    Wr.PutText(wr, "\n");

    (* MSIR ABI link guard.  In a real MSIRObj object build (forRuntime), every
       object carries an undefined reference to the versioned marker
       `m3_abi_msir_v2`, which every m3core defines exactly once (see
       runtime/common/RTAbiMSIR.c), and which M3C's objects reference too:
       the two back ends share the convention (MSIR.ParamMode Result and
       Copied).  An object of an older convention (v1 had first-class
       aggregate results) then fails at link time (undefined symbol) rather
       than silently corrupting calls; a future incompatible change bumps
       the version again.
       Gated on forRuntime so parallel @M3m3front-msir .ll emission (whose real
       object is the C backend's, and whose smoke test links a C-built runtime)
       is unaffected.  The reference is a private constant holding the marker's
       address, retained via @llvm.used so it survives as a real relocation. *)
    IF forRuntime THEN
      VAR refName := "_m3_abi_ref." & MSIR.ModuleInfoName(m);
      BEGIN
        Wr.PutText(wr, "@m3_abi_msir_v2 = external global i8\n");
        Wr.PutText(wr, "@" & refName
                       & " = private constant ptr @m3_abi_msir_v2\n");
        Wr.PutText(wr, "@llvm.used = appending global [1 x ptr] [ptr @"
                       & refName & "], section \"llvm.metadata\"\n\n");
      END;
    END;

    (* EH: the _M3Exc typeinfo, emitted once per module that has procs.
       @_ZTI6_M3Exc is defined as linkonce_odr so each MSIR-compiled module
       is self-sufficient, avoiding dependence on the private/unexported copy
       in libm3core.dylib when the program links against the shared library. *)
    IF needsEH THEN
      VAR
        isArm64Darwin := (Target.System_name # NIL) AND
                         Text.Equal(Target.System_name, "ARM64_DARWIN");
        isAmd64Darwin := (Target.System_name # NIL) AND
                         Text.Equal(Target.System_name, "AMD64_DARWIN");
      BEGIN
        Wr.PutText(wr, "@_ZTVN10__cxxabiv117__class_type_infoE = external global [0 x ptr]\n");
        (* Match what clang emits for a class without a key function on each
           target.  On arm64 Darwin, typeinfo is hidden and the name pointer's
           top bit marks it non-unique, so libc++abi matches by name and each
           image's private copy matches.  x86_64 Darwin matches by address,
           so the definitions must be exported weak symbols that dyld
           coalesces with libm3core's; a hidden copy in the executable never
           matches the runtime's throw (the AMD64_DARWIN smoke test). *)
        IF isArm64Darwin THEN
          Wr.PutText(wr, "@_ZTS6_M3Exc = linkonce_odr hidden constant [8 x i8] c\"6_M3Exc\\00\", align 1\n");
          Wr.PutText(wr,
            "@_ZTI6_M3Exc = linkonce_odr hidden constant { ptr, ptr }" &
            " { ptr getelementptr inbounds (ptr, ptr @_ZTVN10__cxxabiv117__class_type_infoE, i64 2)," &
            " ptr inttoptr (i64 add (i64 ptrtoint (ptr @_ZTS6_M3Exc to i64)," &
            " i64 -9223372036854775808) to ptr) }, align 8\n");
        ELSIF isAmd64Darwin THEN
          Wr.PutText(wr, "@_ZTS6_M3Exc = linkonce_odr constant [8 x i8] c\"6_M3Exc\\00\", align 1\n");
          Wr.PutText(wr,
            "@_ZTI6_M3Exc = linkonce_odr constant { ptr, ptr }" &
            " { ptr getelementptr inbounds (ptr, ptr @_ZTVN10__cxxabiv117__class_type_infoE, i64 2)," &
            " ptr @_ZTS6_M3Exc }, align 8\n");
        ELSE
          (* ELF: dso_local, comdat; plain name pointer. *)
          Wr.PutText(wr, "$_ZTI6_M3Exc = comdat any\n");
          Wr.PutText(wr, "$_ZTS6_M3Exc = comdat any\n");
          Wr.PutText(wr, "@_ZTS6_M3Exc = linkonce_odr dso_local constant [8 x i8] c\"6_M3Exc\\00\", comdat, align 1\n");
          Wr.PutText(wr,
            "@_ZTI6_M3Exc = linkonce_odr dso_local constant { ptr, ptr }" &
            " { ptr getelementptr inbounds (ptr, ptr @_ZTVN10__cxxabiv117__class_type_infoE, i64 2)," &
            " ptr @_ZTS6_M3Exc }, comdat, align 8\n");
        END;
      END;
      Wr.PutText(wr, "declare i32 @__gxx_personality_v0(...)\n");
      (* __cxa_get_exception_ptr, __cxa_begin_catch, __cxa_end_catch are all
         declared automatically by CollectExterns (they appear as Call callees
         in catch landingpads). *)
      Wr.PutText(wr, "\n");
    END;

    (* The write barrier's extern — emitted when any proc uses gc.store or
       gc.dirty.  (The read barrier is an ordinary call: MSIRRuntime.)
       LLVM 22+ treats declare+define for the same symbol as an invalid
       redefinition, so skip the declare when the barrier is a module proc
       (e.g. RTCollector.m3 defines CheckStoreTraced itself). *)
    IF needsGC THEN
      VAR barrierStore := MSIR.ModuleRtHook(m, MSIR.RtHook.CheckStoreTraced);
      BEGIN
        IF NeedsDeclare(m, externs, barrierStore) THEN
          Wr.PutText(wr, "declare void @"
                         & LLHookName(barrierStore)
                         & "(ptr)\n");
        END;
        Wr.PutText(wr, "\n");
      END;
    END;

    (* Pre-assign DWARF metadata indices before emitting any global or
       define lines, so that forward !dbg references are correct. *)
    BuildDebugInfo(m);

    (* globals *)
    FOR i := 0 TO MSIR.ModuleGlobalCount(m) - 1 DO
      EmitGlobal(wr, MSIR.ModuleGlobal(m, i), m);
    END;

    (* collect extern callees and TextLiteral vtable method procs *)
    CollectExterns(m, externs);
    FOR i := 0 TO 4 DO
      VAR p := MSIR.ModuleRtHook(m, VAL(ORD(MSIR.RtHook.TextLitInfo) + i, MSIR.RtHook)); BEGIN
        IF p # NIL AND NOT ProcSeen(externs, p) THEN
          externs.addhi(p);
        END;
      END;
    END;
    IF externs.size() > 0 THEN
      Wr.PutText(wr, "\n");
      FOR i := 0 TO externs.size() - 1 DO
        EmitDeclare(wr, NARROW(externs.get(i), MSIR.Proc));
      END;
    END;


    (* Declare the llvm.dbg.declare intrinsic when variable debug info is present. *)
    IF dbgEnabled AND dbgVarN > 0 THEN
      Wr.PutText(wr, "declare void @llvm.dbg.declare(metadata, metadata, metadata)\n\n");
    END;
    (* ... and those of the big clears and copies (BigCopy). *)
    VAR ip := "i" & Fmt.Int(Target.Integer.size); BEGIN
      Wr.PutText(wr, "declare void @llvm.memset.p0." & ip & "(ptr, i8, " & ip & ", i1)\n");
      Wr.PutText(wr, "declare void @llvm.memmove.p0.p0." & ip & "(ptr, ptr, " & ip & ", i1)\n\n");
    END;

    (* internal proc definitions — guard against duplicate symbol names that
       can arise when a hook proc (e.g. RTHooks__CheckLoadTracedRef) is both
       compiled as a module proc and bound as the module's runtime hook,
       landing two entries with the same LLSymbol in the proc list. *)
    VAR emittedNames := NEW(RefSeq.T).init();
    BEGIN
      FOR i := 0 TO MSIR.ModuleProcCount(m) - 1 DO
        VAR p := MSIR.ModuleProc(m, i);
            sym := LLSymbol(p);
            dup := FALSE;
        BEGIN
          IF sym # NIL THEN
            FOR j := 0 TO emittedNames.size() - 1 DO
              VAR s: TEXT := emittedNames.get(j); BEGIN
                IF Text.Equal(s, sym) THEN dup := TRUE; EXIT END;
              END;
            END;
          END;
          IF NOT dup THEN
            IF sym # NIL THEN emittedNames.addhi(sym) END;
            EmitProc(wr, p);
          END;
        END;
      END;
    END;

    (* TextLiteral globals *)
    EmitTextLiterals(wr, m);

    (* CONST array globals *)
    EmitConstArrays(wr, m);

    (* TypeCell / ObjectTypeCell globals for type_cells *)
    EmitTypeCells(wr, m, externs);

    (* TypeLink globals for type_cell_ptrs chain, plus MSIR_InitTypeLinks *)
    EmitTypeLinks(wr, m, forRuntime);

    (* Exception descriptors: RT0.ExceptionDesc = { INTEGER uid, ptr name,
       INTEGER implicit }; layout checked against M3RT.ED_* (D24).  implicit
       is ORD of the exception's <*IMPLICIT*>: under ex_frame it lets the
       exception through a RAISES frame that does not list it.
       The `name` field must point at the qualified name string ("Module.Exc")
       so RTException.Crash can print it (a null name there prints blank and
       then SEGVs in M3toC.StoT). *)
    FOR i := 0 TO MSIR.ModuleExcDescCount(m) - 1 DO
      VAR d       := MSIR.ModuleExcDesc(m, i);
          disp    := MSIR.ExcDescDisplay(d);
          nameRef := "ptr null";
      BEGIN
        IF disp # NIL AND NOT Text.Equal(disp, "") THEN
          VAR strSym := "@" & MSIR.ExcDescName(d) & "_name";
          BEGIN
            (* M3 exception names are safe LLVM string chars (idents + '.'). *)
            Wr.PutText(wr, "\n" & strSym & " = internal constant ["
                           & Fmt.Int(Text.Length(disp) + 1) & " x i8] c\""
                           & disp & "\\00\"\n");
            nameRef := "ptr " & strSym;
          END;
        END;
        VAR ipT := RTFieldLLType(FieldKind.IP);
        BEGIN
          Wr.PutText(wr, "@" & MSIR.ExcDescName(d)
                         & " = internal global { " & ipT & ", ptr, " & ipT
                         & " } { " & ipT & " " & Fmt.Int(MSIR.ExcDescUID(d))
                         & ", " & nameRef & ", " & ipT & " "
                         & Fmt.Int(ORD(MSIR.ExcDescImplicit(d))) & " }\n");
        END;
      END;
    END;

    (* RTLinker binder and ModuleInfo descriptor *)
    EmitModuleBinder(wr, m, externs);

    (* Early global constructor for const-initialised user globals.  Only in
       MSIRObj (forRuntime) mode: standalone mode already emits a @llvm.global_ctors
       for MSIR_InitTypeLinks, and LLVM allows only one such array per module. *)
    IF forRuntime THEN
      EmitGlobalInitCtor(wr, m);
    END;

    (* Emit mutable type-table globals collected during typecase emission.
       ScanTypecase lazily fills the defn pointer so these must be global
       (not constant).  TypecaseCell = { ptr defn, i64 uid } (16 bytes). *)
    IF pendingTC # NIL AND pendingTC.size() > 0 THEN
      VAR tcHook := MSIR.ModuleRtHook(m, MSIR.RtHook.ScanTypecase); BEGIN
      Wr.PutText(wr, "\n; TYPECASE type tables ("
                     & LLHookName(tcHook)
                     & ")\n");
      (* Skip declare if ScanTypecase is defined in this module (LLVM 22+
         treats declare+define for the same symbol as an invalid redefinition.) *)
      IF NeedsDeclare(m, externs, tcHook) THEN
        Wr.PutText(wr, "declare i64 @"
                       & LLHookName(tcHook)
                       & "(ptr, ptr)\n");
      END;
      FOR ti := 0 TO pendingTC.size() - 1 DO
        EmitOneTCEntry(wr, NARROW(pendingTC.get(ti), TCEntry));
      END;
      pendingTC := NIL;
      END; (* VAR tcHook *)
    END;

    (* gc.load_block: the element maps, and the hook unless this module
       defines it (RTCollector). *)
    IF pendingBlockMaps # NIL AND pendingBlockMaps.size() > 0 THEN
      VAR hook := MSIR.ModuleRtHook(m, MSIR.RtHook.CheckLoadTracedBlock);
          ip := "i" & Fmt.Int(Target.Integer.size);
          map: MSIR.GcMapBytes;
      BEGIN
        Wr.PutText(wr, "\n; gc.load_block maps\n");
        IF NeedsDeclare(m, externs, hook) THEN
          Wr.PutText(wr, "declare void @"
                         & LLHookName(hook)
                         & "(ptr, ptr, " & ip & ", " & ip & ")\n");
        END;
        FOR k := 0 TO pendingBlockMaps.size() - 1 DO
          map := NARROW(pendingBlockMaps.get(k), MSIR.GcMapBytes);
          Wr.PutText(wr, "@__m3_blockmap." & Fmt.Int(k)
                         & " = private unnamed_addr constant ["
                         & Fmt.Int(NUMBER(map^)) & " x i8] c\"");
          FOR j := 0 TO LAST(map^) DO
            Wr.PutText(wr, "\\" & Fmt.Pad(Fmt.Unsigned(map[j], 16), 2, '0'));
          END;
          Wr.PutText(wr, "\"\n");
        END;
        pendingBlockMaps := NIL;
      END;
    END;

    EmitTbaaMetadata(wr);

    (* DWARF debug metadata section — emitted last so all forward !dbg
       refs in define lines are satisfied by the time the assembler sees them. *)
    IF dbgEnabled THEN
      EmitDebugMetadata(wr);
    END;
  END Module;

BEGIN
END MSIRToLLVM.
