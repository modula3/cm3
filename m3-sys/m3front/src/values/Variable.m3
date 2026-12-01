(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Variable.m3                                           *)
(* Last Modified On Tue Jun 20 09:58:08 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 12:45:02 PDT 1995 By ericv      *)
(*      Modified On Thu Dec  5 17:21:40 PST 1991 By muller     *)

MODULE Variable;
(* Including formal parameters. *)

IMPORT M3, M3ID, CG, Value, ValueRep, Error, RunTyme;
IMPORT Scope, AssignStmt, Formal, M3RT, M3String;
IMPORT Target, TInt, Token, Ident, Module, CallExpr;
IMPORT Decl, Null, Int, LInt, Fmt, Procedure, Tracer;
IMPORT Expr, IntegerExpr, ArrayExpr, TextExpr, NamedExpr;
IMPORT Type, OpenArrayType, ArrayType, ErrType, TipeMap;
IMPORT RTIO, RTParams, MSIR, MSIRBuilder, MSIRType, MSIREmit;
IMPORT Text, Scanner;
FROM Scanner IMPORT GetToken, Match, cur;

VAR debug := FALSE;

CONST
  Big_Local = 8192; (* x Target.Char.size *)
  Big_Param = 8;    (* x Target.Integer.size *)
  Max_zero_global = 64; (* x Target.Integer.size *)

REVEAL
  T = Value.T BRANDED "Variable.T" OBJECT
        type        : Type.T    := NIL; (* only written once, not lowered, to retain NamedType *)
        repType     : Type.T    := NIL;
        initExpr    : Expr.T    := NIL;
        qualName    : TEXT      := NIL;
        sibling     : T         := NIL;
        formal      : Value.T   := NIL;
        (* ^This Variable.T represents a formal parameter, but that's a
            Formal.T, a different and hidden proper subtype of Value.T.
            Field formal is actually the Formal.T object.
            A great example of TMIH (Too Much Information Hiding). *)
        alias       : T         := NIL;
        trace       : Tracer.T  := NIL;
        bounds      : BoundPair := NIL;
        cg_var      : CG.Var    := NIL; (* Used if it's a local, formal, or external. *)
        bss_var     : CG.Var    := NIL; (* Used if it's a global. *)
        nextTWACGVar : T; (* Link field for list of Variable.Ts that have a
                             non-NIL bss_var or cg_var. *)
        initValOffset : INTEGER := 0;
        offset      : INTEGER   := 0;
        size        : INTEGER   := 0;
        align       : AlignVal  := 0;
        cg_align    : AlignVal  := 0;
        (* 4 bits suffices, 8 bits provides endian neutral output of C++ backend *)
        mem_type    : BITS (*4*)8 FOR CG.Type := FIRST (CG.Type);
        stk_type    : BITS (*4*)8 FOR CG.Type := FIRST (CG.Type);
        indirect    : M3.Flag   := FALSE;
        bit_offset  : INTEGER   := 0;    (* indirect: static bits past the address *)
        bit_align   : INTEGER   := 0;    (* indirect, bit alias: the address's alignment *)
        packed_rep  : M3.Flag   := FALSE; (* repType set by SetRepType, kept packed *)
        bit_var     : CG.Var    := NIL;  (* indirect: holds dynamic bits, or NIL *)
        open_ok     : M3.Flag   := FALSE;
        need_addr   : M3.Flag   := FALSE;
        up_written  : M3.Flag   := FALSE; (* a nested procedure assigns it *)
        no_type     : M3.Flag   := FALSE; (* Type not explicitly coded. *)
        global      : M3.Flag   := FALSE; (* Declared in outermost scope. *)
        initDone    : M3.Flag   := FALSE;
        initZero    : M3.Flag   := FALSE; (* Initial value is all binary zeros. *)
        initPending : M3.Flag   := FALSE; (* Initialization is postponed. *)
        msirInitDone: M3.Flag   := FALSE; (* MSIR init has been emitted. *)
        msirLangDone: M3.Flag   := FALSE; (* MSIR language init emitted *)
        cgInitDone  : M3.Flag   := FALSE; (* initDone set by the CG walk's
                                             UserInit, not at declaration *)
        initStatic  : M3.Flag   := FALSE; (* Needs RT initialization to a value
                                             from the static constant area. *)
        allocated     : M3.Flag := FALSE;
          (* ^Has allocated space in the global variable area. *)
        initAllocated : M3.Flag := FALSE;
          (* ^Static initial value has allocated space in the global constant area. *)
      OVERRIDES
        typeCheck   := Check;
        set_globals := AllocGlobalVarSpace;
        load        := Load;
        declare     := Declare;
        const_init  := ConstInit;
        need_init   := NeedInit;
        lang_init   := LangInit;
        user_init   := UserInit;
        lang_init_msir := LangInitMethodMSIR;
        user_init_msir := UserInitMethodMSIR;
        toExpr      := ValueRep.NoExpr;
        toType      := ValueRep.NoType;
        typeOf      := TypeOf;
        repTypeOf   := RepTypeOf;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := TypeOf;
      END;

TYPE
  AlignVal = [0..255];

TYPE
  BoundPair = REF RECORD
    min : Target.Int;
    max : Target.Int;
  END;

VAR
  TsWCGVars: T := NIL;
  (* Linked list of Variable.Ts that have a non-NIL bss_var or cg_var. *)

(* EXPORTED *)
PROCEDURE Reset () =
(* Toss as garbage, any CG.Var nodes that we've created *)
  VAR t, u: T;
  BEGIN
    t := TsWCGVars;
    WHILE (t # NIL) DO
      u := t;  t := t.nextTWACGVar;
      u.cg_var      := NIL;
      u.bss_var     := NIL;
      u.nextTWACGVar := NIL;
    END;
    TsWCGVars := NIL;
  END Reset;

(* EXPORTED *)
PROCEDURE ParseDecl (READONLY att: Decl.Attributes) =
  TYPE TK = Token.T;
  VAR
    t     : T;
    type  : Type.T;
    expr  : Expr.T;
    j, n  : INTEGER;
    trace : Tracer.T;
    alias : M3ID.T;
  BEGIN
    Match (TK.tVAR);
    WHILE (cur.token = TK.tIDENT) DO
      n := Ident.ParseList ();
      type := NIL;
      expr := NIL;
      IF (cur.token = TK.tCOLON) THEN
        GetToken (); (* : *)
        type := Type.Parse ();
      END;
      IF (cur.token = TK.tEQUAL) THEN
        Error.Msg ("Variable initialization must begin with ':='.");
        cur.token := TK.tASSIGN;
      END;
      IF (cur.token = TK.tASSIGN) THEN
        GetToken (); (* := *)
        expr := Expr.Parse ();
      END;
      trace := ParseTrace ();
      IF (expr = NIL) AND (type = NIL) THEN
        Error.Msg("Variable declaration must include a type or initial value.");
      END;
      IF att.isExternal AND att.alias # M3ID.NoID AND n > 1 THEN
        Error.WarnID (2, att.alias,
                       "EXTERNAL alias applies only to the first variable.");
      END;
      alias := att.alias;
      j := Ident.top - n;
      FOR i := 0 TO n - 1 DO
        t := New (Ident.stack[j + i], FALSE);
        t.origin   := Ident.offset[j + i];
        t.external := att.isExternal;
        t.unused   := att.isUnused;
        t.obsolete := att.isObsolete;
        t.type     := type;
        t.repType  := NIL;
        t.initExpr := expr;
        t.no_type  := (type = NIL);
        IF (att.isExternal) THEN
          IF (alias # M3ID.NoID)
            THEN t.extName := alias;  alias := M3ID.NoID;
            ELSE t.extName := t.name;
          END;
        END;
        Scope.Insert (t);
        BindTrace (t, trace);
      END;
      DEC (Ident.top, n);
      Match (TK.tSEMI);
    END;
  END ParseDecl;

(* EXPORTED *)
PROCEDURE New (name: M3ID.T;  used: BOOLEAN): T =
  VAR t := NEW (T);
  BEGIN
    ValueRep.Init (t, name, Value.Class.Var);
    t.used        := used;
    t.readonly    := FALSE;
    t.extName     := M3ID.NoID;
    t.mem_type    := CG.Type.Void;
    t.stk_type    := CG.Type.Void;
    RETURN t;
  END New;

(* EXPORTED *)
PROCEDURE NewFormal (formal: Value.T;  name: M3ID.T): T =
  VAR t := New (name, FALSE); f_info: Formal.Info;
  BEGIN
    Formal.Split (formal, f_info);
    t.formal   := formal;
    t.type     := f_info.type;
    t.origin   := formal.origin;
    t.indirect := (f_info.mode # Formal.Mode.mVALUE);
    t.readonly := (f_info.mode = Formal.Mode.mREADONLY);
    t.unused   := f_info.unused;
    t.initDone := TRUE;
(* REVIEW^ can this be right? *) 
    t.imported := FALSE; (* in spite of Module.depth *)
    IF (NOT t.indirect) AND (OpenArrayType.Is (t.type)) THEN
      t.indirect := TRUE;
    END;

    IF debug THEN
      RTIO.PutText ("NewFormal type:");
      RTIO.PutRef (t.type);
      RTIO.PutText (" name:");
      IF name # 0 THEN
        RTIO.PutText (M3ID.ToText (name));
      END;
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;

    t.trace := NIL;  (* the caller must call BindTrace after the variable
                        is inserted into a scope *)
    RETURN t;
  END NewFormal;

(* EXPORTED *)
PROCEDURE Split (t: T;  VAR type: Type.T;
                 VAR global, indirect, traced: BOOLEAN) =
  BEGIN
    <* ASSERT t.checked *>
    type     := t.type;
    global   := t.global;
    indirect := t.indirect;
    traced   := t.traced;
  END Split;

(* EXPORTED *)
PROCEDURE InFrame (t: T): BOOLEAN =
  BEGIN
    <* ASSERT t.checked *>
    RETURN NOT (t.global OR t.indirect);
  END InFrame;

(* EXPORTED *)
PROCEDURE BindType (t: T; type: Type.T; 
                    indirect, readonly, open_array_ok, needs_init: BOOLEAN) =
(* This gets called at parse time, so can't do any Check. *)
  BEGIN
    <* ASSERT t.type = NIL *>
    t.type     := type;
    t.repType  := NIL;
    t.readonly := readonly;
    t.indirect := indirect;
    t.open_ok  := open_array_ok;
    IF NOT needs_init THEN t.initDone := TRUE END;
  END BindType;

(* EXPORTED *)
PROCEDURE NeedsAddress (t: T) =
  BEGIN
    IF (t = NIL) THEN RETURN END;
    t.need_addr := TRUE;
  END NeedsAddress;

(* EXPORTED *)
PROCEDURE NoteUpLevelWrite (t: T) =
  BEGIN
    IF (t = NIL) THEN RETURN END;
    t.up_written := TRUE;
  END NoteUpLevelWrite;

(* EXPORTED *)
PROCEDURE CaptureByRef (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND (t.need_addr OR t.up_written);
  END CaptureByRef;

(* EXPORTED *)
PROCEDURE IsFormal (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND (t.formal # NIL);
  END IsFormal;

PROCEDURE IsUpLevel (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND t.up_level;
  END IsUpLevel;

PROCEDURE InitExpr (t: T): M3.Expr =
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    RETURN t.initExpr;
  END InitExpr;

PROCEDURE DeclareGlobalMSIR (t: T;  weak: BOOLEAN := FALSE) =
  VAR mt: MSIR.T;  isTraced: BOOLEAN;  eltType: MSIR.T;
      m : MSIR.Module;  g: MSIR.Global;
      byteSize, byteAlign, byteOff: INTEGER;
      infoName: TEXT;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN RETURN END;
    IF NOT t.global THEN RETURN END;
    (* Never emit a definition for a global with no allocated storage (set by
       AllocGlobalVarSpace, which runs before DeclareGlobalsMSIR); such a
       variable is owned elsewhere and reached through the import chain. *)
    IF NOT t.allocated THEN RETURN END;
    mt := MSIRType.Translate (StorageType (t));
    IF mt = NIL THEN RETURN END;
    m := MSIREmit.CurrentModule ();
    IF m = NIL THEN RETURN END;
    (* The owner of an interface variable is the interface unit that declares
       it: the variable appears in the interface's localScope (here) and in
       every importing/re-exporting module's importScope (where DeclareGlobalsMSIR
       routes it to the import chain instead).  So the interface unit DEFINES the
       storage in its @<Intf>_M3_info struct — at the same byte offset the front
       end assigned (t.offset), which the import chain uses — and modules reach it
       via the _I3 binder's II_import.  This mirrors the C backend's I_<intf> data
       segment.  Hence we no longer skip interface units here. *)
    infoName  := MSIR.ModuleInfoName(m);
    IF t.indirect THEN
      (* Large global (size > Max_zero_global): in the C backend the module
         struct holds a pointer to a separately-allocated BSS buffer.  In MSIR
         we skip the pointer indirection entirely: emit the backing storage as a
         standalone zero-initialized global and register it directly so that
         LookupVar/LookupVarAddr return its address without any runtime load.
         This avoids the runtime pointer init and matches the real ABI since
         MSIR only accesses the data via LookupVar, never via the module struct.
         Skip a variable already in the global map. *)
      IF MSIRBuilder.LookupVarAddr (t) # NIL THEN RETURN END;
      byteSize  := t.size DIV Target.Char.size;
      byteAlign := MAX(1, t.align DIV Target.Char.size);
      IF byteSize <= 0 THEN byteSize := Target.Address.bytes END;
      g := MSIR.NewGlobal(Value.GlobalName(t, dots:=FALSE, with_module:=TRUE),
                          mt, isTraced := FALSE);
      MSIR.GlobalSetBackingBytes(g, byteSize);
      IF weak THEN MSIR.GlobalSetWeak(g) END;
      (* Set refValue so LookupVarAddr returns the global's address typed as
         ptr(mt) so that SubscriptExpr can GEP into the backing storage.
         Use byteOffset=-1 to mark it as standalone (not struct-embedded). *)
      VAR addrVal := MSIR.GlobalAddrValue(g);
      BEGIN
        (* Retype the ptr(void) addr to ptr(mt) for correct subscript GEP. *)
        addrVal := MSIR.RetypeValue(addrVal, MSIR.TPtr(mt));
        MSIR.GlobalSetStructField(g, -1, addrVal);
      END;
      MSIR.ModuleAddGlobal(m, g);
      MSIRBuilder.GlobalMapAdd(t, g, m);
      MSIR.ModuleAddDbgGlobal(m, M3ID.ToText(t.name), MSIRType.DbgType(t.type),
                              DeclLine(t), MSIR.GlobalName(g), 0);
      (* The OWNER accesses this indirect global via the backing address directly
         (above), but an IMPORTER reads it through the RT0 import chain, which
         loads the pointer from this module's info struct at t.offset
         (RegisterExternMSIR's needsLoad path).  That slot is otherwise zero, so
         the importer would load NULL (e.g. RTCollector writing RTHeapRep.align,
         a 2KB > Max_zero_global array → NULL base → SIGSEGV).  Initialise the
         slot to the backing address via the early global constructor. *)
      VAR ptrByteOff := t.offset DIV Target.Char.size;
      BEGIN
        MSIR.ModuleAddGlobalInit (m, ptrByteOff, MSIR.GlobalAddrValue (g));
        (* Reserve the pointer slot in the info-struct blob so the emitter sizes
           @<Mod>_M3_info to contain it.  Without this, nextGlobalOff stays at the
           MI header size, no [N x i8] blob is emitted, and the ctor's store at
           ptrByteOff overflows past the info struct into the adjacent global
           (e.g. corrupting a typecell's selfID -> FinishObjectTypes MissingType). *)
        MSIR.ModuleNoteGlobal (m, ptrByteOff + Target.Address.bytes);
      END;
      RETURN;
    END;
    isTraced := (MSIR.Kind(mt) = MSIR.TypeKind.GcRef
                 OR MSIR.Kind(mt) = MSIR.TypeKind.GcSlot);
    eltType  := mt;
    IF isTraced THEN eltType := MSIR.EltType(mt) END;
    (* Allocate in the module struct; compute byte size and alignment. *)
    byteSize  := t.size DIV Target.Char.size;
    byteAlign := MAX(1, t.align DIV Target.Char.size);
    IF byteSize <= 0 THEN byteSize := Target.Address.bytes END;
    (* Place the global at the front-end's canonical byte offset (t.offset), the
       SAME offset importing modules use to read it (RegisterExternMSIR below).
       MSIR's own dense ModuleAllocGlobal packing disagreed with t.offset
       whenever the front-end reserved extra module-record space, so a global
       written here landed at a different offset than an importer read it from
       (p289: imported interface VAR read as 0).  ModuleNoteGlobal grows the
       struct to contain it; the emitter reserves [MI_SIZE..max) as an opaque
       byte blob accessed by offset. *)
    byteOff   := t.offset DIV Target.Char.size;
    MSIR.ModuleNoteGlobal(m, byteOff + byteSize);
    g := MSIR.NewGlobal(Value.GlobalName(t, dots:=FALSE, with_module:=TRUE),
                        eltType, isTraced);
    IF weak THEN MSIR.GlobalSetWeak(g) END;
    (* Attach struct field info and update refValue to a StructFieldRef. *)
    VAR fieldType: MSIR.T;
    BEGIN
      IF isTraced THEN fieldType := MSIR.TGcSlot(eltType)
                  ELSE fieldType := MSIR.TPtr(eltType) END;
      MSIRBuilder.GlobalMapAddStruct(t, g, m, infoName, byteOff, fieldType);
    END;
    MSIR.ModuleAddDbgGlobal(m, M3ID.ToText(t.name), MSIRType.DbgType(t.type),
                            DeclLine(t), infoName, byteOff);
    (* Record a compile-time-constant record initializer so an early global
       constructor can apply it (the info-struct user region is a zero blob, and
       globals such as RTType's InfoMap tables — uids/types/brands — are read
       during RTLinker startup, before any module body runs).  Only whole-record
       const initializers are handled here; scalar/array cases are covered by the
       runtime init path / zeroinit and are added on demand. *)
    (* Compile-time-constant global initializer: lower it to a constant MSIR
       value (record via nested ConstStruct, int/enum/BOOLEAN, float, TEXT lit,
       proc ref, or fixed-array) and apply it through the early @MSIR_InitGlobals
       constructor, which runs BEFORE RTLinker — exactly like the C backend's
       static data segment.  This is the SOLE place module-global constant inits
       are emitted in MSIRObj mode; there is no late module-body store (which
       would re-run after RTLinker.FixTypes and clobber runtime-populated tables,
       e.g. RTType's InfoMap: cnt 131 -> 0 -> MissingType).  Mark initDone +
       msirInitDone so ConstInit/UserInit emit nothing further.
       Skip zero initializers: the info-struct blob is already zero (BSS).
       The ctor is recorded in BOTH backend modes (the C-authoritative
       @M3m3front-msir diagnostic path also lowers + runs the .ll).  Only where
       MSIR is authoritative (MSIREmit.Authoritative: the MSIR modes, and
       MSIR -> M3CG) do we mark initDone/msirInitDone — there the
       ctor is the sole initializer, so ConstInit's CG GenLiteral and UserInit's
       module-body store must both be suppressed; in diagnostic mode CG still
       owns the real static init and must run. *)
    IF t.initExpr # NIL AND NOT t.initZero THEN
      VAR cv := Expr.ConstLiteralMSIR (t.initExpr, mt);
      BEGIN
        IF cv # NIL THEN
          MSIR.ModuleAddGlobalInit (m, byteOff, cv);
          IF MSIREmit.Authoritative () THEN
            t.initDone := TRUE;
            t.msirInitDone := TRUE;
          END;
        ELSIF t.initStatic OR Expr.ConstValue (t.initExpr) # NIL THEN
          (* A constant initializer with no MSIR image (a LONGINT constant
             beyond a 32-bit host's INTEGER, say): nothing else stores it
             (ConstInit takes a global's constant initializer as done, and
             UserInit skips it), so the global would silently stay zero.
             The unit is incomplete: an error. *)
          MSIR.ModuleSetIncomplete (m, "no MSIR image of initializer of "
                                         & Value.GlobalName (t, dots := TRUE,
                                                             with_module := TRUE));
        END;
      END;
    END;
  END DeclareGlobalMSIR;

PROCEDURE RegisterExternMSIR (t: T) =
  VAR mt: MSIR.T;  eltType: MSIR.T;
      m : MSIR.Module;  g: MSIR.Global;
      nm: TEXT;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN RETURN END;
    mt := MSIRType.Translate (StorageType (t));
    IF mt = NIL THEN RETURN END;
    m := MSIREmit.CurrentModule ();
    IF m = NIL THEN RETURN END;

    (* For variables imported from other M3 modules (not C-external), use the
       RT0 import-chain mechanism.  C-compiled libraries store exported vars as
       fields in a static interface struct (not as exported symbols), so we must
       load through the II_import pointer at runtime rather than referencing a
       standalone external symbol. *)
    IF t.imported AND NOT t.external THEN
      VAR unit      := Scope.ToUnit (t);
          ownerName : TEXT;
          binderName: TEXT;
          byteOff   : INTEGER;
      BEGIN
        IF unit = NIL THEN RETURN END;
        ownerName  := M3ID.ToText (Module.Name (NARROW (unit, Module.T)));
        binderName := ownerName & "_I3";
        byteOff    := t.offset DIV Target.Char.size;
        IF t.indirect THEN
          (* Large (indirect) imported global, e.g. RTHeapRep.align: the owner's
             interface struct holds a POINTER to separately-allocated storage at
             t.offset.  Register with needsLoad so LookupVar* loads through it.
             (Without this, indirect imported globals were dropped entirely,
             producing "unbound variable reference".) *)
          MSIRBuilder.GlobalMapAddImport(t, binderName, byteOff,
                                         MSIR.TPtr(MSIR.TVoid()),
                                         needsLoad := TRUE, dataType := mt);
        ELSE
          (* Pass the actual MSIR type (not ptr(void)) so LookupVar returns a
             correctly-typed value for traced references (gc_ref @T) rather than
             a raw ptr that causes a type mismatch at every RETURN site. *)
          MSIRBuilder.GlobalMapAddImport(t, binderName, byteOff, mt);
        END;
      END;
      RETURN;
    END;

    (* C-external / re-exported indirect globals are not yet modelled here. *)
    IF t.indirect THEN RETURN END;

    nm := Value.GlobalName(t, dots:=FALSE, with_module:=TRUE);
    (* Two different interfaces may declare the same <*EXTERNAL*> variable.
       Deduplicate by name to avoid emitting the same external global twice. *)
    FOR i := 0 TO MSIR.ModuleGlobalCount(m) - 1 DO
      g := MSIR.ModuleGlobal(m, i);
      IF MSIR.GlobalIsExternal(g) AND Text.Equal(MSIR.GlobalName(g), nm) THEN
        MSIRBuilder.GlobalMapAdd(t, g, m);
        RETURN;
      END;
    END;
    (* Keep the real element type (a GcRef renders as LLVM `ptr`, so there is no
       `void` global) so a load returns a correctly typed reference.  Flattening
       traced externals to ptr(void) — as the old code did — made an exported
       traced interface variable load as ptr(void), which mismatches the declared
       type when returned directly (Sx.FromBool: RETURN True where True: Atom.T).
       Pass isTraced := FALSE to NewGlobal regardless: the storage is owned and
       GC-traced by the DEFINING unit, so this (referencing) module must not add
       the external symbol to its own GC map. *)
    eltType  := mt;
    g := MSIR.NewGlobal(nm, eltType, isTraced := FALSE, isExternal := TRUE);
    MSIRBuilder.GlobalMapAdd(t, g, m);
  END RegisterExternMSIR;

PROCEDURE AddLocalMSIR (t: T;  b: MSIR.Block;  force: BOOLEAN := FALSE): BOOLEAN =
  VAR mt: MSIR.T;  slotAddr: MSIR.Value;  allocType: MSIR.T;
      typeInfoForZero : Type.Info;
  BEGIN
    IF b = NIL THEN RETURN FALSE END;
    IF MSIRBuilder.VarMapContains (t) THEN RETURN TRUE END;
    Type.Compile (t.type);  (* as Declare *)
    IF t.indirect THEN
      (* A designator alias (WITH x = d) whose designator has no lvalue
         cannot be held by reference.  force=TRUE gives it a plain by-value
         slot: the caller stores the value there, and reads go through the
         varMap entry as an ordinary local.  t.indirect is left alone: the C
         walk reads it (Split, LoadLValue), possibly after this one, for a
         nested procedure compiled later.  The MSIR walk never changes
         front-end state; the varMap records how MSIR bound the alias. *)
      IF NOT force THEN RETURN FALSE END;
    END;
    mt := MSIRType.Translate (StorageType (t));
    IF mt = NIL THEN RETURN FALSE END;
    (* Use the wide ZType for the alloca: ordinal scalars narrower than word
       size use TI64 so that loop counters can exceed the type's range without
       wrapping (CHAR[0..255] must reach 256; i8 wraps to 0 → infinite loop).
       VarMapAdd receives the same wide type as storageType, so LookupVar
       loads TI64 directly with no extension.  Values are always in range for
       regular locals; counters briefly exceed range but the alloca holds them.
       With lambda-lifting, up-level variables are ordinary stack allocas in
       the outer proc.
       EXCEPTION: a variable whose address is taken (need_addr: ADR, VAR-mode
       actual, LOOPHOLE, ...) must be stored at its declared MType width.  An
       external writer stores exactly that many bytes through the pointer
       (C ftoa writes 4 bytes into a Ctypes.int; an MSIR/CG callee writes the
       formal's MType through a VAR formal), so a word-wide slot would keep
       stack garbage in its high bytes and every full-width read would see it
       (p040: Convert.FromFloat's decpt).  VarMapAdd computes wideType/
       signedWiden from the M3 type, and LookupVar widens each read. *)
    allocType := mt;
    IF Type.IsOrdinal (t.type) AND NOT t.need_addr THEN
      allocType := MSIR.TI (MSIRType.ZWidth (t.type));  (* LONGINT: its width *)
      mt := allocType;  (* keep mt in sync — init code uses mt for ConstInt/ConstZero *)
    END;
    slotAddr := MSIR.BuildAlloca(b,
                  MSIRBuilder.UniqueLocalName(
                    Value.GlobalName(t, dots:=FALSE, with_module:=FALSE) & ".slot"), allocType);
    IF slotAddr = NIL THEN RETURN FALSE END;
    MSIR.SetAllocaDbg (slotAddr, MSIRType.DbgType (t.type), line := DeclLine (t));
    MSIRBuilder.VarMapAdd (t, slotAddr, allocType);
    (* Zero-initialize non-solid structured allocas so that padding bytes
       (e.g. after a CHAR field in a RECORD, or in ARRAY elements of records)
       don't contain garbage that breaks byte-wise equality comparisons.
       A type is "solid" if every bit in its storage is meaningful (no gaps).
       Non-solid types have holes that need zeroing; solid types don't.
       Scalar allocas are already init'd via Type.InitCost below. *)
    EVAL Type.CheckInfo (t.type, typeInfoForZero);
    IF (MSIR.Kind (allocType) = MSIR.TypeKind.Struct
        OR MSIR.Kind (allocType) = MSIR.TypeKind.FixedArray)
       AND NOT typeInfoForZero.isSolid THEN
      VAR sizeBytes := t.size DIV Target.Char.size;
          wordBytes := Target.Integer.size DIV Target.Byte;
          intT      := MSIR.TI (Target.Integer.size);
          zero      := MSIR.ConstInt (intT, 0);
          off       := 0;
      BEGIN
        WHILE off + wordBytes <= sizeBytes DO
          MSIR.BuildStore (b, zero,
            MSIRBuilder.BuildPtrByteOff (b, "", slotAddr, off));
          INC (off, wordBytes);
        END;
        (* Handle trailing partial word if struct size not a multiple of wordBytes *)
        IF off < sizeBytes THEN
          VAR byteT := MSIR.TW (Target.Byte);
              zero8 := MSIR.ConstInt (byteT, 0);
          BEGIN
            WHILE off < sizeBytes DO
              MSIR.BuildStore (b, zero8,
                MSIRBuilder.BuildPtrByteOff (b, "", slotAddr, off));
              INC (off, 1);
            END;
          END;
        END;
      END;
    END;
    (* Emit language-default init alongside CG's Type.InitValue in LangInit.
       For subranges with lo > 0 or hi < 0 (zero not in range), init to lo
       rather than zero — matches SubrangeType.GenInit (p143).
       For solid FixedArray/Struct allocas whose default value is all-zero
       (InitCost=0): emit a zeroinitializer store anyway, because LLVM `alloca`
       does NOT zero-initialize by default (unlike C's stack variables in
       optimized builds or heap allocations).  Without this, VAR x := ARRAY OF T
       { FALSE, .. } leaves x[3..N] as stack garbage, causing spurious TRUE when
       checked as BOOLEAN (p140/P26).  The non-solid path above already handles
       the padding-has-garbage case; this handles the content-is-garbage case. *)
    IF (MSIR.Kind (allocType) = MSIR.TypeKind.FixedArray
        OR MSIR.Kind (allocType) = MSIR.TypeKind.Struct)
       AND typeInfoForZero.isSolid
       AND Type.InitCost (t.type, FALSE) = 0 THEN
      VAR zeroVal := MSIR.ConstZero (allocType);
      BEGIN
        IF zeroVal # NIL THEN MSIR.BuildStore (b, zeroVal, slotAddr) END;
      END;
    END;
    IF Type.InitCost (t.type, FALSE) > 0 THEN
      VAR initVal: MSIR.Value := NIL;  lo, hi: Target.Int;
      BEGIN
        IF Type.GetBounds (t.type, lo, hi)
           AND (TInt.LT (TInt.Zero, lo) OR TInt.LT (hi, TInt.Zero)) THEN
          VAR loI: INTEGER;
          BEGIN
            IF TInt.ToInt (lo, loI) THEN
              initVal := MSIR.ConstInt (mt, loI);
            END;
          END;
        END;
        IF initVal = NIL THEN initVal := MSIR.ConstZero (mt) END;
        IF initVal # NIL THEN MSIR.BuildStore (b, initVal, slotAddr) END;
      END;
    END;
    RETURN TRUE;
  END AddLocalMSIR;

(* The line t is declared on, for its debug information. *)
PROCEDURE DeclLine (t: T): INTEGER =
  VAR save := Scanner.offset;  file: TEXT;  line: INTEGER;
  BEGIN
    Scanner.offset := t.origin;
    Scanner.Here (file, line);
    Scanner.offset := save;
    RETURN line;
  END DeclLine;

PROCEDURE BindFormalMSIR (t: T;  p: MSIR.Proc;  b: MSIR.Block) =
  VAR fName   := M3ID.ToText (t.name);  (* direct field access *)
      n       := MSIR.ProcParamCount (p);
      paramVal: MSIR.Value;
      mt      : MSIR.T;
  BEGIN
    Type.Compile (t.type);  (* as Formal.Compile *)
    IF p = NIL OR b = NIL THEN RETURN END;
    IF MSIRBuilder.VarMapContains (t) THEN RETURN END;
    FOR i := 0 TO n - 1 DO
      IF Text.Equal (MSIR.ProcParamName (p, i), "a." & fName) THEN
        paramVal := MSIR.ProcParam (p, i);
        mt       := MSIR.ValueType (paramVal);
        IF t.indirect AND MSIR.Kind(mt) = MSIR.TypeKind.Ptr
              AND MSIR.Kind(MSIR.EltType(mt)) # MSIR.TypeKind.Void THEN
          (* VAR or READONLY aggregate: passed as pointer, load through it.
             t.indirect guards VALUE formals of pointer type (e.g. p: IntPtr) from
             being misclassified here.  TPtr(TVoid()) falls to the else branch. *)
          MSIRBuilder.VarMapAdd (t, paramVal, MSIR.EltType(mt));
          MSIR.SetParamDbgType (p, i, MSIRType.DbgType (t.type), DeclLine (t));
        ELSE
          (* VALUE, or READONLY scalar/proc-ref: spill to alloca so ADR works
             and the body can assign (VALUE) or take address (READONLY).
             Widen ordinal formals to Target.Integer.size so that sub-word
             scalars (CHAR, BOOLEAN, subranges) use the same wide alloca as
             AddLocalMSIR, keeping LookupVar loads consistent. *)
          VAR allocType := mt;
              storeVal  := paramVal;
          BEGIN
            IF Type.IsOrdinal (t.type) THEN
              allocType := MSIR.TI (MSIRType.ZWidth (t.type));
              (* BOOLEAN has MSIR type TI1 (no W1 kind), so CoerceToMSIR would
                 use SExt and turn TRUE (i1=1) into -1.  Instead, derive the
                 extension direction from the M3 type bounds: non-negative lo
                 (BOOLEAN, CARDINAL, [0..N]) → ZExt; negative lo → SExt. *)
              VAR lo, hi: Target.Int;
                  hasBounds := Type.GetBounds (t.type, lo, hi);
              BEGIN
                IF hasBounds AND TInt.LT (lo, TInt.Zero) THEN
                  storeVal := MSIR.BuildSExt (b, "", paramVal, allocType);
                ELSE
                  storeVal := MSIR.BuildZExt (b, "", paramVal, allocType);
                END;
              END;
            END;
            VAR slot := MSIR.BuildAlloca (b,
                          Value.GlobalName(t, dots:=FALSE, with_module:=FALSE) & ".slot",
                          allocType);
            BEGIN
              MSIR.SetAllocaDbg (slot, MSIRType.DbgType (t.type), i + 1, DeclLine (t));
              MSIR.BuildStore (b, storeVal, slot);
              MSIRBuilder.VarMapAdd (t, slot, allocType);
            END;
          END;
        END;
        RETURN;
      END;
    END;
  END BindFormalMSIR;

(* EXPORTED *)
PROCEDURE HasClosure (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND (t.formal # NIL) AND Formal.HasClosure (t.formal);
  END HasClosure;

(* Externally dispatched-to *)
PROCEDURE TypeOf (t: T): Type.T =
  BEGIN
    IF (t.type = NIL) THEN
      IF t.initExpr # NIL THEN t.type := Expr.TypeOf (t.initExpr)
      ELSIF  t.formal # NIL THEN t.type := Value.TypeOf (t.formal)
      END;
      IF (t.type = NIL)
        THEN Error.ID (t.name, "Variable has no type.");  t.type := ErrType.T;
      END;
    END;
    RETURN t.type;
  END TypeOf;

(* EXPORTED *)
PROCEDURE SetRepType (t: T;  rep: Type.T) =
  BEGIN
    t.repType    := rep;
    t.packed_rep := TRUE;
  END SetRepType;

(* EXPORTED *)
PROCEDURE StorageType (t: T): Type.T =
  VAR type := TypeOf (t);
  BEGIN
    IF Type.IsStructured (type) THEN RETURN type END;
    RETURN RepTypeOf (t);
  END StorageType;

(* Externally dispatched-to *)
PROCEDURE RepTypeOf (t: T): Type.T =
  VAR semType: Type.T;
  BEGIN
    IF t.repType = NIL THEN
      semType := TypeOf (t);
      t.repType := Type.StripPacked (semType);
    END;
    RETURN t.repType;
  END RepTypeOf;

(* Externally dispatched-to *)
PROCEDURE Check (t: T;  VAR cs: Value.CheckState) =
  VAR dfault: Expr.T;  min, max: Target.Int;  info: Type.Info;  refType: Type.T;
      type: Type.T := NIL;
  BEGIN
    type := Type.CheckInfo (TypeOf (t), info);
    IF t.packed_rep
      THEN t.repType := Type.Check (t.repType);
      ELSE t.repType := Type.Check (Type.StripPacked (type));
    END;
    IF NOT t.packed_rep AND NOT Type.IsStructured (type) THEN
      (* A scalar outside a record or array is represented as its type less
         any BITS FOR (RepTypeOf), and that is how an assignment stores it.
         So its size and its memory type are that type's, not the packed
         type's: with BITS 16 FOR [-100 .. 100] a variable was stored as
         eight bits and loaded as sixteen. *)
      EVAL Type.CheckInfo (t.repType, info);
    END;
    t.size     := info.size;
    t.align    := info.alignment;
    t.mem_type := info.mem_type;
    t.stk_type := info.stk_type;
    IF (info.class = Type.Class.OpenArray)
      AND (t.formal = NIL) AND (NOT t.open_ok) THEN
      Error.ID (t.name, "Variable cannot have an open array type.");
    END;
    IF (info.isEmpty) THEN
      Error.ID (t.name, "Variable cannot have empty type.");
(* CHECK: Is this always only secondary to some other error. *)
    END;
    IF type = Null.T THEN
      Error.WarnID (1, t.name, "Variable cannot have type NULL.");
    END;

    t.global := Scope.OuterMost (t.scope);
    t.checked := TRUE; (* Allow recursions through initExpr. *)

    IF (NOT t.indirect) AND (NOT t.global) THEN
      IF (t.formal # NIL) AND (info.size > Big_Param * Target.Integer.size) THEN
        Error.WarnID (1, t.name, "Large parameter passed by value ("
                       & Fmt.Int (info.size DIV Target.Char.size) & " bytes).");
      ELSIF (info.size > Big_Local * Target.Char.size) THEN
        Error.WarnID (1, t.name, "Large local variable ("
                       & Fmt.Int (info.size DIV Target.Char.size) & " bytes).");
      END;
    ELSIF (t.formal # NIL) AND (info.class = Type.Class.OpenArray)
      AND Formal.OpenArrayByVALUE (t.formal, (*VAR*) refType) THEN
      Error.WarnID (1, t.name, "Open array passed by value.");
    END;

    IF Type.IsStructured (type) THEN
      t.need_addr := TRUE; (* every load requires an address *)
    END;

    Value.TypeCheck (t.formal, cs);
    IF (t.external) THEN
      IF (t.initExpr # NIL) THEN
        Error.Msg ("<*EXTERNAL*> variables cannot be initialized.");
        Expr.TypeCheck (t.initExpr, cs);
        AssignStmt.Check (type, t.initExpr, cs);
      END;
    ELSIF (t.initExpr # NIL) THEN
      Expr.TypeCheck (t.initExpr, cs);
      AssignStmt.Check (type, t.initExpr, cs);
(* TODO: What if initExpr contains RT errors? *)
      dfault := Expr.ConstValue (t.initExpr);
      IF (dfault = NIL) THEN
        IF Module.IsInterface () THEN
          Error.ID (t.name, "Initial value in an interface must be constant.");
        END;
        IF (t.global) AND (info.size > Max_zero_global * Target.Integer.size) THEN
          <*ASSERT NOT t.indirect*>
          t.indirect := TRUE;
        END;
      ELSE (* initialize the variable to an explicit constant *)
        IF NOT t.indirect THEN
          t.initZero := Expr.IsZeroes (dfault);
          IF (t.global) THEN
            IF (t.initZero) THEN
              t.initDone := TRUE;
              IF (info.size > Max_zero_global * Target.Integer.size) THEN
                <*ASSERT NOT t.indirect*>
                t.indirect := TRUE;
              END;
            END;
          ELSIF (NOT t.initZero) AND Type.IsStructured (type) THEN
            t.initStatic := TRUE;
          END;
          t.initExpr := dfault;
        END;
      END;
    ELSIF (t.global) THEN
      (* no explict initialization is given, but the var is global *)
      IF Type.InitCost (type, TRUE) <= 0 THEN
        IF (info.size > Max_zero_global * Target.Integer.size) THEN
          <*ASSERT NOT t.indirect*>
          t.indirect := TRUE;
        END;
        t.initDone := TRUE;
      ELSIF Type.GetBounds (type, min, max) THEN
        (* synthesize an initialization expression *)
        IF Type.IsSubtype (type, LInt.T)
        THEN t.initExpr := IntegerExpr.New (LInt.T, min);
        ELSE t.initExpr := IntegerExpr.New (Int.T, min);
        END;
      END;
    END;

    t.qualName := Value.GlobalName(t);
    CheckTrace (t.trace, cs);
  END Check;

(* EXPORTED *)
(* Externally dispatched-to *)
PROCEDURE Load (t: T) =
  VAR type_info: Type.Info;
  BEGIN
    t.used := TRUE;
    Value.Declare (t);
    IF (t.initPending) THEN ForceInit (t); END;
    IF Type.IsStructured (t.type) THEN
      (* The runtime representation is an address *)
      IF (t.bss_var # NIL) THEN
        CG.Load_addr_of (t.bss_var, 0, t.cg_align);
      ELSIF (t.cg_var = NIL) THEN (* => global *)
        Module.LoadGlobalAddr (Scope.ToUnit (t), t.offset, is_const := FALSE);
        CG.Boost_addr_alignment (t.cg_align);
      ELSIF (t.indirect) THEN
        CG.Load_addr (t.cg_var, t.offset, AddrAlign (t, t.cg_align));
        (* ^Misleading name.  Actually load value and label as an address. *)
        AddBits (t);
      ELSE
        CG.Load_addr_of (t.cg_var, t.offset, CG.GCD(t.cg_align, t.offset));
      END;
    ELSE (* simple scalar *)
      (* by its representation: a WITH alias of a packed field or element
         keeps the packing, any other scalar is the type less it (Check) *)
      EVAL Type.CheckInfo (RepTypeOf (t), type_info);
      IF (t.bss_var # NIL) THEN
        CG.Load
          (t.bss_var, 0, t.size, t.cg_align, type_info.alignment, t.stk_type);
      ELSIF (t.cg_var = NIL) THEN (* => global *)
        Module.LoadGlobalAddr (Scope.ToUnit (t), t.offset, is_const := FALSE);
        IF (t.indirect) THEN
          CG.Load_indirect (CG.Type.Addr, 0, Target.Address.size);
        END;
        CG.Boost_addr_alignment (type_info.alignment);
        CG.Load_indirect (t.stk_type, 0, t.size, type_info.addr_align);
      ELSIF (t.indirect) THEN
        CG.Load_addr (t.cg_var, t.offset, AddrAlign (t, type_info.alignment));
        (* ^Misleading name.  Actually load value and label as an address. *)
        AddBits (t);
     (* CG.Load_indirect (t.stk_type, 0, t.size, type_info.addr_align); *)
        CG.Load_indirect
          (type_info.stk_type, 0, type_info.size, type_info.addr_align);
      ELSE
        CG.Load
          (t.cg_var, t.offset, t.size, CG.GCD (t.cg_align, t.offset),
           type_info.addr_align, t.stk_type);
      END;
    END;
  END Load;

(* EXPORTED *)
PROCEDURE LoadLValue (t: T) =
  VAR type_info: Type.Info;
  BEGIN
    t.used := TRUE;
    Value.Declare (t);
    IF (t.initPending) THEN ForceInit (t); END;
    EVAL Type.CheckInfo (t.type, type_info);
    IF (t.bss_var # NIL) THEN
      CG.Load_addr_of (t.bss_var, 0, type_info.alignment);
    ELSIF (t.cg_var = NIL) THEN (* => global variable *)
      Module.LoadGlobalAddr (Scope.ToUnit (t), t.offset, is_const := FALSE);
      IF (t.indirect) THEN
        CG.Load_indirect (CG.Type.Addr, 0, Target.Address.size);
      END;
    ELSIF (t.indirect) THEN
      CG.Load_addr (t.cg_var, t.offset, AddrAlign (t, type_info.alignment));
      (* ^Misleading name.  Actually load value and label as an address. *)
      AddBits (t);
    ELSE
      CG.Load_addr_of
        (t.cg_var, t.offset, CG.GCD (type_info.alignment, t.offset));
    END;
    IF NOT IsBitAlias (t) THEN CG.Boost_addr_alignment (t.cg_align) END;
  END LoadLValue;

PROCEDURE IsBitAlias (t: T): BOOLEAN =
  BEGIN
    RETURN (t.bit_offset # 0) OR (t.bit_var # NIL);
  END IsBitAlias;

PROCEDURE AddrAlign (t: T;  a: INTEGER): INTEGER =
  (* The alignment of the address an indirect t holds: a, except that a bit
     alias holds the base of a packed designator, with its own alignment. *)
  BEGIN
    IF IsBitAlias (t) THEN RETURN t.bit_align END;
    RETURN a;
  END AddrAlign;

PROCEDURE AddBits (t: T) =
  (* s0.A is the address an indirect t holds: add its bits (SetBitLValue). *)
  BEGIN
    IF (t.bit_offset # 0) THEN CG.Add_offset (t.bit_offset) END;
    IF (t.bit_var # NIL) THEN
      CG.Load_int (Target.Integer.cg_type, t.bit_var);
      CG.Index_bits ();
    END;
  END AddBits;

(* EXPORTED *)
PROCEDURE SetBitLValue (t: T;  static_bits, base_align: INTEGER;
                        dynamic_bits: BOOLEAN) =
  BEGIN
    <*ASSERT t.indirect AND t.cg_var # NIL *>
    t.bit_offset := static_bits;
    t.bit_align  := base_align;
    IF dynamic_bits THEN
      t.bit_var := CG.Declare_local (M3ID.NoID, Target.Integer.size,
                                     Target.Integer.align,
                                     Target.Integer.cg_type,
                                     Type.GlobalUID (Int.T),
                                     in_memory := t.up_level,
                                     up_level := t.up_level, f := CG.Maybe);
      CG.Store_int (Target.Integer.cg_type, t.bit_var);
    END;
  END SetBitLValue;

(* EXPORTED *)
PROCEDURE SetLValue (t: T) =
  VAR v: CG.Var;  align: INTEGER;
  BEGIN
    t.used := TRUE;
    Value.Declare (t);
    IF (t.initPending) THEN t.initPending := FALSE; END;
    v := t.cg_var;
    align := t.cg_align;
    IF (v = NIL) THEN
      v := Module.GlobalData (is_const := FALSE);
      align := CG.Max_alignment;
    END;
    <*ASSERT t.indirect *>
    CG.Boost_addr_alignment (t.cg_align);
    CG.Store_addr (v, t.offset);
  END SetLValue;

(* EXPORTED *)
PROCEDURE LocalCGName (t: T;  VAR unit: CG.Var;  VAR offset: INTEGER) =
  BEGIN
    t.used := TRUE;
    Value.Declare (t);
    IF (t.initPending) THEN ForceInit (t); END;
    <*ASSERT NOT t.imported*>
    IF (t.cg_var = NIL)
      THEN unit := Module.GlobalData (FALSE);  offset := t.offset;
      ELSE unit := t.cg_var;                   offset := 0;
    END;
  END LocalCGName;

(* EXPORTED *)
PROCEDURE SetBounds (t: T;  READONLY min, max: Target.Int) =
  BEGIN
    IF (t.bounds = NIL) THEN t.bounds := NEW (BoundPair) END;
    t.bounds.min := min;
    t.bounds.max := max;
  END SetBounds;

(* EXPORTED *)
PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int) =
  VAR xx := t.bounds;
  BEGIN
    EVAL Type.GetBounds (t.type, min, max);
    IF (xx = NIL) THEN RETURN; END;
    IF TInt.LT (min, xx.min) THEN min := xx.min; END;
    IF TInt.LT (xx.max, max) THEN max := xx.max; END;
  END GetBounds;

(* Externally dispatched-to *)
PROCEDURE AllocGlobalVarSpace (t: T) =
(* Allocate space for a non-external global. *)
  VAR size, align: INTEGER;
  VAR constInitExpr: Expr.T;
  VAR initRepType: Type.T := NIL;
  VAR varID: M3ID.T;
  BEGIN
    (* Type.SetGlobals (t.type); *)
    (* IF (t.initExpr # NIL) THEN Type.SetGlobals (Expr.TypeOf (t.initExpr)) END; *)
    IF t.allocated (* Already done.*) OR NOT t.global OR t.external THEN RETURN END;
    EVAL Type.Check (t.type);

    IF t.initExpr # NIL THEN
      constInitExpr := Expr.ConstValue (t.initExpr);
      ArrayExpr.NoteTargetType (constInitExpr, t.type);
      initRepType := Expr.RepTypeOf (t.initExpr)
    END;

    IF (t.indirect) THEN
      size  := Target.Address.size;
      align := Target.Address.align;
      varID := M3ID.Add (t.qualName & "_INDIRECT_");
    ELSIF OpenArrayType.Is (t.type) AND OpenArrayType.Is (initRepType) THEN
      (* Only a variable that is itself an open array is a dope.  A fixed
         array whose initial value is an open array constant
         (VAR a: ARRAY [0..2] OF TEXT := Names) has its own size: with a
         dope's it overlapped the next variable. *)
      size  := Target.Address.size
               + OpenArrayType.OpenDepth(initRepType) * Target.Integer.size;
      align := MAX (Target.Address.align, Target.Integer.align);
      varID := M3ID.Add (t.qualName & "_DOPE_");
    ELSE
      size  := t.size;
      align := t.align;
      varID := M3ID.Add (t.qualName);
    END;

    (* declare the actual variable *)
    t.offset := Module.Allocate (size, align, FALSE, id := varID);
    t.allocated := TRUE;
  END AllocGlobalVarSpace;

PROCEDURE DeclType (t: T): Type.T =
(* The type t is declared to the back end with: the type it is represented
   as, which Check takes its size and memory type from.  For a scalar that
   is its type less any BITS FOR, unless t is an alias of a packed field
   or element; a structure is its own type.  (Declared with the packed
   type, a local BITS 16 FOR [-100 .. 100] was to the C back end a
   variable of sixteen bits that the code stored and loaded as eight.) *)
  BEGIN
    IF t.packed_rep OR Type.IsStructured (t.type) THEN RETURN t.type END;
    RETURN RepTypeOf (t);
  END DeclType;

(* Externally dispatched-to *)
PROCEDURE Declare (t: T): BOOLEAN =
  VAR
    size       := t.size;
    align      := t.align;
    declType   := DeclType (t);
    typeUID    := Type.GlobalUID (declType);
    mtype      := Type.CGType (declType, in_memory := TRUE);
    is_struct  := Type.IsStructured (t.type);
    externName :TEXT := NIL;
    externM3ID := M3ID.NoID;
    typename   := M3ID.NoID;
    indirect_text := " ";
  BEGIN
    Type.Compile (t.type);
    Type.Compile (declType);

    t.cg_var  := NIL;
    t.bss_var := NIL;

    IF (is_struct) THEN mtype := CG.Type.Struct; END;

    IF (t.indirect) THEN
      Type.Typename (t.type, typename);
      typeUID := CG.Declare_indirect (typeUID, typename);
      typename := M3ID.NoID;
      size := Target.Address.size;
      align := Target.Address.align;
      mtype := CG.Type.Addr;
    END;

    (* declare the actual variable *)
    IF (t.external) THEN
      externName := Value.GlobalName (t, dots := FALSE, with_module := FALSE);
      externM3ID := M3ID.Add (externName);
      t.nextTWACGVar := TsWCGVars;  TsWCGVars := t;
      Type.Typename (t.type, typename);

      IF debug THEN
        RTIO.PutText ("Variable.Declare t:");
        RTIO.PutRef (t);
        RTIO.PutText (" t.type:");
        RTIO.PutRef (t.type);
        RTIO.PutText (" typename:");
        RTIO.PutInt (typename);
        RTIO.PutText ("\n");
        RTIO.Flush ();
      END;

      IF Target.BackendMode # Target.M3BackendMode_t.C THEN
        typeUID := 0(*no mangling*);
      END;
      t.cg_var := CG.Import_global (externM3ID, size, align, mtype, typeUID, typename);
      t.cg_align := align;

    ELSIF (t.imported) THEN
      <*ASSERT t.allocated*>

    ELSIF (t.global) THEN
      <*ASSERT t.allocated*>
      CG.Declare_global_field (t.name, t.offset, size, typeUID, FALSE);
      (* MSIR declares it later, in Module.DeclareGlobalsMSIR *)
      IF (t.initZero) THEN t.initDone := TRUE END;
      t.cg_align := align;
      IF (t.indirect) THEN
        t.cg_align := t.align;
        t.nextTWACGVar := TsWCGVars;  TsWCGVars := t;
        t.bss_var := CG.Declare_global (t.name, t.size, t.cg_align,
                              CG.Type.Struct, Type.GlobalUID (t.type),
                              exported := FALSE, init := FALSE);
        CG.Init_var (t.offset, t.bss_var, 0, FALSE);
      END;

    ELSIF (t.formal = NIL) THEN
      (* simple local variable *)
      IF (size < 0) THEN
        (* it's an open array local introduced by a WITH statement *)
        align := MAX (Target.Address.align, Target.Integer.align);
        size  := Target.Address.pack
                  + OpenArrayType.OpenDepth(t.type) * Target.Integer.pack;
      END;
      (** align := FindAlignment (align, size); **)
      t.cg_align := align;
      t.nextTWACGVar := TsWCGVars;  TsWCGVars := t;
      t.cg_var := CG.Declare_local (t.name, size, align, mtype, typeUID,
                                    t.need_addr, t.up_level, CG.Maybe);
    ELSE
      (* parameter *)
      IF (t.indirect) THEN
        (* formal passed by reference => param is an address *)
        indirect_text := " indirect "
        (* typename is earlier in this function, for the target of the indirect *)
      ELSE
        (* simple parameter *)
        (** align := FindAlignment (align, size); **)
        Type.Typename (declType, typename);
      END;

      IF debug THEN
        RTIO.PutText ("Variable.Declare" & indirect_text & "param type:");
        RTIO.PutRef (t.type);
        RTIO.PutText (" name:");
        IF t.name # 0 THEN
          RTIO.PutText (M3ID.ToText (t.name));
        END;
        RTIO.PutText (" typename:");
        RTIO.PutInt (typename);
        RTIO.PutText ("\n");
        RTIO.Flush ();
      END;

      t.cg_align := t.align;
      t.nextTWACGVar := TsWCGVars;  TsWCGVars := t;
      t.cg_var := CG.Declare_param (t.name, size, align, mtype, typeUID, t.need_addr, t.up_level, CG.Maybe, typename);
    END;

    RETURN TRUE;
  END Declare;

(** -- this doesn't work with the current gcc-based backend.  It
       chokes on  VAR v: BITS 32 FOR CHAR := 'X' -- 10/9/96 WKK
PROCEDURE FindAlignment (align: AlignVal;  size: INTEGER): AlignVal =
  (* Fix the alignment of small local variables and parameters
     with BITS FOR types *)
  BEGIN
    IF    size < 0                  THEN (*don't mess with open array alignments*)
    ELSIF size >= Target.Int_D.size THEN align := MAX (align, Target.Int_D.align);
    ELSIF size <= Target.Int_A.size THEN align := MAX (align, Target.Int_A.align);
    ELSIF size <= Target.Int_B.size THEN align := MAX (align, Target.Int_B.align);
    ELSIF size <= Target.Int_C.size THEN align := MAX (align, Target.Int_C.align);
    ELSE                                 align := MAX (align, Target.Int_D.align);
    END;
    RETURN align;
  END FindAlignment;
**)

(* Externally dispatched-to *)
PROCEDURE ConstInit (t: T) =
  VAR
    initSize : INTEGER;
    initAlign : AlignVal;
    initRepType : Type.T;
    initDepth : INTEGER;
    typeUID       : INTEGER;
    constInitExpr : Expr.T;
    initName      : TEXT;
    initM3ID      : M3ID.T;
    initInfo : Type.Info;
  BEGIN
    IF t.external OR t.imported THEN RETURN END;
    IF NOT t.initStatic AND NOT t.global THEN RETURN END;

    IF t.initStatic AND NOT t.initAllocated THEN
      (* Allocate space in the global constant area for the initial value. *)
      typeUID := Type.GlobalUID (t.type);
      constInitExpr := Expr.ConstValue (t.initExpr);
      <* ASSERT constInitExpr # NIL *>
      IF (t.indirect) THEN
        typeUID  := CG.Declare_indirect (typeUID);
        initSize  := Target.Address.size;
        initAlign := Target.Address.align;
        initName := t.qualName & "_INIT_INDIRECT_";
      ELSE
        initRepType := Expr.RepTypeOf (constInitExpr);
        EVAL Type.CheckInfo (initRepType, initInfo);
        initDepth := OpenArrayType.OpenDepth (initRepType);

        IF initDepth > 0 THEN (* initial value is an open array *)
          (* Allocate space for the dope only. *)
          (* See ArrayExpr.GenLiteral, where element space will
             be allocated. *)
          initSize := Target.Address.pack + initDepth * Target.Integer.pack;
          initAlign := MAX (Target.Address.align, Target.Integer.align);
          initName := t.qualName & "_INIT_DOPE_";
        ELSE
          initSize  := initInfo.size;
          initAlign := initInfo.alignment;
          initName := t.qualName & "_INIT_";
        END;
      END;
      initM3ID := M3ID.Add (initName);
(* TODO: Eliminate duplicate copies of same value, including reused,
         named constant. *)
      t.initValOffset
        := Module.Allocate
             (initSize, initAlign, TRUE, "init value for ", initM3ID);
      t.initAllocated := TRUE;
      CG.Declare_global_field
        (t.name, t.initValOffset, initSize, typeUID, TRUE);
      CG.Comment
        (t.initValOffset, TRUE, "init value for ", initName);
      Expr.PrepLiteral (constInitExpr, initRepType, TRUE);
      Expr.GenLiteral (constInitExpr, t.initValOffset, initRepType, TRUE);
    END;

    IF (t.global) THEN
      (* Try to statically initialize directly in the global variable area. *)
      <*ASSERT t.allocated*>
      constInitExpr := NIL;
      IF (t.initExpr # NIL) AND (NOT t.initDone) AND (NOT t.initStatic) THEN
        constInitExpr := Expr.ConstValue (t.initExpr);
      END;
      IF (constInitExpr # NIL) THEN
        IF NOT Expr.CheckUseFailure (t.initExpr) THEN
         (* NOTE: Modula3 defines this as a checked runtime error, but in a
            global variable, as in this case, execution of the assignment is
            inevitable, thus it can't fail to fail at runtime.  Also,
            portions of the runtime system are executed before their module's
            initialization (the only place the compiler could put a runtime
            abort) and depend instead on variables being statically initialized.
            So we make this a compile time error.
          *)
          Error.Msg
            ("Variable's initial value contains runtime assignability "
             & "failure(s).");
        END;
        Expr.PrepLiteral (constInitExpr, t.type, FALSE);
        Expr.GenLiteral (constInitExpr, t.offset, t.type, FALSE);
        t.initDone := TRUE;
      END;
    END;
  END ConstInit;

(* Externally dispatched-to *)
PROCEDURE NeedInit (t: T): BOOLEAN =
  VAR refType: Type.T;
  BEGIN
    IF (t.imported) OR (t.external) OR (t.initDone) THEN
      RETURN FALSE;
    ELSIF (t.formal # NIL) THEN
      RETURN (t.indirect)
             AND Formal.OpenArrayByVALUE (t.formal, (*VAR*) refType);
    ELSIF (t.indirect) AND (NOT t.global) THEN
      RETURN FALSE;
    ELSIF (t.global) AND (t.initExpr # NIL) AND (NOT t.initStatic)
      AND (Expr.ConstValue (t.initExpr) # NIL) THEN
      RETURN FALSE;
    ELSIF (t.initExpr # NIL) THEN
      RETURN TRUE;
    ELSE
      RETURN Type.InitCost (t.type, FALSE) > 0;
    END;
  END NeedInit;
  
(* Externally dispatched-to *)
PROCEDURE LangInit (t: T) =
  VAR refType: Type.T;
  BEGIN
    IF (t.imported) OR (t.external) THEN
      t.initDone := TRUE;
    ELSIF (t.formal # NIL) THEN
      IF t.indirect
         AND Formal.OpenArrayByVALUE (t.formal, (*VAR*) refType) THEN
        (* a by-value open array! *)
        CG.Gen_location (t.origin);
        Load(t);
        CopyOpenArray (t.type, refType);
        (* ^Change the formal parameter to refer to the new storage. *)
        CG.Store_addr (t.cg_var);
      END;
      (* formal parameters don't need any further initialization *)
      Tracer.Schedule (t.trace);
      t.initDone := TRUE;
    ELSIF (t.indirect) AND (NOT t.global) THEN
      (* is a WITH variable bound to a designator *)
      Tracer.Schedule (t.trace);
      t.initDone := TRUE;
    END;

    IF (t.initDone) THEN RETURN END;

    (* initialize the value *)
    IF (t.initExpr # NIL) AND (NOT t.up_level) AND (NOT t.imported) THEN
      (* variable has a user specified initExpr value and isn't referenced
         by any nested procedures => try to avoid the language defined
         init and wait until we get to the user defined initialization. *)
      t.initPending := TRUE;
    ELSE
      IF Type.InitCost (t.type, FALSE) > 0 THEN
        CG.Gen_location (t.origin);
        LoadLValue (t);
        Type.InitValue (t.type, FALSE);
      END;
      IF (t.trace # NIL) AND (NOT t.imported) THEN
        IF (t.initExpr = NIL) OR (t.initDone) THEN
          (* there's no explicit user init => might as well trace it now *)
          CG.Gen_location (t.origin);
          Tracer.Schedule (t.trace);
        END;
      END;
    END;
  END LangInit;

PROCEDURE ForceInit (t: T) =
  BEGIN
    t.initPending := FALSE;
    CG.Gen_location (t.origin);
    LoadLValue (t);
    Type.InitValue (t.type, FALSE);
  END ForceInit;

(*--------------------------------------------------- MSIR initialization *)

(* lang_init_msir and user_init_msir: the MSIR walk's initialization of t,
   at the point of the walk where Scope.InitValuesMSIR reaches it. *)
PROCEDURE LangInitMethodMSIR (t: T) =
  BEGIN
    IF MSIRBuilder.InProc () THEN LangInitMSIR (t) END;
  END LangInitMethodMSIR;

PROCEDURE UserInitMethodMSIR (t: T) =
  BEGIN
    IF MSIRBuilder.InProc () THEN UserInitMSIR (t) END;
  END UserInitMethodMSIR;

(* initDone was set when t was declared (a formal, a global whose static
   storage or constant initializer is its value, ...), not by the CG walk,
   which also sets it: t needs no initialization at run time. *)
PROCEDURE DoneAtDeclaration (t: T): BOOLEAN =
  BEGIN
    RETURN t.initDone AND NOT t.cgInitDone;
  END DoneAtDeclaration;

(* MSIR counterpart of LangInit: the local's alloca, and the language-defined
   initial value unless a user initializer will supply one. *)
PROCEDURE LangInitMSIR (t: T) =
  VAR addr: MSIR.Value;
  BEGIN
    IF t.msirLangDone THEN RETURN END;
    t.msirLangDone := TRUE;
    IF t.imported OR t.external THEN RETURN END;
    IF (t.formal # NIL) OR (t.indirect AND NOT t.global) THEN
      (* a formal, or a WITH alias: initialized already, so trace it now *)
      Tracer.Schedule (t.trace);
      RETURN;
    END;
    IF NOT t.global THEN
      IF NOT AddLocalMSIR (t, MSIRBuilder.CurrentBlock ()) THEN RETURN END;
    END;
    IF DoneAtDeclaration (t) THEN RETURN END;
    IF ((t.initExpr = NIL) OR t.up_level)
       AND Type.InitCost (t.type, FALSE) > 0 THEN
      addr := MSIRBuilder.LookupVarAddr (t);
      IF addr # NIL THEN
        Type.InitValueMSIR (StorageType (t), addr, 0, FALSE);
      END;
    END;
    (* no user initializer: trace the language-defined value now *)
    IF t.initExpr = NIL THEN Tracer.Schedule (t.trace) END;
  END LangInitMSIR;

(* MSIR counterpart of UserInit: store the user's initializer. *)
PROCEDURE UserInitMSIR (t: T) =
  VAR addr: MSIR.Value;
  BEGIN
    IF (t.initExpr = NIL) OR t.imported OR t.msirInitDone THEN RETURN END;
    IF DoneAtDeclaration (t) THEN RETURN END;
    t.msirInitDone := TRUE;
    Tracer.Schedule (t.trace);  (* emitted after the scope's initializers *)
    addr := MSIRBuilder.LookupVarAddr (t);
    IF addr = NIL THEN RETURN END;
    IF t.initZero THEN
      (* the slot's own type (i64 for ordinals); globals start zeroed *)
      IF NOT t.global THEN
        VAR slotT := MSIR.EltType (MSIR.ValueType (addr));  zero: MSIR.Value;
        BEGIN
          IF slotT # NIL THEN
            zero := MSIR.ConstZero (slotT);
            IF zero # NIL THEN
              MSIR.BuildStore (MSIRBuilder.CurrentBlock (), zero, addr);
            END;
          END;
        END;
      END;
    ELSIF t.initAllocated THEN
      (* memcpy from the initializer's lvalue; some value-typed constants
         (multi-word sets) have none, so compile the value instead.  That
         also emits the runtime fault of an initializer carrying one. *)
      IF NOT t.global THEN
        VAR lval      := Expr.LValueMSIR (t.initExpr);
            byteCount := t.size DIV Target.Char.size;
        BEGIN
          IF lval # NIL AND byteCount > 0 THEN
            MSIRBuilder.EmitMemcpy (addr, lval, byteCount);
          ELSIF lval = NIL
                AND MSIR.Kind (MSIR.ValueType (addr)) # MSIR.TypeKind.GcSlot THEN
            StoreInitMSIR (t, addr, AssignStmt.EmitRTCheckMSIR (
                         t.type, t.initExpr, Expr.CompileMSIR (t.initExpr)));
          END;
        END;
      END;
    ELSE
      StoreInitMSIR (t, addr, AssignStmt.EmitRTCheckMSIR (
                         t.type, t.initExpr, Expr.CompileMSIR (t.initExpr)));
    END;
  END UserInitMSIR;

(* Store initVal, the value of t's initializer, at t's slot addr. *)
PROCEDURE StoreInitMSIR (t: T;  addr, initVal: MSIR.Value) =
  BEGIN
    IF initVal = NIL THEN RETURN END;
    IF t.initExpr # NIL AND ArrayType.Is (Type.Base (t.type)) THEN
      (* an open array for a fixed array variable: its shape, as the
         assignment's (AssignStmt.DoEmit in UserInit) *)
      AssignStmt.EmitShapeChecksMSIR (t.type, t.initExpr, NIL, initVal);
    END;
    IF MSIR.Kind (MSIR.ValueType (addr)) = MSIR.TypeKind.GcSlot THEN
      MSIR.BuildGcStore (MSIRBuilder.CurrentBlock (), addr, initVal);
    ELSIF NOT MSIRBuilder.OpenArrayToFixedStore (addr, initVal, t.type) THEN
      (* Fit the value to the slot, extending by the value's own sign. *)
      VAR blk := MSIRBuilder.CurrentBlock ();
      BEGIN
        MSIR.BuildStore (blk, MSIRBuilder.CoerceToMSIR (
                           blk, initVal, MSIR.EltType (MSIR.ValueType (addr))),
                         addr);
      END;
    END;
  END StoreInitMSIR;

(* EXPORTED *)
PROCEDURE CopyOpenArrayMSIR (ref: Type.T;  READONLY dims: ARRAY OF MSIR.Value;
                             src, bytes: MSIR.Value): MSIR.Value =
  (* As CopyOpenArray: an `openarray.new` (D34) of the actual's shape, then
     a copy of its elements. *)
  VAR
    ptrT := MSIR.TPtr (MSIR.TVoid ());
    b    : MSIR.Block;
    cell, dope, data: MSIR.Value;
  BEGIN
    cell := MSIRBuilder.TypeLinkValueForRefArray (ref);
    IF cell = NIL THEN RETURN NIL END;
    dope := MSIR.BuildOpenArrayNew (MSIRBuilder.CurrentBlock (), "", cell,
                                    TRUE, Type.GlobalUID (ref), dims, ptrT);
    b := MSIRBuilder.CurrentBlock ();
    data := MSIR.BuildLoad (b, "", ptrT, MSIRBuilder.BuildPtrByteOff (b, "", dope, 0));
    MSIRBuilder.EmitMemcpyDyn (data, src, bytes);
    RETURN dope;
  END CopyOpenArrayMSIR;

(* EXPORTED *)
PROCEDURE CopyOpenArray (arrayType: Type.T;  refType: Type.T) =
(* PRE: Pointer to array dope is on TOS. *)
(* Generate code to heap-allocate the copy. *)
(* POST: TOS replaced by pointer to dope of copy. *) 
  VAR
    oldDopePtr, newDopePtr : CG.Val;
    depth := OpenArrayType.OpenDepth (arrayType);
    align := MAX (OpenArrayType.EltAlign (arrayType), Target.Word8.align);
    pack  := OpenArrayType.EltPack (arrayType);
    sizes := CG.Declare_temp (Target.Address.pack + Target.Integer.pack,
                              Target.Address.align, CG.Type.Struct,
                              in_memory := TRUE);
    proc  : Procedure.T;
  BEGIN
    oldDopePtr := CG.Pop (); 
    (* This is confusing.  Build a new 1-D dope vector that treats the shape
       portion of the to-be-copied dope vector as an open array. *) 
    CG.Push(oldDopePtr);
    CG.Add_offset (M3RT.OA_sizes);
    CG.Store_addr (sizes, M3RT.OA_elt_ptr);
    CG.Load_intt (depth);
    CG.Store_int (Target.Integer.cg_type, sizes, M3RT.OA_size_0);
        
    (* allocate the storage *)
    proc := RunTyme.LookUpProc (RunTyme.Hook.NewTracedArray);
    Procedure.StartCall (proc);
    IF Target.DefaultCall.args_left_to_right THEN
      Type.LoadInfo (refType, -1);
      CG.Pop_param (CG.Type.Addr);
      CG.Load_addr_of (sizes, 0, Target.Address.align);
      CG.Pop_param (CG.Type.Addr);
    ELSE
      CG.Load_addr_of (sizes, 0, Target.Address.align);
      CG.Pop_param (CG.Type.Addr);
      Type.LoadInfo (refType, -1);
      CG.Pop_param (CG.Type.Addr);
    END;
    newDopePtr := Procedure.EmitValueCall (proc);

    (* load the destination and source elements' addresses *)
    CG.Push (newDopePtr);
    CG.Boost_addr_alignment (Target.Address.align);
    CG.Open_elt_ptr (align); (* Addr of the new elements. *)
    CG.ForceStacked ();
    CG.Push(oldDopePtr);
    CG.Open_elt_ptr (align); (* Addr of the old elements. *)
    CG.ForceStacked ();

    (* compute the number of elements *)
    FOR i := 0 TO depth - 1 DO
      CG.Push(oldDopePtr); 
      CG.Open_size (i);
      IF (i # 0) THEN CG.Multiply (Target.Word.cg_type) END;
    END;

    (* copy the elements into the new storage *)
    CG.Copy_n (pack, overlap := FALSE);

    (* Push new dope pointer for the caller. *) 
    CG.Push (newDopePtr);
    CG.Boost_addr_alignment (Target.Address.align);

    (* free our temps *)
    CG.Free_temp (sizes);
    CG.Free (oldDopePtr);
    CG.Free (newDopePtr); (* It's now safely on the stack, so this is OK. *) 
  END CopyOpenArray;

(* Externally dispatched-to *)
PROCEDURE UserInit (t: T) =
  VAR constInitExpr: Expr.T;
  VAR initRepType: Type.T;
  VAR openEltAlign: INTEGER;
  BEGIN
    IF (t.initExpr # NIL) AND (NOT t.initDone) AND (NOT t.imported) THEN
      CG.Gen_location (t.origin);
      IF (t.initZero) THEN
        t.initPending := FALSE;
        LoadLValue (t);
        Type.Zero (t.type);
      ELSIF t.initAllocated THEN
        t.initPending := FALSE;
        IF Expr.CheckUseFailure (t.initExpr) THEN
          LoadLValue (t);
          Module.LoadGlobalAddr
            (Scope.ToUnit (t), t.initValOffset, is_const := TRUE);
          constInitExpr := Expr.ConstValue (t.initExpr);
          <* ASSERT constInitExpr # NIL *>
          initRepType := Expr.RepTypeOf (constInitExpr);
          IF OpenArrayType.Is (initRepType) THEN
            openEltAlign
              := MAX (OpenArrayType.EltAlign(initRepType), Target.Word8.align);
            CG.Open_elt_ptr (openEltAlign);
          END;
          CG.Copy (t.size, overlap := FALSE);
        ELSE
          (* Expr.CheckUseFailure will have generated an unconditional RT error. *)
        END;
      ELSE
        t.initPending := FALSE;
        ArrayExpr.NoteUseTargetVar (t.initExpr);
        AssignStmt.PrepForEmit (t.type, t.initExpr, initializing := TRUE);
        (* CG init emission.  Skipped where MSIR is authoritative (the MSIR
           modes, and MSIR -> M3CG), where M3CG output is discarded and the
           MSIR emission below is the code.  Beyond being wasteful, the CG DoEmit here trips
           front-end invariants that only hold for a full CG build — e.g. an
           imported structured constant initializer (VAR e := I.b) reaches
           ArrayExpr.InnerCompile -> Module.LoadGlobalAddr(foreignUnit,
           is_const:=TRUE), whose <*ASSERT NOT is_const*> then fires (p205). *)
        IF NOT MSIREmit.Authoritative () THEN
          LoadLValue (t);
          AssignStmt.DoEmit (t.type, t.initExpr, t.cg_align, initializing := TRUE);
        END;
      END;
      t.initDone := TRUE;
      t.cgInitDone := TRUE;
      Tracer.Schedule (t.trace);
    END;
    (* NOTE: module-global CONSTANT initializers are NOT emitted here.  In MSIRObj
       mode DeclareGlobalMSIR records them in the early @MSIR_InitGlobals ctor
       (runs before RTLinker, like the C backend's static data); in the C-
       authoritative diagnostic path CG's ConstInit does the static init.  A late
       module-body store here would run AFTER RTLinker.FixTypes and clobber
       runtime-populated tables (RTType's InfoMap: cnt 131 -> 0 -> MissingType). *)
  END UserInit;

(* EXPORTED *)
PROCEDURE GenGlobalMap (s: Scope.T): INTEGER =
  (* generate the garbage collector's map-proc for the variables of s *)
  VAR started := FALSE;  info: Type.Info;  v := Scope.ToList (s);
  BEGIN
    WHILE (v # NIL) DO
      TYPECASE Value.Base (v) OF
      | NULL =>  (* do nothing *)
      | T(t) =>  IF (NOT t.imported)
                   AND (NOT t.external) THEN
                   EVAL Type.CheckInfo (t.type, info);
                   IF (info.isTraced) THEN
                     IF (NOT started) THEN
                       TipeMap.Start ();
                       started := TRUE;
                     END;
                     t.used := TRUE;
                     Value.Declare (t);
                     IF (t.indirect) THEN
                       TipeMap.Add (t.offset, TipeMap.Op.PushPtr, 0);
                       Type.GenMap (t.type, 0, -1, refs_only := TRUE);
                       TipeMap.Add (t.size, TipeMap.Op.Return, 0);
                       TipeMap.SetCursor (t.offset + Target.Address.size);
                     ELSE
                       Type.GenMap (t.type, t.offset, -1, refs_only := TRUE);
                     END;
                   END;
                 END;
      ELSE (* do nothing *)
      END;
      v := v.next;
    END;
    IF (started)
      THEN RETURN TipeMap.Finish ("global type map");
      ELSE RETURN -1;
    END;
  END GenGlobalMap;

(* EXPORTED *)
PROCEDURE GenGlobalMapBytesMSIR (s: Scope.T): MSIR.GcMapBytes =
  (* MSIR analogue of GenGlobalMap: the identical TipeMap walk over the
     scope's traced globals, returned as raw bytes for the MSIR emitter to
     place in RT0.ModuleInfo.gc_map/var_map.  Indirect (standalone-storage)
     globals are covered through the pointer slot at t.offset — PushPtr,
     walk the backing storage, Return — which works because the early MSIR
     global ctor initialises that slot to the backing address.  No CG side
     effects (Declare/used) — the CG GenGlobalMap owns those. *)
  VAR started := FALSE;  info: Type.Info;  v := Scope.ToList (s);
  BEGIN
    WHILE (v # NIL) DO
      TYPECASE Value.Base (v) OF
      | NULL =>  (* do nothing *)
      | T(t) =>  IF (NOT t.imported)
                   AND (NOT t.external) THEN
                   EVAL Type.CheckInfo (t.type, info);
                   IF (info.isTraced) THEN
                     IF (NOT started) THEN
                       TipeMap.Start ();
                       started := TRUE;
                     END;
                     IF (t.indirect) THEN
                       TipeMap.Add (t.offset, TipeMap.Op.PushPtr, 0);
                       Type.GenMap (t.type, 0, -1, refs_only := TRUE);
                       TipeMap.Add (t.size, TipeMap.Op.Return, 0);
                       TipeMap.SetCursor (t.offset + Target.Address.size);
                     ELSE
                       Type.GenMap (t.type, t.offset, -1, refs_only := TRUE);
                     END;
                   END;
                 END;
      ELSE (* do nothing *)
      END;
      v := v.next;
    END;
    IF (started)
      THEN RETURN TipeMap.FinishBytes ();
      ELSE RETURN NIL;
    END;
  END GenGlobalMapBytesMSIR;

(* EXPORTED *)
PROCEDURE NeedGlobalInit (t: T): BOOLEAN =
  BEGIN
    RETURN (NOT t.initDone) AND (NOT t.external);
  END NeedGlobalInit;

(* EXPORTED *)
PROCEDURE InitGlobal (t: T) =
  BEGIN
    IF (NOT t.initDone) AND (NOT t.external) THEN
      LoadLValue (t);
      Type.InitValue (t.type, TRUE);
    END;
  END InitGlobal;

(* Externally dispatched-to *)
PROCEDURE AddFPTag (t: T;  VAR x: M3.FPInfo): CARDINAL =
  BEGIN
    ValueRep.FPStart (t, x, "VAR ", t.offset, global := TRUE);
    RETURN 1;
  END AddFPTag;

(*--------------------------------------------------------- trace support ---*)

TYPE TraceNode = Tracer.T OBJECT
                   handler : Expr.T := NIL;
                   call    : Expr.T := NIL;
                 OVERRIDES
                   apply      := DoTrace;
                   msir_apply := DoTraceMSIR;
                 END;

(* EXPORTED *)
PROCEDURE ParseTrace (): Tracer.T =
  TYPE TK = Token.T;
  VAR e: Expr.T;
  BEGIN
    IF (cur.token # TK.tTRACE) THEN RETURN NIL END;
    Match (TK.tTRACE);
    e := Expr.Parse ();
    Match (TK.tENDPRAGMA);
    IF (e = NIL) THEN RETURN NIL END;
    RETURN NEW (TraceNode, handler := e);
  END ParseTrace;

(* EXPORTED *)
PROCEDURE BindTrace (t: T;  xx: Tracer.T) =
  VAR x: TraceNode := xx;  p: Scope.IDStack;  z: M3String.T;  args: Expr.List;
  BEGIN
    IF (xx = NIL) THEN RETURN END;

    IF (x.call # NIL) THEN
      x := NEW (TraceNode, handler := x.handler);
    END;

    (* get the variable's full name *)
    p.top := 0;
    Scope.NameToPrefix (t, p, dots := TRUE, with_module := TRUE);
    z := M3String.Add (Scope.StackToText (p));

    (* build the trace procedure call *)
    args := NEW (Expr.List, 2);
    args[0] := TextExpr.New8 (z);
    args[1] := NamedExpr.FromValue (t);
    x.call  := CallExpr.New (x.handler, args);

    <*ASSERT t.trace = NIL*>
    t.trace := x;
  END BindTrace;

PROCEDURE DoTrace (x: TraceNode) =
  BEGIN
    Expr.Prep (x.call);
    Expr.Compile (x.call);
  END DoTrace;

PROCEDURE DoTraceMSIR (x: TraceNode) =
  BEGIN
    EVAL Expr.CompileMSIR (x.call);
  END DoTraceMSIR;

(* EXPORTED *)
PROCEDURE CheckTrace (tt: Tracer.T;  VAR cs: Value.CheckState) =
  VAR x: TraceNode := tt;
  BEGIN
    IF (x # NIL) THEN
      Expr.TypeCheck (x.handler, cs);
      Expr.TypeCheck (x.call, cs);
    END;
  END CheckTrace;

(* EXPORTED *)
PROCEDURE ScheduleTrace (t: T) =
  BEGIN
    Tracer.Schedule (t.trace);
  END ScheduleTrace;

BEGIN
  debug := RTParams.IsPresent ("m3front-debug-variable");
END Variable.
