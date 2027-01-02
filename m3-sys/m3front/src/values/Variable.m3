(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Variable.m3                                           *)
(* Last Modified On Tue Jun 20 09:58:08 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 12:45:02 PDT 1995 By ericv      *)
(*      Modified On Thu Dec  5 17:21:40 PST 1991 By muller     *)

MODULE Variable;
(* Including formal parameters. *)

IMPORT M3, M3ID, Value, ValueRep, Error;
IMPORT Scope, AssignStmt, Formal, M3String;
IMPORT Target, TInt, Token, Ident, Module, CallExpr, Procedure;
IMPORT Decl, Null, Int, LInt, Fmt, Tracer;
IMPORT Expr, IntegerExpr, ArrayExpr, TextExpr, NamedExpr;
IMPORT Type, OpenArrayType, ArrayType, ErrType, TipeMap;
IMPORT RTIO, RTParams, MSIR, MSIRBuilder, MSIRType, MSIREmit, MSIRBitLoc;
IMPORT Text, Scanner, CaptureAnalysis;
IMPORT WebInfo;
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
        alias_align : INTEGER   := 0;  (* SetAlignment *)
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
        initValOffset : INTEGER := 0;
        offset      : INTEGER   := 0;
        size        : INTEGER   := 0;
        align       : AlignVal  := 0;
        indirect    : M3.Flag   := FALSE;
        packed_rep  : M3.Flag   := FALSE; (* repType set by SetRepType, kept packed *)
        byValue     : M3.Flag   := FALSE; (* MSIR: an alias holding a copy *)
        open_ok     : M3.Flag   := FALSE;
        need_addr   : M3.Flag   := FALSE;
        up_written  : M3.Flag   := FALSE; (* a nested procedure assigns it *)
        no_type     : M3.Flag   := FALSE; (* Type not explicitly coded. *)
        global      : M3.Flag   := FALSE; (* Declared in outermost scope. *)
        initDone    : M3.Flag   := FALSE;
        initZero    : M3.Flag   := FALSE; (* Initial value is all binary zeros. *)
        initPending: M3.Flag := FALSE; (* Language default deferred:
                                              the user initializer stores
                                              first. *)
        initChecked : M3.Flag  := FALSE; (* CheckInit has been called. *)
        checkingInit: M3.Flag   := FALSE; (* initExpr is being checked. *)
        initReadsSelf: M3.Flag  := FALSE; (* initExpr reads the variable. *)
        initStatic  : M3.Flag   := FALSE; (* Needs RT initialization to a value
                                             from the static constant area. *)
        allocated     : M3.Flag := FALSE;
          (* ^Has allocated space in the global variable area. *)
        initAllocated : M3.Flag := FALSE;
          (* ^Static initial value has allocated space in the global constant area. *)
        cg_var      : MSIRBuilder.Var := NIL; (* MSIR: its binding (CGName) *)
        nextTWACGVar: T := NIL; (* Linked list of all Variable.Ts with a
                                   non-NIL cg_var. *)
      OVERRIDES
        typeCheck   := Check;
        set_globals := AllocGlobalVarSpace;
        load        := Load;
        loadLV      := LoadLValue;
        declare     := Declare;
        const_init  := ConstInit;
        need_init   := NeedInit;
        lang_init := LangInit;
        user_init := UserInit;
        capture     := Capture;
        capture_init := CaptureInit;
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
  (* Linked list of Variable.Ts that have a non-NIL cg_var. *)

(* EXPORTED *)
PROCEDURE Reset () =
(* Toss as garbage, any MSIRBuilder.Var nodes that we've created *)
  VAR t, u: T;
  BEGIN
    t := TsWCGVars;
    WHILE (t # NIL) DO
      u := t;  t := t.nextTWACGVar;
      u.cg_var       := NIL;
      u.nextTWACGVar := NIL;
    END;
    TsWCGVars := NIL;
  END Reset;

(* EXPORTED *)
PROCEDURE CGName (t: T): MSIRBuilder.Var =
  BEGIN
    IF t.cg_var = NIL THEN
      t.cg_var := MSIRBuilder.NewVar (
                    Value.GlobalName (t, dots := TRUE, with_module := FALSE));
      t.nextTWACGVar := TsWCGVars;  TsWCGVars := t;
    END;
    RETURN t.cg_var;
  END CGName;

(* EXPORTED *)
PROCEDURE BitLoc (t: T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN MSIRBuilder.BitLoc (t.cg_var, loc);
  END BitLoc;

(* EXPORTED *)
PROCEDURE SetLValue (t: T;  addr, container: MSIR.Value) =
  VAR mt := MSIRType.Translate (StorageType (t));
  BEGIN
    IF mt = NIL THEN
      MSIRBuilder.Abandon ("WITH alias: unsupported type");  RETURN
    END;
    MSIRBuilder.BindAddr (CGName (t), addr, mt, container);
    IF OpenArrayType.OpenDepth (t.type) = 0 THEN DescribeAlias (t, addr, mt) END;
  END SetLValue;

(* The alias t to a debugger: a slot holding the designator's address,
   described as the variable one dereference further, as the CG walk declares
   the alias (a pointer local of an indirect type).  The code reads the alias
   through addr; an optimizer drops the slot and keeps the description. *)
PROCEDURE DescribeAlias (t: T;  addr: MSIR.Value;  mt: MSIR.T) =
  VAR
    blk  := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (blk, MSIRBuilder.UniqueLocalName (
              Value.GlobalName (t, dots := FALSE, with_module := FALSE) & ".alias"),
              MSIR.TPtr (mt));
  BEGIN
    IF slot # NIL THEN
      MSIR.SetAllocaDbg (slot, MSIRType.DbgType (t.type), line := DeclLine (t),
                         indirect := TRUE);
      MSIR.BuildStore (blk, MSIR.RetypeValue (addr, MSIR.TPtr (mt)), slot);
    END;
  END DescribeAlias;

(* EXPORTED *)
PROCEDURE SetBitLValue (t: T;  READONLY loc: MSIRBitLoc.T) =
  BEGIN
    (* A nested procedure that uses the alias receives it through a view of
       its base and index (B50). *)
    MSIRBuilder.BindBitField (CGName (t), loc, captured := t.up_level);
  END SetBitLValue;

(* t's slot is val, of MSIR type storageType, its storage width: a read
   widens an ordinal to its computation width (ZType) by SExt if its lower
   bound is negative, else by ZExt. *)
PROCEDURE BindSlot (t: T;  val: MSIR.Value;  storageType: MSIR.T) =
  VAR wideType    := storageType;
      signedWiden := FALSE;
      vType: Type.T;  vg, vi, vlhs: BOOLEAN;
      lo, hi: Target.Int;
  BEGIN
    IF storageType # NIL THEN
      Split (t, vType, vg, vi, vlhs);
      (* Widen all ordinal types to their computation width (ZWidth) —
         including Enums.  TryStmt's exception value binding uses
         CoerceToMSIR to ZExt the TEnum value to the wide alloca, so ORD(n)
         works correctly. *)
      IF Type.IsOrdinal (vType) THEN
        wideType := MSIR.TI (MSIRType.ZWidth (vType));
        (* SExt if lower bound is negative (signed subrange), ZExt otherwise.
           BOOLEAN: lo=0 → ZExt ✓.  Short=[-30..-12]: lo<0 → SExt ✓. *)
        signedWiden := Type.GetBounds (vType, lo, hi) AND TInt.LT (lo, TInt.Zero);
      END;
    END;
    MSIRBuilder.BindSlot (CGName (t), val, storageType, wideType, signedWiden);
  END BindSlot;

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

(* Externally dispatched-to: named from a nested procedure, t is one of
   its captures if it belongs to an enclosing procedure (up_level; a
   module global is never one, CaptureAnalysis.Note). *)
PROCEDURE Capture (t: T;  ca: CaptureAnalysis.T;  written: BOOLEAN) =
  BEGIN
    IF t.up_level THEN CaptureAnalysis.Note (ca, t, written) END;
  END Capture;

(* Externally dispatched-to: what t's initializer reads, so that a variable
   of an enclosing procedure read only there is still a capture. *)
PROCEDURE CaptureInit (t: T;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (t.initExpr, ca);
  END CaptureInit;

(* MSIR: what Declare emits for a variable, by kind: a global's storage, an
   import's or an external's reference, a formal's or a local's binding. *)
TYPE
  Declaration = Module.Declaration OBJECT var: T END;
  GlobalDecl  = Declaration OBJECT OVERRIDES emit := EmitGlobal END;
  ImportDecl  = Declaration OBJECT OVERRIDES emit := EmitImport END;
  ExternDecl  = Declaration OBJECT OVERRIDES emit := EmitExternal END;
  FormalDecl  = Declaration OBJECT OVERRIDES emit := EmitFormal END;
  LocalDecl   = Declaration OBJECT OVERRIDES emit := EmitLocal END;

PROCEDURE EmitGlobal (d: Declaration) =
  VAR t := d.var;
      mt: MSIR.T;  isTraced: BOOLEAN;  eltType: MSIR.T;
      m : MSIR.Module;  g: MSIR.Global;
      byteSize, byteAlign, byteOff: INTEGER;
      infoName: TEXT;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN RETURN END;
    IF NOT t.global THEN RETURN END;
    (* Never emit a definition for a global with no allocated storage (set by
       AllocGlobalVarSpace, which runs before the unit's declarations are
       emitted); such a variable is owned elsewhere and reached through the
       import chain. *)
    IF NOT t.allocated THEN RETURN END;
    mt := MSIRType.Translate (StorageType (t));
    IF mt = NIL THEN RETURN END;
    m := MSIREmit.CurrentModule ();
    IF m = NIL THEN RETURN END;
    (* The owner of an interface variable is the interface unit that declares
       it: the variable appears in the interface's localScope (here) and in
       every importing/re-exporting module's importScope (where it is declared
       as imported, External.Declare, and reached by the import chain).  So
       the interface unit DEFINES the storage in its @<Intf>_M3_info struct — at the same byte offset the front
       end assigned (t.offset), which the import chain uses — and modules reach it
       via the _I3 binder's II_import.  This mirrors the C backend's I_<intf> data
       segment.  Hence we no longer skip interface units here. *)
    infoName  := MSIR.ModuleInfoName(m);
    IF t.indirect THEN
      (* Large global (size > Max_zero_global): in the C backend the module
         struct holds a pointer to a separately-allocated BSS buffer.  In MSIR
         we skip the pointer indirection entirely: emit the backing storage as a
         standalone zero-initialized global and bind it directly so that
         MSIRBuilder.Load/LoadAddr give its address without any runtime load.
         This avoids the runtime pointer init and matches the real ABI since
         MSIR only accesses the data through the binding, never via the
         module struct.  Skip a variable already bound as a global. *)
      IF MSIRBuilder.IsGlobal (t.cg_var) THEN RETURN END;
      byteSize  := t.size DIV Target.Char.size;
      byteAlign := MAX(1, t.align DIV Target.Char.size);
      IF byteSize <= 0 THEN byteSize := Target.Address.bytes END;
      g := MSIR.NewGlobal(Value.GlobalName(t, dots:=FALSE, with_module:=TRUE),
                          mt, isTraced := FALSE);
      MSIR.GlobalSetBackingBytes(g, byteSize);
      (* Set refValue so MSIRBuilder.LoadAddr gives the global's address
         typed as ptr(mt) so that SubscriptExpr can GEP into the backing
         storage.
         Use byteOffset=-1 to mark it as standalone (not struct-embedded). *)
      VAR addrVal := MSIR.GlobalAddrValue(g);
      BEGIN
        (* Retype the ptr(void) addr to ptr(mt) for correct subscript GEP. *)
        addrVal := MSIR.RetypeValue(addrVal, MSIR.TPtr(mt));
        MSIR.GlobalSetStructField(g, -1, addrVal);
      END;
      MSIR.ModuleAddGlobal(m, g);
      MSIRBuilder.BindGlobal(CGName (t), g, m);
      MSIR.ModuleAddDbgGlobal(m, M3ID.ToText(t.name), MSIRType.DbgType(t.type),
                              DeclLine(t), MSIR.GlobalName(g), 0);
      (* The OWNER accesses this indirect global via the backing address directly
         (above), but an IMPORTER reads it through the RT0 import chain, which
         loads the pointer from this module's info struct at t.offset
         (RegisterExtern's needsLoad path).  That slot is otherwise zero, so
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
       SAME offset importing modules use to read it (RegisterExtern below).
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
    (* Attach struct field info and update refValue to a StructFieldRef. *)
    VAR fieldType: MSIR.T;
    BEGIN
      IF isTraced THEN fieldType := MSIR.TGcSlot(eltType)
                  ELSE fieldType := MSIR.TPtr(eltType) END;
      MSIRBuilder.BindGlobalStruct(CGName (t), g, m, infoName, byteOff, fieldType);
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
       e.g. RTType's InfoMap: cnt 131 -> 0 -> MissingType).  Mark initDone
       so ConstInit and UserInit do nothing further.
       Skip zero initializers: the info-struct blob is already zero (BSS).
       The ctor is recorded in BOTH backend modes (the C-authoritative
       @M3m3front-msir diagnostic path also lowers + runs the .ll).  Only where
       MSIR is authoritative (MSIREmit.Authoritative: the MSIR modes, and
       MSIR -> M3CG) do we mark initDone — there the ctor is the
       sole initializer, so UserInit's module-body store must be
       suppressed. *)
    IF t.initExpr # NIL AND NOT t.initZero THEN
      VAR cv: MSIR.Value;  save := Scanner.offset;
      BEGIN
        Scanner.offset := t.origin;  (* for its errors *)
        cv := Expr.GenLiteral (t.initExpr, mt);
        Scanner.offset := save;
        IF cv # NIL THEN
          MSIR.ModuleAddGlobalInit (m, byteOff, cv);
          IF MSIREmit.Authoritative () THEN
            t.initDone := TRUE;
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
  END EmitGlobal;

PROCEDURE EmitImport (d: Declaration) =
  BEGIN
    RegisterExtern (d.var, imported := TRUE);
  END EmitImport;

PROCEDURE EmitExternal (d: Declaration) =
  BEGIN
    RegisterExtern (d.var, imported := FALSE);
  END EmitExternal;

PROCEDURE EmitFormal (d: Declaration) =
  BEGIN
    BindFormal (d.var, MSIRBuilder.CurrentProc (),
                    MSIRBuilder.CurrentBlock ());
  END EmitFormal;

PROCEDURE EmitLocal (d: Declaration) =
  BEGIN
    EVAL AddLocal (d.var, MSIRBuilder.CurrentBlock ());
  END EmitLocal;

(* t's reference: through the import chain, if it is imported from another
   Modula-3 unit; otherwise as an external symbol *)
PROCEDURE RegisterExtern (t: T;  imported: BOOLEAN) =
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
    IF imported THEN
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
             t.offset.  Bind with needsLoad so MSIRBuilder.Load loads
             through it.
             (Without this, indirect imported globals were dropped entirely,
             producing "unbound variable reference".) *)
          MSIRBuilder.BindImport(CGName (t), binderName, byteOff,
                                 MSIR.TPtr(MSIR.TVoid()),
                                 needsLoad := TRUE, dataType := mt);
        ELSE
          (* Pass the actual MSIR type (not ptr(void)) so Load returns a
             correctly-typed value for traced references (gc_ref @T) rather than
             a raw ptr that causes a type mismatch at every RETURN site. *)
          MSIRBuilder.BindImport(CGName (t), binderName, byteOff, mt);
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
        MSIRBuilder.BindGlobal(CGName (t), g, m);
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
    MSIRBuilder.BindGlobal(CGName (t), g, m);
  END RegisterExtern;

(* EXPORTED *)
PROCEDURE BindByValue (t: T) =
  BEGIN
    t.byValue := TRUE;
  END BindByValue;

PROCEDURE AddLocal (t: T;  b: MSIR.Block): BOOLEAN =
  VAR mt: MSIR.T;  slotAddr: MSIR.Value;  allocType: MSIR.T;
      typeInfoForZero : Type.Info;
  BEGIN
    IF b = NIL THEN RETURN FALSE END;
    IF MSIRBuilder.IsBound (t.cg_var) THEN RETURN TRUE END;
    Type.Compile (t.type);  (* as Declare *)
    IF t.indirect AND NOT t.byValue THEN
      (* A designator alias (WITH x = d) is bound to its designator by
         WithStmt.  One whose designator has no lvalue cannot be held by
         reference: WithStmt marks it (BindByValue) and it gets a plain
         slot here, where WithStmt stores the value; reads go through its
         binding as an ordinary local's. *)
      RETURN FALSE;
    END;
    mt := MSIRType.Translate (StorageType (t));
    IF mt = NIL THEN RETURN FALSE END;
    (* The slot holds the variable at its declared storage width, as the
       CG walk declares it (a BOOLEAN in a byte): every back end and the
       debug information see the variable's own size and type, and an
       external writer through its address (C ftoa writing a Ctypes.int, a
       callee writing a VAR formal's MType) stores exactly that many bytes
       (p040).  BindSlot computes wideType/signedWiden from the M3 type,
       and Load widens each read; a FOR loop counts in a separate wide
       slot when its variable's is narrower (ForStmt, B39), so the count
       can pass the type's range without wrapping. *)
    allocType := mt;
    slotAddr := MSIR.BuildAlloca(b,
                  MSIRBuilder.UniqueLocalName(
                    Value.GlobalName(t, dots:=FALSE, with_module:=FALSE) & ".slot"), allocType);
    IF slotAddr = NIL THEN RETURN FALSE END;
    MSIR.SetAllocaDbg (slotAddr, MSIRType.DbgType (t.type), line := DeclLine (t));
    BindSlot (t, slotAddr, allocType);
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
    (* Emit the language-default init.  For subranges with lo > 0 or hi < 0
       (zero not in range), init to lo rather than zero (p143).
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
      IF DefersDefault (t) THEN
        t.initPending := TRUE;
      ELSE
        StoreDefault (t, b, slotAddr, mt);
      END;
    ELSIF NOT t.initDone
          AND MSIR.Kind (allocType) # MSIR.TypeKind.FixedArray
          AND MSIR.Kind (allocType) # MSIR.TypeKind.Struct THEN
      (* A scalar whose storage holds only values of its type (INTEGER,
         CHAR, a float, a full-range subrange or enumeration, a small set):
         the language leaves its initial value arbitrary, and SRC's front
         end (InitCost 0) stored nothing, since native code's uninitialised
         storage already holds some such value.  But the value must also be
         fixed, and an MSIR slot that is never stored has none: LLVM loads
         undef from an uninitialised alloca, so two reads may differ and a
         branch on it is undefined (C, likewise, makes reading an
         uninitialised automatic object undefined, hence M3C's always-init).
         So every local starts with a value of its own, as the aggregates
         above do, and every MSIR back end inherits it: zero, cm3's choice
         (MSIR-design, "Uninitialised locals"); for a variable with an
         initializer, only if something reads it before that (ForceInit).
         Not a variable its statement binds (FOR, WITH, TYPECASE, an
         exception's argument: needs_init FALSE), which it stores first. *)
      IF DefersDefault (t) THEN
        t.initPending := TRUE;
      ELSE
        StoreZero (b, slotAddr);
      END;
    END;
    RETURN TRUE;
  END AddLocal;

(* Store zero, in its own type, at the slot addr. *)
PROCEDURE StoreZero (b: MSIR.Block;  addr: MSIR.Value) =
  VAR slotT := MSIR.EltType (MSIR.ValueType (addr));  zero: MSIR.Value;
  BEGIN
    IF slotT = NIL THEN RETURN END;
    zero := MSIR.ConstZero (slotT);
    IF zero # NIL THEN MSIR.BuildStore (b, zero, addr) END;
  END StoreZero;

(* A variable whose own initializer stores it, and which no nested
   procedure can read first: its language-defined value is stored only if
   something reads it before the initializer does (an earlier initializer
   in its scope, ForceInit; or its own, UserInit), as master's
   initPending.  A local's slot holds no value until then, which no read
   sees, and which is safe as the stack is scanned conservatively; a
   global's holds zero.  For a local the language gives no value, that
   value is zero (AddLocal). *)
PROCEDURE DefersDefault (t: T): BOOLEAN =
  BEGIN
    RETURN (t.initExpr # NIL) AND NOT t.up_level
           AND NOT t.imported AND NOT t.indirect AND (t.formal = NIL)
           AND NOT t.initDone;
  END DefersDefault;

(* Store t's language-defined value at its slot addr, of MSIR type mt: its
   type's lower bound for a subrange that excludes zero (p143), else
   zero. *)
PROCEDURE StoreDefault (t: T;  b: MSIR.Block;  addr: MSIR.Value;
                        mt: MSIR.T) =
  VAR initVal: MSIR.Value := NIL;  lo, hi: Target.Int;
  BEGIN
    IF Type.GetBounds (t.type, lo, hi)
       AND (TInt.LT (TInt.Zero, lo) OR TInt.LT (hi, TInt.Zero)) THEN
      initVal := MSIR.ConstIntT (mt, lo);
    END;
    IF initVal = NIL THEN initVal := MSIR.ConstZero (mt) END;
    IF initVal # NIL THEN MSIR.BuildStore (b, initVal, addr) END;
  END StoreDefault;

(* EXPORTED *)
PROCEDURE NoteUse (t: T) =
  BEGIN
    IF (t.checkingInit) THEN t.initReadsSelf := TRUE END;
  END NoteUse;

(* t is about to be read, or its address taken: if its language-defined
   value was deferred to its initializer (Declare for a local; LangInit
   for a global), and that has not stored yet, store the default now.
   Master's ForceInit, with the test of initPending that master makes in
   Load and LoadLValue. *)
PROCEDURE ForceInit (t: T) =
  VAR addr: MSIR.Value;
  BEGIN
    IF NOT t.initPending THEN RETURN END;
    t.initPending := FALSE;
    addr := MSIRBuilder.LoadAddr (t.cg_var);
    IF addr = NIL THEN
    ELSIF t.global THEN
      (* the language-defined value, as LangInit stores it, in storage
         that starts zero *)
      Type.InitValue (StorageType (t), addr, 0, FALSE);
    ELSE
      (* a local: zero, then the language-defined value, as AddLocal
         gives one without an initializer *)
      StoreZero (MSIRBuilder.CurrentBlock (), addr);
      Type.InitValue (StorageType (t), addr, 0, TRUE);
    END;
  END ForceInit;

(* EXPORTED *)
PROCEDURE Load (t: T): MSIR.Value =
  VAR v: MSIR.Value;
  BEGIN
    t.used := TRUE;
    Value.Declare (t);
    ForceInit (t);
    v := LoadWide (t);
    IF v = NIL THEN
      MSIRBuilder.Abandon ("unbound variable reference: "
                           & Value.GlobalName (t));
    END;
    RETURN v;
  END Load;

(* Centralized ordinal-read widening: every variable VALUE read — local,
   global, formal, WITH-alias, captured, via VarExpr OR NamedExpr OR a
   qualified reference — returns the ZType (machine width).  Local allocas
   already widen internally; globals/captured-by-value return narrow MType, so
   widen here.  This is the single choke point that lets binops assume uniform
   machine-width operands (no per-op coercion band-aids). *)
PROCEDURE LoadWide (t: T): MSIR.Value =
  VAR res: MSIR.Value;
      tt  := Value.TypeOf (t);
      zt  : MSIR.T;
      loc : MSIRBitLoc.T;
      inPieces := FALSE;
  BEGIN
    IF MSIRBuilder.BitLoc (t.cg_var, loc) THEN
      (* a bit-field WITH alias: extracted from its base at each read *)
      res := MSIRType.LoadBitLoc (loc);
    ELSE
      res := MSIRBuilder.Load (t.cg_var);
      inPieces := IsMisalignedAlias (t, tt);
    END;
    IF res = NIL OR tt = NIL THEN RETURN res END;
    zt := MSIRType.ComputeType (tt);
    IF zt # NIL AND MSIR.BitWidth (zt) > 0
       AND MSIR.BitWidth (MSIR.ValueType (res)) > 0
       AND NOT MSIR.Equal (zt, MSIR.ValueType (res)) THEN
      res := MSIRBuilder.CoerceToMSIR (MSIRBuilder.CurrentBlock (), res, zt);
    END;
    IF NOT InFrame (t) THEN Type.CheckTorn (tt, res, inPieces) END;
    RETURN res;
  END LoadWide;

(* t is an alias of storage, holding a tt, that is less aligned than one load
   of it needs. *)
PROCEDURE IsMisalignedAlias (t: T;  tt: Type.T): BOOLEAN =
  VAR info: Type.Info;
  BEGIN
    IF t.alias_align = 0 THEN RETURN FALSE END;
    EVAL Type.CheckInfo (tt, info);
    RETURN info.size > Target.Byte
       AND t.alias_align MOD MIN (info.size, Target.Word.size) # 0;
  END IsMisalignedAlias;

(* Externally dispatched-to (Value.LoadLValue) *)
PROCEDURE LoadLValue (t: T;  VAR container: MSIR.Value): MSIR.Value =
  VAR addr: MSIR.Value;
  BEGIN
    Value.Declare (t);
    ForceInit (t);
    IF MSIRBuilder.IsBitField (t.cg_var) THEN RETURN NIL END;
    addr := MSIRBuilder.LoadAddr (t.cg_var);
    IF addr = NIL THEN
      MSIRBuilder.Abandon ("unbound variable reference: "
                           & Value.GlobalName (t));
      RETURN NIL;
    END;
    container := MSIRBuilder.Container (t.cg_var);
    RETURN addr;
  END LoadLValue;

(* The line t is declared on, for its debug information. *)
PROCEDURE DeclLine (t: T): INTEGER =
  VAR save := Scanner.offset;  file: TEXT;  line: INTEGER;
  BEGIN
    Scanner.offset := t.origin;
    Scanner.Here (file, line);
    Scanner.offset := save;
    RETURN line;
  END DeclLine;

PROCEDURE BindFormal (t: T;  p: MSIR.Proc;  b: MSIR.Block) =
  VAR fName   := M3ID.ToText (t.name);  (* direct field access *)
      n       := MSIR.ProcParamCount (p);
      paramVal: MSIR.Value;
      mt      : MSIR.T;
  BEGIN
    Type.Compile (t.type);  (* as Formal.Compile *)
    IF p = NIL OR b = NIL THEN RETURN END;
    IF MSIRBuilder.IsBound (t.cg_var) THEN RETURN END;
    FOR i := 0 TO n - 1 DO
      IF Text.Equal (MSIR.ProcParamName (p, i), "a." & fName) THEN
        paramVal := MSIR.ProcParam (p, i);
        mt       := MSIR.ValueType (paramVal);
        IF MSIR.ProcParamMode (p, i) = MSIR.ParamMode.Copied THEN
          (* A large VALUE formal: the actual's address.  The callee's copy
             is the formal's own variable, as for any VALUE formal; the
             copy may read references from the heap, so it takes the
             block read barrier, as LoadBlock's copies do. *)
          VAR allocType := MSIR.EltType (mt);
              slot := MSIR.BuildAlloca (b,
                        Value.GlobalName(t, dots:=FALSE, with_module:=FALSE) & ".slot",
                        allocType);
              info: Type.Info;
          BEGIN
            EVAL Type.CheckInfo (t.type, info);
            MSIR.SetAllocaDbg (slot, MSIRType.DbgType (t.type), i + 1, DeclLine (t));
            IF info.size > 0 THEN
              MSIRBuilder.EmitMemcpy (slot, paramVal,
                (info.size + Target.Byte - 1) DIV Target.Byte,
                MSIRType.CopyUnit (t.type));
              MSIRBuilder.EmitLoadBlock (slot, MSIRType.BlockMap (t.type));
            END;
            BindSlot (t, slot, allocType);
          END;
        ELSIF t.indirect AND MSIR.Kind(mt) = MSIR.TypeKind.Ptr
              AND MSIR.Kind(MSIR.EltType(mt)) # MSIR.TypeKind.Void THEN
          (* VAR or READONLY aggregate: passed as pointer, load through it.
             t.indirect guards VALUE formals of pointer type (e.g. p: IntPtr) from
             being misclassified here.  TPtr(TVoid()) falls to the else branch. *)
          BindSlot (t, paramVal, MSIR.EltType(mt));
          MSIR.SetParamDbgType (p, i, MSIRType.DbgType (t.type), DeclLine (t));
        ELSE
          (* VALUE, or READONLY scalar/proc-ref: spill to alloca so ADR works
             and the body can assign (VALUE) or take address (READONLY).
             The slot has the formal's own type and width, as locals'
             slots do (AddLocal); BindSlot and Load widen reads. *)
          VAR allocType := mt;
              storeVal  := paramVal;
          BEGIN
            VAR slot := MSIR.BuildAlloca (b,
                          Value.GlobalName(t, dots:=FALSE, with_module:=FALSE) & ".slot",
                          allocType);
            BEGIN
              MSIR.SetAllocaDbg (slot, MSIRType.DbgType (t.type), i + 1, DeclLine (t));
              MSIR.BuildStore (b, storeVal, slot);
              BindSlot (t, slot, allocType);
            END;
          END;
        END;
        RETURN;
      END;
    END;
  END BindFormal;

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
PROCEDURE SetAlignment (t: T;  align: INTEGER) =
  BEGIN
    t.alias_align := align;
  END SetAlignment;

(* EXPORTED *)
PROCEDURE Alignment (t: T): INTEGER =
  BEGIN
    RETURN t.alias_align;
  END Alignment;

(* EXPORTED *)
PROCEDURE StorageType (t: T): Type.T =
  BEGIN
    RETURN DeclType (t);  (* as it is declared to a back end *)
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
  VAR info: Type.Info;  refType: Type.T;  type: Type.T := NIL;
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
    t.qualName := Value.GlobalName(t);
    t.checked := TRUE; (* the trace's call names t *)
    CheckTrace (t.trace, cs);
  END Check;

(* EXPORTED *)
PROCEDURE CheckInit (t: T;  VAR cs: Value.CheckState) =
  VAR
    dfault: Expr.T;  min, max: Target.Int;  info: Type.Info;  type: Type.T;
    save := Scanner.offset;
  BEGIN
    IF t.initChecked THEN RETURN END;
    t.initChecked := TRUE;
    Scanner.offset := t.origin;
    type := Type.CheckInfo (TypeOf (t), info);
    IF NOT t.packed_rep AND NOT Type.IsStructured (type) THEN
      EVAL Type.CheckInfo (t.repType, info); (* as in Check *)
    END;

    IF (t.external) THEN
      IF (t.initExpr # NIL) THEN
        Error.Msg ("<*EXTERNAL*> variables cannot be initialized.");
        Expr.TypeCheck (t.initExpr, cs);
        AssignStmt.Check (type, t.initExpr, cs);
      END;
    ELSIF (t.initExpr # NIL) THEN
      t.checkingInit := TRUE;
      Expr.TypeCheck (t.initExpr, cs);
      t.checkingInit := FALSE;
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

    Scanner.offset := save;
  END CheckInit;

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
    ELSIF OpenArrayType.Is (t.type) AND OpenArrayType.Is (initRepType) THEN
      (* Only a variable that is itself an open array is a dope.  A fixed
         array whose initial value is an open array constant
         (VAR a: ARRAY [0..2] OF TEXT := Names) has its own size: with a
         dope's it overlapped the next variable. *)
      size  := Target.Address.size
               + OpenArrayType.OpenDepth(initRepType) * Target.Integer.size;
      align := MAX (Target.Address.align, Target.Integer.align);
    ELSE
      size  := t.size;
      align := t.align;
    END;

    (* declare the actual variable *)
    t.offset := Module.Allocate (size, align, FALSE);
    t.allocated := TRUE;
  END AllocGlobalVarSpace;

PROCEDURE DeclType (t: T): Type.T =
(* The type t is declared to the back end with, and initialized as: the
   type it is represented as, which Check takes its size and memory type
   from.  For a scalar that is its type less any BITS FOR, unless t is an
   alias of a packed field or element; a structure is its own type.
   (Declared with the packed type, a local BITS 16 FOR [-100 .. 100] was
   to the C back end a variable of sixteen bits that the code stored and
   loaded as eight.  Initialized as the packed type, a variable BITS 20
   FOR [0 .. 16_FFFFF] was stored as twenty bits of its thirty-two and
   loaded as all of them: on a big-endian target the twenty are the
   high-order bits, and 54 read 221184; on any target a negative value of
   a signed type was not extended into the rest.) *)
  BEGIN
    IF t.packed_rep OR Type.IsStructured (t.type) THEN RETURN t.type END;
    RETURN RepTypeOf (t);
  END DeclType;

(* Externally dispatched-to: what declaring t records -- its types' link
   notes, an indirect's type for WebInfo, and that a zeroed global needs
   no initialization; TRUE: its uses need a version stamp *)
PROCEDURE Declare (t: T): BOOLEAN =
  VAR declType := DeclType (t);
  BEGIN
    Type.Compile (t.type);
    Type.Compile (declType);
    IF (t.indirect) THEN
      EVAL WebInfo.Declare_indirect (Type.GlobalUID (declType));
    END;

    (* declare the actual variable *)
    IF (t.external) THEN
      Module.DeferDeclaration (NEW (ExternDecl, var := t));

    ELSIF (t.imported) THEN
      Module.DeferDeclaration (NEW (ImportDecl, var := t));

    ELSIF (t.global) THEN
      IF (t.initZero) THEN t.initDone := TRUE END;
      Module.DeferDeclaration (NEW (GlobalDecl, var := t));

    ELSIF (t.formal # NIL) THEN
      (* a parameter: bound where its procedure's body begins; nothing for
         one of a procedure with no body here *)
      EVAL Procedure.DeferDeclaration (t.scope, NEW (FormalDecl, var := t));

    ELSIF (t.size < 0) THEN
      (* it's an open array local introduced by a WITH statement, which
         binds it to the array *)

    ELSIF NOT Procedure.DeferDeclaration (t.scope, NEW (LocalDecl, var := t)) THEN
      (* a local of a statement's scope, in the body being compiled *)
      EVAL AddLocal (t, MSIRBuilder.CurrentBlock ());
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
    constInitExpr : Expr.T;
    initInfo : Type.Info;
  BEGIN
    IF t.external OR t.imported THEN RETURN END;
    IF NOT t.initStatic AND NOT t.global THEN RETURN END;

    IF t.initStatic AND NOT t.initAllocated THEN
      (* Allocate space in the global constant area for the initial value. *)
      constInitExpr := Expr.ConstValue (t.initExpr);
      <* ASSERT constInitExpr # NIL *>
      IF (t.indirect) THEN
        EVAL WebInfo.Declare_indirect (Type.GlobalUID (t.type));
        initSize  := Target.Address.size;
        initAlign := Target.Address.align;
      ELSE
        initRepType := Expr.RepTypeOf (constInitExpr);
        EVAL Type.CheckInfo (initRepType, initInfo);
        initDepth := OpenArrayType.OpenDepth (initRepType);

        IF initDepth > 0 THEN (* initial value is an open array *)
          (* Allocate space for the dope only. *)
          initSize := Target.Address.pack + initDepth * Target.Integer.pack;
          initAlign := MAX (Target.Address.align, Target.Integer.align);
        ELSE
          initSize  := initInfo.size;
          initAlign := initInfo.alignment;
        END;
      END;
(* TODO: Eliminate duplicate copies of same value, including reused,
         named constant. *)
      t.initValOffset
        := Module.Allocate (initSize, initAlign, TRUE);
      t.initAllocated := TRUE;
    END;

    IF (t.global) THEN
      (* Try to statically initialize directly in the global variable area. *)
      <*ASSERT t.allocated*>
      constInitExpr := NIL;
      IF (t.initExpr # NIL) AND (NOT t.initDone) AND (NOT t.initStatic) THEN
        constInitExpr := Expr.ConstValue (t.initExpr);
      END;
      IF (constInitExpr # NIL) THEN
        IF NOT Expr.UseCanSucceed (t.initExpr) THEN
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
  
(*--------------------------------------------------- MSIR initialization *)

(* lang_init, where Scope.InitValues reaches t inside a procedure:
   the language-defined initial value, in the slot t's declaration made,
   unless a user initializer will supply one. *)
PROCEDURE LangInit (t: T) =
  VAR addr: MSIR.Value;
  BEGIN
    IF NOT MSIRBuilder.InProc () THEN RETURN END;
    IF t.imported OR t.external THEN
      t.initDone := TRUE;
    ELSIF (t.formal # NIL) OR (t.indirect AND NOT t.global) THEN
      (* a formal, or a WITH alias: initialized already, so trace it now *)
      Tracer.Schedule (t.trace);
      t.initDone := TRUE;
    END;
    (* done: at its declaration (a global whose static storage or constant
       initializer is its value, ...), above, or by UserInit *)
    IF t.initDone THEN RETURN END;
    IF NOT t.global AND NOT MSIRBuilder.IsBound (t.cg_var) THEN
      (* no slot: only a type MSIR cannot hold gets none (AddLocal) *)
      <*ASSERT MSIRType.Translate (StorageType (t)) = NIL*>
      RETURN;
    END;
    IF t.global AND DefersDefault (t)
       AND Type.InitCost (t.type, FALSE) > 0 THEN
      (* as a local's, in AddLocal *)
      t.initPending := TRUE;
    END;
    IF ((t.initExpr = NIL) OR t.up_level)
       AND Type.InitCost (t.type, FALSE) > 0 THEN
      addr := MSIRBuilder.LoadAddr (t.cg_var);
      IF addr # NIL THEN
        Type.InitValue (StorageType (t), addr, 0, FALSE);
      END;
    END;
    (* no user initializer: trace the language-defined value now *)
    IF t.initExpr = NIL THEN Tracer.Schedule (t.trace) END;
  END LangInit;

(* user_init, where Scope.InitValues reaches t inside a procedure:
   store the user's initializer. *)
PROCEDURE UserInit (t: T) =
  VAR addr: MSIR.Value;
  BEGIN
    IF NOT MSIRBuilder.InProc () THEN RETURN END;
    IF (t.initExpr = NIL) OR t.initDone OR t.imported THEN RETURN END;
    t.initDone := TRUE;
    (* the initializer is at the variable's declaration: a debugger steps
       through the declarations in order, not between the procedure's line
       and its VAR's *)
    WITH line = DeclLine (t) DO
      IF line > 0 THEN MSIR.SetCurrentSrcLine (line) END;
    END;
    IF t.initPending AND t.initReadsSelf THEN
      (* Its own initializer reads it, as in "VAR f: [2..4] := f": store
         the default first, as master's UserInit does. *)
      ForceInit (t);
    END;
    Tracer.Schedule (t.trace);  (* emitted after the scope's initializers *)
    addr := MSIRBuilder.LoadAddr (t.cg_var);
    IF addr = NIL THEN RETURN END;
    IF t.initZero THEN
      (* the slot's own type (i64 for ordinals); globals start zeroed *)
      t.initPending := FALSE;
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
    ELSIF t.initAllocated AND NOT t.global
          AND OpenArrayType.Is (Type.Base (Expr.TypeOf (t.initExpr))) THEN
      (* an open array constant for a fixed array: its elements *)
      StoreInit (t, addr, Expr.Compile (t.initExpr));
    ELSIF t.initAllocated THEN
      (* memcpy from the initializer's lvalue; some value-typed constants
         (multi-word sets) have none, so compile the value instead.  That
         also emits the runtime fault of an initializer carrying one. *)
      IF NOT t.global THEN
        VAR lval      := Expr.CompileLValue (t.initExpr);
            byteCount := t.size DIV Target.Char.size;
        BEGIN
          IF lval # NIL AND byteCount > 0 THEN
            t.initPending := FALSE;
            MSIRBuilder.EmitMemcpy (addr, lval, byteCount,
                                    MSIRType.CopyUnit (t.type));
          ELSIF lval = NIL
                AND MSIR.Kind (MSIR.ValueType (addr)) # MSIR.TypeKind.GcSlot THEN
            StoreInit (t, addr, AssignStmt.EmitRTCheck (
                         t.type, t.initExpr, Expr.Compile (t.initExpr)));
          END;
        END;
      END;
    ELSE
      StoreInit (t, addr, AssignStmt.EmitRTCheck (
                         t.type, t.initExpr, Expr.Compile (t.initExpr)));
    END;
    (* no store above: the deferred default after all *)
    ForceInit (t);
  END UserInit;

(* The map for the read barrier on t's elements copied from its initializer,
   or NIL if they need none. *)
PROCEDURE InitMap (t: T): MSIR.GcMapBytes =
  BEGIN
    IF t.initExpr # NIL AND NOT Expr.CopyNeedsBarrier (t.initExpr) THEN
      RETURN NIL;
    END;
    RETURN MSIRType.BlockMap (t.type);
  END InitMap;

(* Store initVal, the value of t's initializer, at t's slot addr. *)
PROCEDURE StoreInit (t: T;  addr, initVal: MSIR.Value) =
  BEGIN
    IF initVal = NIL THEN RETURN END;
    t.initPending := FALSE;
    IF t.initExpr # NIL AND ArrayType.Is (Type.Base (t.type)) THEN
      (* an open array for a fixed array variable: its shape, as an
         assignment's *)
      AssignStmt.EmitShapeChecks (t.type, t.initExpr, NIL, initVal);
    END;
    IF t.initExpr # NIL
      AND ArrayType.LayoutsDiffer (t.type, Expr.TypeOf (t.initExpr)) THEN
      AssignStmt.CopyPadded (t.type, Expr.TypeOf (t.initExpr), addr, initVal);
    ELSIF MSIR.Kind (MSIR.ValueType (addr)) = MSIR.TypeKind.GcSlot THEN
      MSIR.BuildGcStore (MSIRBuilder.CurrentBlock (), addr, initVal);
    ELSIF NOT MSIRBuilder.OpenArrayToFixedStore (addr, initVal,
                                                 MSIRType.ByteSize (t.type),
                                                 MSIRType.CopyUnit (t.type),
                                                 InitMap (t)) THEN
      (* Fit the value to the slot, extending by the value's own sign. *)
      VAR blk := MSIRBuilder.CurrentBlock ();
      BEGIN
        MSIR.BuildStore (blk, MSIRBuilder.CoerceToMSIR (
                           blk, initVal, MSIR.EltType (MSIR.ValueType (addr))),
                         addr);
      END;
    END;
  END StoreInit;

(* EXPORTED *)
PROCEDURE CopyOpenArray (ref: Type.T;  READONLY dims: ARRAY OF MSIR.Value;
                         src, bytes: MSIR.Value;  unit: INTEGER): MSIR.Value =
  (* An `openarray.new` (D34) of the actual's shape, then a copy of its
     elements. *)
  VAR
    ptrT := MSIR.TPtr (MSIR.TVoid ());
    b    : MSIR.Block;
    cell, dope, data: MSIR.Value;
  BEGIN
    cell := MSIRBuilder.TypeLinkValueForRefArray (Type.GlobalUID (ref));
    IF cell = NIL THEN RETURN NIL END;
    dope := MSIR.BuildOpenArrayNew (MSIRBuilder.CurrentBlock (), "", cell,
                                    TRUE, Type.GlobalUID (ref), dims, ptrT);
    b := MSIRBuilder.CurrentBlock ();
    data := MSIR.BuildLoad (b, "", ptrT, MSIRBuilder.BuildPtrByteOff (b, "", dope, 0));
    MSIRBuilder.EmitMemcpyDyn (data, src, bytes, unit);
    RETURN dope;
  END CopyOpenArray;

(* EXPORTED *)

(* EXPORTED *)
PROCEDURE GenGlobalMap (s: Scope.T): MSIR.GcMapBytes =
  (* The garbage collector's map of the scope's traced globals, as bytes
     for MSIRToM3CG and MSIRToLLVM to place in RT0.ModuleInfo's gc_map and
     var_map.  Indirect (standalone-storage) globals are covered through
     the pointer slot at t.offset (PushPtr, walk the backing storage,
     Return), which the global constructor sets to the backing address. *)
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
      THEN RETURN TipeMap.Finish ();
      ELSE RETURN NIL;
    END;
  END GenGlobalMap;

(* EXPORTED *)
PROCEDURE NeedGlobalInit (t: T): BOOLEAN =
  BEGIN
    RETURN (NOT t.initDone) AND (NOT t.external);
  END NeedGlobalInit;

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
                   apply := DoTrace;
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
    EVAL Expr.Compile (x.call);
  END DoTrace;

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
