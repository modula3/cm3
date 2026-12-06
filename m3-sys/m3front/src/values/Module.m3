(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Module.m3                                             *)
(* Last modified on Wed Apr 12 08:36:02 PDT 1995 by kalsow     *)
(*      modified on Tue May 25 10:53:07 PDT 1993 by muller     *)

UNSAFE MODULE Module;

IMPORT M3, M3ID, CG, Value, ValueRep, Scope, Stmt, Error, ESet,  External;
IMPORT Variable, Type, Procedure, Ident, M3Buf, BlockStmt, Int;
IMPORT Host, Token, Revelation, Coverage, Decl, Scanner, WebInfo;
IMPORT ProcBody, Target, M3RT, Marker, File, Tracer, Wr;
IMPORT Jmpbufs;
IMPORT MSIR, MSIREmit, MSIRBuilder, Text, Constant;

FROM Scanner IMPORT GetToken, Fail, Match, MatchID, cur;

TYPE
  DataSeg = RECORD
    size : INTEGER;
    seg  : CG.Var;
  END;

REVEAL
  T = Value.T BRANDED "Module.T" OBJECT
        safe        : BOOLEAN;
        interface   : BOOLEAN;
        external    : BOOLEAN;
        has_errors  : BOOLEAN;
        genericBase : M3ID.T;
        genericFile : TEXT;
        externals   : External.Set;
        importScope : Scope.T;
        localScope  : Scope.T;
        revelations : Revelation.Set;
        block       : Stmt.T;
        body        : InitBody;
        counter     : ARRAY [0..4] OF CHAR;
        fails       : ESet.T;
        body_origin : INTEGER;
        end_origin  : INTEGER;  (* the body's END, for its fall-through return *)
        visit_age   : INTEGER;
        compile_age : INTEGER;
        globals     : ARRAY BOOLEAN (*const*) OF DataSeg;
        import_offs : INTEGER;
        last_import : INTEGER;
        data_name   : TEXT;
        trace       : Tracer.T;
        type_info   : Type.ModuleInfo;
        value_info  : Value.T;
        lazyAligned : BOOLEAN;
        containsLazyAlignments: BOOLEAN;
        jmpbuf_size  : CG.Var  := NIL;
        alloca       : CG.Proc := NIL;
        setjmp       : CG.Proc := NIL;
        jmpbufs      : Jmpbufs.Proc;
      OVERRIDES
        typeCheck   := TypeCheckMethod;
        set_globals := ValueRep.NoInit;
        load        := ValueRep.NoLoader;
        declare     := ValueRep.Never;
        const_init  := ValueRep.NoInit;
        need_init   := ValueRep.Never;
        lang_init   := ValueRep.NoInit;
        user_init   := ValueRep.NoInit;
        toExpr      := ValueRep.NoExpr;
        toType      := ValueRep.NoType;
        typeOf      := ValueRep.TypeVoid;
        repTypeOf   := ValueRep.TypeVoid;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := FPType;
      END;

TYPE
  InitBody = ProcBody.T OBJECT
    self: T;
    arg: CG.Var := NIL;
  OVERRIDES
    gen_decl := EmitDecl;
    gen_body := EmitBody;
  END;

TYPE
  TK = Token.T;

VAR (* CONST *)
  n_builtins : CARDINAL := 0;
  builtins   : ARRAY [0..10] OF RECORD name: M3ID.T;  t: T;  END;

VAR
  curModule   : T := NIL;
  parseStack  : ARRAY [0..200] OF M3ID.T;
  parseDepth  := 0;
  error_buf   : M3Buf.T  := NIL; (* used to compose error messages *)
  visit_age   : INTEGER  := 0;
  visit_proc  : Visitor  := NIL;
  compile_age := 0;
  m3id_RT0_ModulePtr := 0; (* M3.Add ("RT0__ModulePtr") *)

CONST
  ModuleTypeUID = -1;  (* special CG.TypeUID used for all interface records *)

CONST
  InitialCounter = ARRAY [0..4] OF CHAR { '_', '0', '0', '0', '0' };

CONST
  GlobalDataPrefix = ARRAY (*t.interface*)BOOLEAN OF TEXT { "M_", "I_"   };
  MainBodySuffix   = ARRAY (*t.interface*)BOOLEAN OF TEXT { "_M3", "_I3" };
  UnitKindRW = ARRAY (*t.interface*)BOOLEAN OF TEXT { "MODULE ", "INTERFACE " };
  UnitKindText = ARRAY (*t.interface*)BOOLEAN OF TEXT { "module", "interface" };
  UnitKindSuffix = ARRAY (*t.interface*)BOOLEAN OF TEXT { ".mg", ".ig" };

PROCEDURE M3ID_RT0_ModulePtr (): M3ID.T =
VAR id := m3id_RT0_ModulePtr;
BEGIN
  IF id = 0 THEN
    id := M3ID.Add ("RT0__ModulePtr");
    m3id_RT0_ModulePtr := id;
  END;
  RETURN id;
END M3ID_RT0_ModulePtr;

PROCEDURE Reset () =
  BEGIN
    curModule := NIL;
    parseDepth := 0;
    INC (compile_age);
  END Reset;

PROCEDURE GetAlloca (t: T) : CG.Proc =
VAR new := FALSE;
BEGIN
   (* alloca must be special cased by backends to mean
     alloca, _alloca, chkstk, etc. *)
  IF t.alloca = NIL THEN
    t.alloca := CG.Import_procedure (M3ID.Add ("alloca"), 1, CG.Type.Addr,
                                     Target.DefaultCall, new);
    IF new THEN
      EVAL CG.Declare_param (M3ID.NoID, Target.Word.size, Target.Word.align,
                             Target.Word.cg_type, 0, in_memory := FALSE,
                             up_level := FALSE, f := CG.Never);
    END;
  END;
  RETURN t.alloca;
END GetAlloca;


PROCEDURE GetJmpbufSize (t: T): CG.Var =
BEGIN
  (* m3_jmpbuf_size is a "constant variable" initialized in
     C via:
        #include <setjmp.h>
        typedef const INTEGER const_INTEGER;
        extern const_INTEGER m3_jmpbuf_size = sizeof(jmp_buf);
     As an optimization, and to avoid any matters involving dynamically
     importing data on Win32, Uconstants is always statically linked.

     This isolates the front/middle end from the target.
  *)
  IF t.jmpbuf_size = NIL THEN
    t.jmpbuf_size := CG.Import_global (M3ID.Add ("m3_jmpbuf_size"),
                                       Target.Word.size, Target.Word.align,
                                       Target.Word.cg_type, 0, M3ID.Add ("const_INTEGER"));
  END;
  RETURN t.jmpbuf_size;
END GetJmpbufSize;

PROCEDURE GetSetjmp (t: T): CG.Proc =
VAR new := FALSE;
BEGIN
  (*    int setjmp(void* );
   * or int sigsetjmp(void*, int); *)
  IF t.setjmp = NIL THEN
    t.setjmp := CG.Import_procedure (M3ID.Add (Target.Setjmp), 1 + ORD(Target.Sigsetjmp),
                                     Target.Integer.cg_type,
                                     Target.DefaultCall, new);
    IF new THEN
      EVAL CG.Declare_param (M3ID.Add ("jmpbuf"), Target.Address.size,
                             Target.Address.align, CG.Type.Addr, 0,
                             in_memory := FALSE, up_level := FALSE,
                             f := CG.Never);
      IF Target.Sigsetjmp THEN
        EVAL CG.Declare_param (M3ID.Add ("save_mask"), Target.Int32.size, (* int *)
                               Target.Int32.align, CG.Type.Int32, 0,
                               in_memory := FALSE, up_level := FALSE,
                               f := CG.Never);
      END;
    END;
  END;
  RETURN t.setjmp;
END GetSetjmp;

PROCEDURE Create (name: M3ID.T): T =
  VAR t: T;
  BEGIN
    t := NEW (T);
    ValueRep.Init (t, name, Value.Class.Module);
    t.readonly    := TRUE;
    t.safe        := TRUE;
    t.interface   := TRUE;
    t.external    := FALSE;
    t.has_errors  := FALSE;
    t.genericBase := M3ID.NoID;
    t.genericFile := NIL;
    t.externals   := External.NewSet ();
    t.importScope := NIL;
    t.localScope  := NIL;
    t.block       := NIL;
    t.body        := NIL;
    t.revelations := Revelation.NewSet (t);
    t.fails       := NIL;
    t.data_name   := NIL;
    t.body_origin := Scanner.offset;
    t.end_origin  := Scanner.offset;
    t.visit_age   := 0;
    t.compile_age := compile_age;
    t.globals[FALSE].size := 0;
    t.globals[FALSE].seg  := NIL;
    t.globals[TRUE].size := 0;
    t.globals[TRUE].seg  := NIL;
    t.import_offs := -1;
    t.last_import := 0;
    t.trace       := NIL;
    t.type_info   := NIL;
    t.value_info  := NIL;
    t.counter     := InitialCounter;
    t.lazyAligned := FALSE;
    t.containsLazyAlignments := FALSE;
    RETURN t;
  END Create;

PROCEDURE Switch (new: T): T =
  VAR
    old        : T               := curModule;
    old_types  : Type.ModuleInfo := NIL;
    old_values : Value.T         := NIL;
    new_types  : Type.ModuleInfo := NIL;
    new_values : Value.T         := NIL;
  BEGIN
    IF (new # NIL) THEN
      new_types  := new.type_info;
      new_values := new.value_info;
    END;
    old_types  := Type.SetModule  (new_types);
    old_values := Value.SetModule (new_values);
    IF (old # NIL) THEN
      old.type_info  := old_types;
      old.value_info := old_values;
    END;
    curModule := new;
    RETURN old;
  END Switch;

PROCEDURE NewDefn (name: TEXT;  safe: BOOLEAN;  syms: Scope.T): T =
  VAR save, t: T;  zz: Scope.T;  yy: Revelation.Set;
  BEGIN
    t := Create (M3ID.Add (name));
    WITH z = builtins[n_builtins] DO z.name := t.name;  z.t := t; END;
    INC (n_builtins);
    t.safe := safe;
    save := Switch (t);
    yy := Revelation.Push (t.revelations);
    zz := Scope.Push (Scope.Initial);
      t.importScope := Scope.PushNew (TRUE, M3ID.NoID, module := TRUE);
        IF (syms # NIL) THEN
          t.localScope := syms;
        ELSE
          t.localScope := Scope.PushNew (TRUE, t.name, module := TRUE);
          Scope.PopNew ();
        END;
      Scope.PopNew ();
    Scope.Pop (zz);
    Revelation.Pop (yy);
    RecordInterface (t);
    EVAL Switch (save);
    RETURN t;
  END NewDefn;

PROCEDURE Parse (interfaceOnly : BOOLEAN := FALSE): T =
  VAR
    t, save: T;
    id: M3ID.T;
    n: INTEGER;
    genericReader: File.T;
    yy: Revelation.Set;
    topLevel := NOT interfaceOnly;
    n_errs, n_warns, n_initial_errs: INTEGER;
    cc: CG.CallingConvention;
    got_cc: BOOLEAN;
  BEGIN
    (* ETimer.Push (M3Timers.parse); *)
    Error.Count (n_initial_errs, n_warns);

    t := Create (M3ID.NoID);
    yy := Revelation.Push (t.revelations);
    save := Switch (t);

    IF (cur.token = TK.tEXTERNAL) THEN
      Decl.ParseExternalPragma (id, cc, got_cc);
      IF (id # M3ID.NoID) THEN
        Error.ID (id, "external module name ignored");
      END;
      t.external := TRUE;
    END;

    IF (cur.token = TK.tUNSAFE) THEN
      t.safe := FALSE;
      GetToken ();
    END;

    t.interface := (cur.token = TK.tINTERFACE);
    IF interfaceOnly THEN
      IF (cur.token = TK.tINTERFACE)
        THEN GetToken ();
        ELSE Fail ("missing INTERFACE keyword");
      END;
      t.interface := TRUE;
    ELSIF (cur.token = TK.tINTERFACE) OR (cur.token = TK.tMODULE) THEN
      GetToken ();
    ELSE Fail ("missing INTERFACE or MODULE keyword");
    END;

    IF t.external AND NOT t.interface THEN
      Error.Msg ("Only interfaces can be <*EXTERNAL*>");
    END;

    id := MatchID ();
    t.name := id;

    IF (t.interface) THEN
      RecordInterface (t);
      IF (topLevel) THEN EVAL PushInterface (id); INC (parseDepth) END;
    END;

    n := 0; (* In case we don't parse any export names. *)
    IF (cur.token = TK.tEXPORTS) THEN
      IF (t.interface) THEN
        Error.Msg ("EXPORTS clause not allowed in an interface");
        t.interface := FALSE;
      END;
      GetToken ();
      n := Ident.ParseList ();
      (* Leave the export names on the Ident stack for now. *)
    ELSIF (NOT t.interface) THEN
      External.NoteExport (t.externals, t.name);
    END;

    IF (cur.token = TK.tSEMI) THEN
      (* this is a simple module/interface, just fall through *)
      GetToken (); (* ; *)
    ELSIF (cur.token = TK.tEQUAL) THEN
      (* this is an instantiation of a generic module/interface *)
      GetToken (); (* = *)
      t.genericBase := PushGeneric (t, genericReader);
    ELSE Fail ("missing \';\' or \'=\', assuming \';\'");
    END;

    (* Now we know whether the generic was UNSAFE, so can process the exports. *)
    FOR i := 0 TO n - 1 DO
      External.NoteExport (t.externals, Ident.stack[Ident.top - n + i]);
    END;
    DEC (Ident.top, n);

    (* parse the imports *)
    External.ParseImports (t.externals, t);

    (* build my scopes and fill them! *)
    t.importScope := Scope.PushNew (TRUE, M3ID.NoID, module := TRUE);
      (* this scope must be created after the imports & exports are
         parsed so that their module scopes aren't nested inside this one. *)

      (* copy the imports and exports into my scope *)
      External.LoadImports (t.externals, t);

      (* open my private, local scope *)
      t.localScope := Scope.PushNew (TRUE, id, module := TRUE);

        WHILE (cur.token IN Token.DeclStart) DO
          Decl.Parse (t.interface, TRUE, t.fails);
        END;

        t.body_origin := Scanner.offset;
        IF (topLevel) THEN
          t.body := NEW (InitBody, self := t,
                         name := BinderName (t.name, t.interface));
          ProcBody.Push (t.body);
        END;
        IF (NOT t.interface) THEN
          Match (TK.tBEGIN);
          t.trace := BlockStmt.ParseTrace ();
          t.block := Stmt.Parse ();
          t.end_origin := Scanner.offset;  (* at END *)
        END;
        IF (topLevel) THEN
          ProcBody.Pop ();
        END;

        IF (t.genericBase # M3ID.NoID) THEN
          ParseFinalEndID (t, t.genericBase);
          Scanner.Pop ();
        END;
        Host.CloseFile (genericReader);
        ParseFinalEndID (t, t.name);

      Scope.PopNew (); (* localScope *)

    Scope.PopNew (); (* importScope *)
    Revelation.Pop (yy);
    IF (t.interface) AND (topLevel) THEN DEC (parseDepth) END;
    EVAL Switch (save);

    Error.Count (n_errs, n_warns);
    IF (n_errs > n_initial_errs) THEN t.has_errors := TRUE; END;

    (* ETimer.Pop (); *)
    RETURN t;
  END Parse;

PROCEDURE PushGeneric (t: T;  VAR rd: File.T): M3ID.T =
(* instantiate a call on a generic interface or module *)
  VAR
    genericName, id : M3ID.T;
    nActuals, aBase : INTEGER;
    nFormals, fBase : INTEGER;
    formal, actual  : M3ID.T;
    filename: TEXT;
    im: T;
    old_file := Scanner.offset;
    save: INTEGER;
    old_filename: TEXT;
  BEGIN
    Scanner.Here (old_filename, save);

    genericName := MatchID ();
    IF (genericName = M3ID.NoID) THEN RETURN genericName END;

    (* parse the list of actuals *)
    nActuals := ParseGenericArgs ();

    (* open the external file *)
    rd := Host.OpenUnit (genericName, t.interface, TRUE, filename);
    IF (rd = NIL) THEN
      Error.ID (genericName, "unable to find generic");
      RETURN M3ID.NoID;
    END;

    (* build a synthetic file name & start reading *)
    filename := old_filename & " => " & filename;
    Scanner.Push (filename, rd, is_main := Scanner.in_main);
    t.genericFile := filename;

    (* Is the generic UNSAFE? *)
    IF cur.token = TK.tUNSAFE THEN
      t.safe := FALSE; (* Then so is the instantiation. *)
      GetToken ();
    END;

    (* make sure we got what we wanted *)
    Match (TK.tGENERIC);
    IF (t.interface)
      THEN Match (TK.tINTERFACE);
      ELSE Match (TK.tMODULE);
    END;

    (* get the generic's name *)
    id := MatchID ();
    IF (id # M3ID.NoID) THEN
      IF (id # genericName) THEN
        Error.Msg 
          ("Instantiated " & UnitKindText[t.interface] & " in file \"" &
           M3ID.ToText(genericName) & UnitKindSuffix[t.interface] &
           "\" has wrong name: \"" & M3ID.ToText(id) & "\"");
        genericName := id;
      END;
    END;

    (* parse the list of formals *)
    nFormals := ParseGenericArgs ();
    Match (TK.tSEMI);

    (* finally, generate the rewriting *)
    IF (nActuals # nFormals) THEN
      save := Scanner.offset;
      Scanner.offset := old_file;
      Error.Msg ("number of actuals doesn\'t match number of generic formals");
      Scanner.offset := save;
    END;
    fBase := Ident.top - nFormals;
    aBase := fBase - nActuals;
    FOR i := 0 TO MAX (nActuals, nFormals)-1 DO
      IF (i < nFormals)
       THEN formal := Ident.stack[fBase + i];
       ELSE formal := Ident.stack[aBase + i]; (* use the actual instead *)
      END;
      IF (i < nActuals)
       THEN actual := Ident.stack[aBase + i];
       ELSE actual := formal; (* use the actual instead *)
      END;
      im := LookUp (actual, internal := FALSE);
      External.NoteImport (t.externals, im, formal);
    END;
    DEC (Ident.top, nActuals + nFormals);

    RETURN genericName;
  END PushGeneric;

PROCEDURE ParseGenericArgs (): INTEGER =
  VAR n := 0;
  BEGIN
    Match (TK.tLPAREN);
    IF (cur.token = TK.tIDENT) THEN
      n := Ident.ParseList ();
    END;
    Match (TK.tRPAREN);
    RETURN n;
  END ParseGenericArgs;

PROCEDURE ParseFinalEndID (t: T; goal: M3ID.T) =
  VAR id: M3ID.T;
  BEGIN
    Match (TK.tEND);
    id := MatchID ();
    IF (goal # id) THEN
      Error.Msg ("Initial " & UnitKindText[t.interface] & " name \"" & 
                 M3ID.ToText(goal) & "\" is not matched by final name \"" & 
                 M3ID.ToText(id) & "\"" );
    END;
    Match (TK.tDOT);
    IF (cur.token # TK.tEOF) THEN
      Fail ("extra tokens ignored");
    END;
  END ParseFinalEndID;

PROCEDURE PushInterface (name: M3ID.T): BOOLEAN =
  VAR i: INTEGER;
  BEGIN
    (* check for a cycle in the active imports *)
    parseStack [parseDepth] := name;
    i := 0;  WHILE (parseStack[i] # name) DO INC (i) END;
    IF (i = parseDepth) THEN RETURN TRUE END;

    IF (error_buf = NIL) THEN error_buf := M3Buf.New (); END;
    M3ID.Put (error_buf, name);
    FOR j := i+1 TO parseDepth DO
      M3Buf.PutText (error_buf, " -> ");
      M3ID.Put      (error_buf, parseStack [j]);
    END;
    Error.Txt (M3Buf.ToText (error_buf), "circular imports");
    RETURN FALSE;
  END PushInterface;

PROCEDURE LookUp (name: M3ID.T;  internal: BOOLEAN): T =
  (* find and return the named interface module *)
  VAR
    t: T;
    save: INTEGER;
    filename: TEXT;
    cs := M3.OuterCheckState;
    rd: File.T;
  BEGIN
    IF NOT internal THEN
      IF NOT PushInterface (name) THEN RETURN NIL END;
    END;

    t := Host.env.find_ast (name);
    IF (t # NIL) THEN
      IF (t.has_errors) THEN
        Error.ID (name, "imported interface contains errors");
      END;
      MakeCurrent (t);
    ELSE
      (* open the external file & parse the interface*)
      rd := Host.OpenUnit (name, TRUE, FALSE, filename);
      IF (rd = NIL) THEN
        Error.ID (name, "unable to find interface");
        RETURN NIL;
      END;

      Scanner.Push (filename, rd, is_main := FALSE);
      INC (parseDepth);
      t := Parse (TRUE);
      DEC (parseDepth);
      Scanner.Pop ();
      Host.CloseFile (rd);
      rd := NIL;

      (* make sure we got what we wanted *)
      IF (t = NIL) THEN
        Error.ID (name, "imported object is not an interface");
        RETURN NIL;
      END;
      IF (t.name # name) THEN
        save := Scanner.offset;
        Scanner.offset := t.origin;
        Error.ID (name, "imported interface has wrong name");
        Scanner.offset := save;
        RETURN NIL;
      END;
      IF (NOT t.interface) THEN
        save := Scanner.offset;
        Scanner.offset := t.origin;
        Error.ID (name, "imported unit is not an interface");
        Scanner.offset := save;
        RETURN NIL;
      END;
      RecordInterface (t);
      Value.TypeCheck (t, cs);
    END;
    IF (curModule # NIL) AND (curModule.safe)
      AND (NOT t.safe) AND (NOT internal) THEN
      Error.ID (name, "cannot import an unsafe interface in a safe module");
    END;
    RETURN t;
  END LookUp;

PROCEDURE MakeCurrent (t: T) =
  BEGIN
    IF (t # NIL) AND (t.compile_age < compile_age) THEN
      t.compile_age := compile_age;
      t.globals[FALSE].seg := NIL;
      t.globals[TRUE].seg  := NIL;
      t.import_offs := -1;
      t.last_import := 0;
      t.used        := FALSE;
      t.imported    := TRUE;
      t.exported    := FALSE;
      Value.Reuse (t.value_info);
      Revelation.Reuse (t.revelations);
      External.Visit (t.externals, MakeCurrent);
    END;
  END MakeCurrent;

PROCEDURE RecordInterface (t: T) =
  (* we must be careful not to overwrite the cached values of
     the builtin interfaces (e.g. Word), because the versions generated
     from source don't have the special procedure methods needed
     for code generation and constant evaluation. *)
  BEGIN
    IF (t = NIL) OR (t.name = M3ID.NoID) THEN RETURN END;
    FOR i := 0 TO n_builtins-1 DO
      WITH z = builtins[i] DO
        IF (z.name = t.name) AND (t # z.t) THEN RETURN END;
      END;
    END;
    Host.env.note_ast (t.name, t);
  END RecordInterface;

PROCEDURE ImportRevelations (t: T;  source: Value.T) =
  BEGIN
    Revelation.Inherit (t.revelations, source);
  END ImportRevelations;

PROCEDURE TypeCheckMethod (t: T;  VAR cs: Value.CheckState) =
  BEGIN
    TypeCheck (t, FALSE, cs);
  END TypeCheckMethod;

PROCEDURE TypeCheck (t: T;  main: BOOLEAN;  VAR cs: Value.CheckState) =
  VAR
    save: T;
    yy: Revelation.Set;
    z1, z2: Scope.T;
    save_main: BOOLEAN;
    n_errs, n_warns, n_initial_errs: INTEGER;
  BEGIN
    IF (t.checked) THEN RETURN END;
    (* ETimer.Push (M3Timers.check); *)
    Error.Count (n_initial_errs, n_warns);

    save := Switch (t);
    save_main := Scanner.in_main;
    Scanner.in_main := main;
    yy := Revelation.Push (t.revelations);
    SoftPush (t.importScope, z1);
      Scope.TypeCheck (t.importScope, cs);
      SoftPush (t.localScope, z2);
        ESet.TypeCheck (t.fails);
        ESet.Push (cs, NIL, t.fails, stop := TRUE);

          Revelation.TypeCheck (t.revelations);
          Scope.TypeCheck (t.localScope, cs);
          IF (NOT t.interface) THEN
            t.jmpbufs := Jmpbufs.CheckProcPush (cs.jmpbufs, 0);
            BlockStmt.CheckTrace (t.trace, cs);
            Stmt.TypeCheck (t.block, cs);
            Jmpbufs.CheckProcPop (cs.jmpbufs, t.jmpbufs);
          END;

        ESet.Pop (cs, NIL, t.fails, stop := TRUE);
      SoftPop (t.localScope, z2);
    SoftPop (t.importScope, z1);
    Revelation.Pop (yy);
    CheckDuplicates (t);
    IF (main) THEN
      NoteVisibility (t);
      Scope.WarnUnused (t.importScope);
      Scope.WarnUnused (t.localScope);
    END;

    Error.Count (n_errs, n_warns);
    IF (n_errs > n_initial_errs) THEN t.has_errors := TRUE; END;

    SetGlobals (t);
    Scanner.in_main := save_main;
    EVAL Switch (save);

    Error.Count (n_errs, n_warns);
    IF (n_errs > n_initial_errs) THEN t.has_errors := TRUE; END;
    (* ETimer.Pop (); *)

    (* This is a horrible hack!  Since we want to call Module.TypeCheck
       with "main:=TRUE" directly from M3Compiler.Compile, we bypass
       the normal flag setting done by Value.TypeCheck. *)
    t.checkDepth := 0;
    t.checked := TRUE;
  END TypeCheck;

PROCEDURE SoftPush (s: Scope.T;  VAR tmp: Scope.T) =
  (* the scopes may be NIL when there's illegal cycles in the import graph *)
  BEGIN
    IF (s # NIL) THEN  tmp := Scope.Push (s)  END;
  END SoftPush;

PROCEDURE SoftPop (s: Scope.T;  tmp: Scope.T) =
  BEGIN
    IF (s # NIL) THEN Scope.Pop (tmp)  END;
  END SoftPop;

PROCEDURE SetGlobals (t: T) =
  (* Interface record offsets are allocated here.  We don't
     allocate them during typechecking, since the order is
     unpredictable.  Here, the offsets are allocated to
     objects in the order that they appear in the source. *)
  VAR v := Scope.ToList (t.localScope);
  BEGIN
    IF (t.has_errors) THEN (*don't bother *) RETURN END;
    IF (Host.verbose) OR (Host.load_map AND Scanner.in_main) THEN
      Out (TRUE, Wr.EOL, Wr.EOL, " global constants for ");
      Out (TRUE, DataName (t), Wr.EOL);
      Out (FALSE, Wr.EOL, Wr.EOL, " global data allocation for ");
      Out (FALSE, DataName (t), Wr.EOL);
    END;
    IF (t.globals[FALSE].size = 0) THEN
      EVAL Allocate (M3RT.MI_SIZE, Target.Address.align, FALSE, "*module info*");
    END;
    Type.BeginSetGlobals ();
    WHILE (v # NIL) DO
      Type.SetGlobals (v.origin);
      Value.SetGlobals (v);  v := v.next;
    END;
    Type.SetGlobals (LAST (INTEGER));
  END SetGlobals;

PROCEDURE Allocate (size, align: INTEGER;  is_const : BOOLEAN;
                    tag: TEXT := NIL;  id := M3ID.NoID): INTEGER =
  VAR offset: INTEGER;
  BEGIN
    align  := MAX (align, Target.Byte);
    align  := (align + Target.Byte - 1) DIV Target.Byte * Target.Byte;
    size   := (size  + Target.Byte - 1) DIV Target.Byte * Target.Byte;
    offset := (curModule.globals[is_const].size + align - 1) DIV align * align;
    curModule.globals[is_const].size := offset + size;

    IF (Host.verbose) OR (Host.load_map AND Scanner.in_main) THEN
      OutI (offset DIV Target.Byte, 6, is_const);
      OutI (size   DIV Target.Byte, 6, is_const);
      OutI (align  DIV Target.Byte, 3, is_const);
      Out  (is_const, "  ", tag);
      IF (id # M3ID.NoID) THEN M3ID.Put (load_map[is_const], id); END;
      Out  (is_const, Wr.EOL);
    END;

    RETURN offset;
  END Allocate;

VAR load_map := ARRAY BOOLEAN (*is_const*) OF M3Buf.T { NIL, NIL };
CONST Pads = ARRAY [0..5] OF TEXT { "", " ", "  ", "   ", "    ", "     " };

PROCEDURE InitLoadMap () =
  BEGIN
    IF (load_map[FALSE] = NIL) THEN
      load_map[FALSE] := M3Buf.New ();
      load_map[TRUE]  := M3Buf.New ();
    END;
  END InitLoadMap;

PROCEDURE OutI (n, width: INTEGER;  is_const: BOOLEAN) =
  VAR x := 10;  pad := width - 1;
  BEGIN
    IF (load_map[FALSE] = NIL) THEN InitLoadMap (); END;
    WHILE (pad > 0) AND (n >= x) DO DEC (pad); x := 10*x; END;
    IF (pad > 0) THEN M3Buf.PutText (load_map[is_const], Pads[pad]) END;
    M3Buf.PutInt (load_map[is_const], n);
  END OutI;

PROCEDURE Out (is_const: BOOLEAN;  a, b, c, d: TEXT := NIL) =
  BEGIN
    IF (load_map[FALSE] = NIL) THEN InitLoadMap (); END;
    IF (a # NIL) THEN M3Buf.PutText (load_map[is_const], a) END;
    IF (b # NIL) THEN M3Buf.PutText (load_map[is_const], b) END;
    IF (c # NIL) THEN M3Buf.PutText (load_map[is_const], c) END;
    IF (d # NIL) THEN M3Buf.PutText (load_map[is_const], d) END;
  END Out;

PROCEDURE CheckDuplicates (t: T) =
  VAR
    v, v2 : Value.T;
    save  := Scanner.offset;
  BEGIN
    M3ID.AdvanceMarks ();

    (* mark all the imports *)
    v := Scope.ToList (t.importScope);
    WHILE (v # NIL) DO
      EVAL M3ID.SetMark (v.name);
      v := v.next;
    END;

    (* check for anything already marked in the local scope *)
    v := Scope.ToList (t.localScope);
    WHILE (v # NIL) DO
      IF M3ID.SetMark (v.name) THEN
        v2 := Scope.LookUp (t.importScope, v.name, strict := TRUE);
        IF (v2 # NIL) THEN
          (* possible duplicate *)
          IF (NOT External.IsExportable (v2))
            OR (Value.ClassOf (v)  # Value.Class.Procedure)
            OR (Value.ClassOf (v2) # Value.Class.Procedure) THEN
            Scanner.offset := v.origin;
            Error.ID (v.name, "symbol redefined");
          ELSE
            Procedure.NoteExport (v, v2);
            External.Redirect (v2, v);
          END;
        END;
      END;
      v := v.next;
    END;

    Scanner.offset := save;
  END CheckDuplicates;

PROCEDURE NoteVisibility (t: T) =
  VAR v := Scope.ToList (t.localScope);
  BEGIN
    WHILE (v # NIL) DO
      CASE Value.ClassOf (v) OF
      | Value.Class.Module,
        Value.Class.Error =>
          (* no change of import/export status *)
      | Value.Class.Expr,
        Value.Class.Var,
        Value.Class.Type,
        Value.Class.Exception =>
          IF (t.interface) THEN
            <*ASSERT NOT v.imported*>
            v.exported := TRUE;
            v.exportable := TRUE;
          (* ELSE no change of import/export status *)
          END;
      | Value.Class.Procedure =>
          <*ASSERT NOT v.imported*>
          IF (t.interface) THEN
            v.used     := TRUE; (* force a version stamp *)
            v.exported := TRUE;
            v.imported := FALSE;
            (*****
            v.exported := v.external;
            v.imported := NOT v.exported;
            ****)
            v.exportable := TRUE;
          END;
      | Value.Class.Field,
        Value.Class.Method,
        Value.Class.Formal =>
          <* ASSERT FALSE *>
      END;
      v := v.next;
    END;
  END NoteVisibility;

PROCEDURE IsSafe (): BOOLEAN =
  BEGIN
    RETURN (curModule = NIL) OR (curModule.safe);
  END IsSafe;

PROCEDURE IsInterface (): BOOLEAN =
  BEGIN
    RETURN (curModule = NIL) OR (curModule.interface);
  END IsInterface;

PROCEDURE IsExternal (): BOOLEAN =
  BEGIN
    RETURN (curModule # NIL) AND (curModule.external);
  END IsExternal;

PROCEDURE LazyAlignmentOn (): BOOLEAN =
  BEGIN
    RETURN curModule # NIL AND curModule.lazyAligned;
  END LazyAlignmentOn;

PROCEDURE SetLazyAlignment (on: BOOLEAN) =
  BEGIN
    IF curModule # NIL THEN
      curModule.lazyAligned := on;
      IF on THEN
        curModule.containsLazyAlignments := TRUE;
      END;
    END;
  END SetLazyAlignment;

PROCEDURE ExportScope (t: T): Scope.T =
  BEGIN
    IF (t = NIL)
      THEN RETURN NIL;
      ELSE RETURN t.localScope;
    END;
  END ExportScope;

PROCEDURE Compile (t: T) =
  VAR save: T;  zz: Scope.T;  yy: Revelation.Set;
  BEGIN
    (* ETimer.Push (M3Timers.emit); *)
    Target.Allow_packed_byte_aligned := t.containsLazyAlignments;
    save := Switch (t);
    Scanner.offset := t.origin;
    yy := Revelation.Push (t.revelations);
    zz := Scope.Push (t.localScope);
      WebInfo.Reset ();
      CG.Begin_unit ();
      MSIREmit.BeginUnit (t.name, t.interface);
      CG.Widechar_size (Target.WideCharSize());
      CG.Gen_location (t.origin);
      Host.env.note_unit (t.name, t.interface);
      DeclareGlobalData (t);
      IF (t.body # NIL) THEN EmitDecl (t.body); END;
      Type.CompileAll ();
      IF (t.interface)
        THEN CompileInterface (t);
        ELSE CompileModule (t);
      END;
      IF (load_map[FALSE] # NIL) THEN
        CG.Comment (-1, FALSE, "load map", Wr.EOL,
                    M3Buf.ToText (load_map[FALSE]),
                    M3Buf.ToText (load_map[TRUE]));
        load_map[FALSE] := NIL;
        load_map[TRUE]  := NIL;
      END;
      CG.End_unit ();
      IF MSIREmit.IsEnabled () AND MSIREmit.CurrentModule () # NIL THEN
        (* Module-global GC map for RT0.ModuleInfo.gc_map/var_map: the full
           TipeMap walk (aggregates, indirect globals via PushPtr).  Must run
           after CompileInterface/CompileModule so all offsets are final. *)
        MSIR.SetModuleGcMap (MSIREmit.CurrentModule (),
                             Variable.GenGlobalMapBytesMSIR (t.localScope));
      END;
      MSIREmit.EndUnit ();
      Host.env.note_webinfo (WebInfo.Finish ());
    Scope.Pop (zz);
    Revelation.Pop (yy);
    EVAL Switch (save);
    (* ETimer.Pop (); *)
  END Compile;

PROCEDURE CompileInterface (t: T) =
  VAR proc_info, type_map, rev_full, rev_part: INTEGER;
  BEGIN
    (* declare the modules that I import & export *)
    (** EVAL GlobalData (t); **)
    CG.Export_unit (t.name);
    Host.env.note_interface_use (t.name, imported := FALSE);

    IF (t.genericBase # M3ID.NoID) THEN
      Host.env.note_generic_use (t.genericBase);
    END;
    External.GenLinkInfo (t.externals);
    ImportImplementations ();

    (* declare my imports, exports and local variables *)
    External.GenImports (t.externals);
    Scope.Enter (t.importScope);
    Scope.Enter (t.localScope);

    (* declare any visible revelations *)
    Revelation.Declare (t.revelations, rev_full, rev_part);

    (* MSIR: the module's globals and type cells, with the scopes entered;
       after Revelation.Declare, so their type queries do not add to the
       revelations this unit records, as the C walk's do not *)
    DeclareGlobalsMSIR (t);
    Type.GenCellsMSIR ();

    (* generate any internal procedures *)
    ProcBody.EmitAll (proc_info);

    type_map := Variable.GenGlobalMap (t.localScope);

    GenLinkerInfo (t, proc_info, type_map, rev_full, rev_part);

  END CompileInterface;

PROCEDURE CompileModule (t: T) =
  VAR proc_info, type_map, rev_full, rev_part: INTEGER;
  BEGIN
    (* declare the modules that I import & export *)
    IF (t.genericBase # M3ID.NoID) THEN
      Host.env.note_generic_use (t.genericBase);
    END;
    External.GenLinkInfo (t.externals);

    (* declare my imports, exports and local variables *)
    (**** moved below **** External.GenImports (t.externals); *)
    Scope.Enter (t.importScope);
    Scope.Enter (t.localScope);

    (* declare any visible revelations *)
    Revelation.Declare (t.revelations, rev_full, rev_part);

    (* MSIR: the module's globals and type cells, with the scopes entered;
       after Revelation.Declare, so their type queries do not add to the
       revelations this unit records, as the C walk's do not *)
    DeclareGlobalsMSIR (t);
    Type.GenCellsMSIR ();

    (* generate the tables for coverage *)
    Coverage.GenerateTables ();
    Coverage.GenerateTablesMSIR ();

    (* generate any internal procedures *)
    ProcBody.EmitAll (proc_info);

    type_map := Variable.GenGlobalMap (t.localScope);

    (* declare my imports *)
    External.GenImports (t.externals);
    (* we deferred the import declarations until all the code
       has been generated to pick up imports that are used
       via "Value.Load", but not "Scope.LookUp". *)

    GenLinkerInfo (t, proc_info, type_map, rev_full, rev_part);

  END CompileModule;

PROCEDURE DeclareGlobalData (t: T) =
  BEGIN
    CG.Comment (-1, FALSE, "module global constants");
    t.globals[TRUE].seg := CG.Declare_segment (M3ID.NoID,
                                                ModuleTypeUID, is_const := TRUE);
    CG.Comment (-1, FALSE, "module global data");
    t.globals[FALSE].seg := CG.Declare_segment (M3ID.Add (DataName (t)),
                                                ModuleTypeUID, is_const := FALSE);
  END DeclareGlobalData;

PROCEDURE ExportedViaImportScope (t: T;  v: Variable.T): BOOLEAN =
  (* TRUE if v (a localScope variable) is also present in t's importScope as an
     exportable External wrapper — i.e. it is an interface-exported variable
     owned by the interface unit, which the importScope walk of DeclareGlobalsMSIR
     routes through the owner's import chain.  Such a variable must NOT be defined
     into this module's own info struct by the localScope walk. *)
  VAR sv := Scope.ToList (t.importScope);
  BEGIN
    WHILE sv # NIL DO
      IF External.IsExportable (sv) AND Value.Base (sv) = v THEN RETURN TRUE END;
      sv := sv.next;
    END;
    RETURN FALSE;
  END ExportedViaImportScope;

PROCEDURE DeclareGlobalsMSIR (t: T) =
  (* MSIR analog of DeclareGlobalData + the scope-walk portion of
     CompileModule/CompileInterface.  Registers module-level variables and
     exception descriptors with MSIR before any proc bodies are compiled.
     Parallel to BeginProc registering formals and locals. *)
  VAR sv: Value.T;  base: Value.T;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN RETURN END;
    sv := Scope.ToList (t.localScope);
    WHILE sv # NIL DO
      TYPECASE sv OF
      | Variable.T (v) =>
          IF Value.IsExternal (sv) OR Value.IsImported (sv) THEN
            Variable.RegisterExternMSIR (v);
          ELSIF ExportedViaImportScope (t, v) THEN
            (* An exported interface variable (MODULE Z EXPORTS Z) reaches this
               module's localScope AND appears in importScope as an exportable
               External wrapper.  It is owned by the interface unit, whose info
               struct holds its storage at the interface unit's offsets.  Defining
               a copy here would land it in THIS module's info at those offsets,
               colliding with this module's own private globals (a separate
               counter also starting just past the ModuleInfo header) — RTLinker's
               argc/argv aliased init_done/n_modules and InitRuntime SIGBUSed.
               Skip it here; the importScope walk below routes it through the
               owner's import chain. *)
          ELSE
            Variable.DeclareGlobalMSIR (v);
          END;
      | Constant.T (c) =>
          IF NOT Value.IsExternal (sv) AND NOT Value.IsImported (sv) THEN
            Constant.DeclareGlobalMSIR (c);
          END;
      ELSE
          IF Value.ClassOf (sv) = Value.Class.Exception
            AND NOT Value.IsExternal (sv)
            AND NOT Value.IsImported (sv) THEN
            EVAL MSIRBuilder.ExcDescValue (sv);
          END;
      END;
      sv := sv.next;
    END;
    (* Exported interface variables appear in importScope as External.T
       wrappers with exportable=TRUE, not in localScope — the variable is
       declared in the interface file, not the module body.  These variables
       ARE owned by this module and must be defined (not declared external)
       in the MSIR.  Walk the import scope and register them. *)
    IF NOT t.interface THEN
      sv := Scope.ToList (t.importScope);
      WHILE sv # NIL DO
        IF External.IsExportable (sv) THEN
          base := Value.Base (sv);
          TYPECASE base OF
          | Variable.T (v) =>
              (* An exported interface variable is owned by the interface unit
                 that declares it; every module that imports or re-exports the
                 interface sees it through an External wrapper whose imported
                 flag is TRUE.  Mirror External.Declare: apply the wrapper's
                 view to the shared variable so a non-owner routes to the import
                 chain (RegisterExternMSIR) rather than emitting a duplicate
                 definition.  The owner (interface) defines it via the localScope
                 walk above. *)
              VAR savedImp := v.imported;
                  savedExp := v.exported;
                  savedUsed := v.used;
              BEGIN
                v.imported := sv.imported;
                v.exported := sv.exported;
                v.used     := sv.used;
                IF v.external THEN
                  Variable.RegisterExternMSIR (v);
                ELSE
                  (* Non-external exported interface variable (D28).  The
                     interface unit owns its storage, in its own data, at the
                     offset the front end assigned; like any importer, this
                     module reaches it through its import of the interface
                     (the owner's _I3 binder), as the CG path does.  (Earlier
                     this was referenced as a link-time symbol, an alias the
                     interface unit emits; RTLinker reaching its own argc
                     before its imports were filled was the worry, but
                     InitRuntime runs FixImports on itself first, so the
                     import pointer is set.)  Never define a copy in this
                     module's own info struct: for MODULE Z EXPORTS Z that put
                     the variables at their interface offsets inside
                     @Z_M3_info, over this module's own globals. *)
                  v.imported := TRUE;
                  Variable.RegisterExternMSIR (v);
                END;
                v.imported := savedImp;
                v.exported := savedExp;
                v.used     := savedUsed;
              END;
          ELSE (* procedure, type, exception — skip *)
          END;
        END;
        sv := sv.next;
      END;
    END;
    (* MSIR non-interface: add inherited full revelations to the MSIR module.
       When a module implements an interface (same name), the module .ll
       overwrites the interface .ll.  Full revelations declared in the
       interface (l.local=TRUE for the interface, l.local=FALSE inherited here)
       must also appear in the module's full_rev for RTLinker.NoteFullRevelation
       to successfully map the opaque type to its concrete TypeCell. *)
    IF NOT t.interface THEN
      Revelation.AddInheritedMSIR (t.revelations);
    END;
  END DeclareGlobalsMSIR;

PROCEDURE GlobalData (is_const: BOOLEAN): CG.Var =
  BEGIN
    <*ASSERT curModule.compile_age >= compile_age*>
    RETURN curModule.globals[is_const].seg;
  END GlobalData;

PROCEDURE LoadGlobalAddr (t: T;  offset: INTEGER;  is_const: BOOLEAN) =
(* PRE: t = Current () OR NOT is_const. *)

  BEGIN
    <*ASSERT t.compile_age >= compile_age*>
    IF (t = curModule) THEN
      CG.Load_addr_of (t.globals[is_const].seg, offset, CG.Max_alignment);
    ELSE
      <*ASSERT NOT is_const *>
      ImportInterface (t);
      CG.Load_addr
        (curModule.globals[FALSE].seg, t.import_offs + M3RT.II_import,
         CG.Max_alignment);
      CG.Add_offset (offset);
    END;
  END LoadGlobalAddr;

PROCEDURE ImportInterface (t: T) =
  BEGIN
    <*ASSERT t.compile_age >= compile_age*>
    IF (t # curModule) AND (t.import_offs < 0) THEN
      (* this is the first reference to the imported interface 't' *)
      t.import_offs := BuildImportLink (t.name, BinderName (t.name, t.interface));
    END;
  END ImportInterface;

PROCEDURE BuildImportLink (nm: M3ID.T;  binder: TEXT): INTEGER =
  VAR
    new_proc  : BOOLEAN;
    prev_link : INTEGER;
    offset    := Allocate (M3RT.II_SIZE, Target.Address.align, FALSE,
                           "import ", nm);
    (* return_typename is needed, in order to get it correct/consistent everywhere,
     * because RTLinkerX.i3 declares some of these functions this way.
     *)
    proc      := CG.Import_procedure (M3ID.Add (binder), 1, CG.Type.Addr,
                                      Target.DefaultCall, new_proc,
                                      return_typename := M3ID_RT0_ModulePtr ());
  BEGIN
    EVAL BinderDeclareParam ();
    IF (curModule.last_import = 0)
      THEN prev_link := M3RT.MI_imports;
      ELSE prev_link := curModule.last_import + M3RT.II_next;
    END;
    curModule.last_import := offset;
    CG.Init_var (prev_link, curModule.globals[FALSE].seg, offset, FALSE);
    CG.Init_proc (offset + M3RT.II_binder, proc, FALSE);
    (* Register the binder with MSIR so EmitModuleBinder can build the
       RT0.ImportInfo chain in the LLVM module descriptor. *)
    MSIREmit.RegisterImport(binder);
    RETURN offset;
  END BuildImportLink;

PROCEDURE ImportImplementations () =
  (* Generate the import and initialization links that cause the
     importer of an interface to also bind to the implementations
     of that interface. *)
  VAR x := Host.env.get_implementations (curModule.name);
  BEGIN
    WHILE (x # NIL) DO
      EVAL BuildImportLink (x.impl, BinderName (x.impl, interface := FALSE));
      x := x.next;
    END;
  END ImportImplementations;

PROCEDURE EmitDecl (x: InitBody) =
  VAR t := x.self;
  BEGIN
    IF (x.cg_proc # NIL) THEN RETURN END;
    Scanner.offset := t.body_origin;
    CG.Gen_location (t.body_origin);
    (* return_typename is needed, in order to get it correct/consistent everywhere,
     * because RTLinkerX.i3 declares some of these functions this way.
     *)
    x.cg_proc := CG.Declare_procedure (M3ID.Add (x.name), 1, CG.Type.Addr,
       lev := 0, cc := Target.DefaultCall, exported := TRUE, parent := NIL,
       return_typename := M3ID_RT0_ModulePtr ());
    x.arg := BinderDeclareParam ();
  END EmitDecl;

PROCEDURE EmitBody (x: InitBody) =
  VAR t := x.self;  zz: Scope.T;   skip := CG.Next_label ();
      msirOk: BOOLEAN;
      cg := (x.cg_proc # NIL) AND NOT MSIREmit.IsEnabled ();
             (* the CG walk compiles the body: only without MSIR (6b.2) *)
  BEGIN
    (* MSIR: open the module init proc before the cg_proc guard, so the body
       is compiled for MSIR whatever the CG walk does. *)
    msirOk := MSIRBuilder.BeginModuleInit (x.name);
    IF (x.cg_proc = NIL) AND NOT msirOk THEN RETURN END;

    (* restore my environment *)
    zz := Scope.Push (t.localScope);

    (* generate my initialization procedure *)
    CG.Comment (-1, FALSE, "module main body ", x.name);
    Scanner.offset := t.body_origin;
    (* Single point recording this unit's source file for RT0.ModuleInfo.file
       (MSIR path) — the Scanner is now positioned at the body origin. *)
    IF msirOk THEN MSIRBuilder.NoteModuleSrcFile () END;
    CG.Gen_location (t.body_origin);
    CG.Begin_procedure (x.cg_proc);

    CG.Load_int (Target.Integer.cg_type, x.arg);
    CG.If_false (skip, CG.Never);

    IF cg THEN
      Scope.InitValues (t.importScope);
      Scope.InitValues (t.localScope);
      (* initialize my exported variables *)
      External.InitGlobals (t.externals);
      (* perform the main body *)
      Tracer.Push (t.trace);
      Jmpbufs.CompileProcAllocateJmpbufs (t.jmpbufs);
      EVAL Stmt.Compile (t.block);
      Tracer.Pop (t.trace);
    END;

    IF msirOk THEN
      (* The MSIR walk's own initialization of the unit's scopes.  The CG
         walk above runs only without MSIR, so with MSIR its warnings are
         the ones reported (Procedure.GenBody). *)
      IF cg THEN Error.MuteWarnings () END;
      Coverage.RegisterMSIR ();
      TRY
        Scope.InitValuesMSIR (t.importScope);
        Scope.InitValuesMSIR (t.localScope);
        Tracer.Push (t.trace);
        TRY
          Stmt.CompileMSIR (t.block);
          (* Where the body falls through, the return EndProc adds is at
             END, as a procedure's is (Procedure.EndBodyMSIR), so a
             debugger stops there and not on the last statement. *)
          IF NOT MSIRBuilder.CurrentBlockTerminated () THEN
            Scanner.offset := t.end_origin;
            MSIRBuilder.GenLocation ();
          END;
        EXCEPT ELSE
          MSIRBuilder.Abandon ("uncaught exception in module body MSIR compilation");
        END;
        Tracer.Pop (t.trace);
      FINALLY
        IF cg THEN Error.UnmuteWarnings () END;
      END;
      MSIRBuilder.EndProc ();
    END;

    CG.Set_label (skip);

    CG.Load_addr_of (t.globals[FALSE].seg, 0, CG.Max_alignment);
    CG.Exit_proc (CG.Type.Addr);
    CG.End_procedure (x.cg_proc);

    Scope.Pop (zz);
  END EmitBody;

PROCEDURE GenLinkerInfo (t: T;  proc_info, type_map, rev_full, rev_part: INTEGER) =
  VAR
    v  := t.globals[FALSE].seg;
    vc := t.globals[TRUE].seg;
    file: TEXT;
    line, offs: INTEGER;
    type_cells, type_cell_ptrs: INTEGER;
    exception_scopes := Marker.EmitScopeTable ();
  BEGIN
    Scanner.offset := t.origin;
    IF (t.genericFile # NIL) THEN
      file := t.genericFile;
    ELSE
      Scanner.Here (file, line);
    END;
    file := Target.CleanupSourcePath (file);
    offs := CG.EmitText (file, is_const := TRUE);
    CG.Init_var (M3RT.MI_file, vc, offs, is_const := FALSE);
    CG.Comment (offs, TRUE, "file name");

    type_cells := Type.GenCells ();
    type_cell_ptrs := Type.GenCellPtrs ();
    (* note: the type info cannot be generated until *all* types have
       have been declared *)

    IF (type_cells >= 0) THEN
      CG.Init_var (M3RT.MI_type_cells, v, type_cells, FALSE);
    END;
    IF (type_cell_ptrs >= 0) THEN
      CG.Init_var (M3RT.MI_type_cell_ptrs, v, type_cell_ptrs, FALSE);
    END;
    IF (rev_full >= 0) THEN
      CG.Init_var (M3RT.MI_full_rev, vc, rev_full, FALSE);
    END;
    IF (rev_part >= 0) THEN
      CG.Init_var (M3RT.MI_part_rev, vc, rev_part, FALSE);
    END;
    IF (proc_info >= 0) THEN
      CG.Init_var (M3RT.MI_proc_info, vc, proc_info, FALSE);
    END;
    IF (exception_scopes >= 0) THEN
      CG.Init_var (M3RT.MI_try_scopes, vc, exception_scopes, FALSE);
    END;
    IF (type_map >= 0) THEN
      CG.Init_var (M3RT.MI_var_map, vc, type_map, FALSE);
      CG.Init_var (M3RT.MI_gc_map, vc, type_map, FALSE);
    END;
    IF (t.body # NIL) AND (t.body.cg_proc # NIL) THEN
      CG.Init_proc (M3RT.MI_binder, t.body.cg_proc, FALSE);
    END;
    IF (Host.doIncGC) AND (Host.doGenGC) THEN
      CG.Init_intt (M3RT.MI_gc_flags, Target.Integer.size, 3, FALSE);
    ELSIF (Host.doIncGC) THEN
      CG.Init_intt (M3RT.MI_gc_flags, Target.Integer.size, 2, FALSE);
    ELSIF (Host.doGenGC) THEN
      CG.Init_intt (M3RT.MI_gc_flags, Target.Integer.size, 1, FALSE);
    END;

    (* finish up the global data segment allocations *)
    EVAL Allocate (0, Target.Address.align, FALSE, "*TOTAL*");
    EVAL Allocate (0, Target.Address.align, TRUE, "*TOTAL*");

    (* generate a debugging type descriptor for the global data *)
    CG.Comment (-1, FALSE, "global constant type descriptor");
    CG.Emit_global_record (t.globals[TRUE].size, TRUE);
    CG.Comment (-1, FALSE, "global data type descriptor");
    CG.Emit_global_record (t.globals[FALSE].size, FALSE);

    (* finish the global data initializations *)
    CG.Comment (-1, TRUE, "module global constants");
    CG.Bind_segment (t.globals[TRUE].seg, t.globals[TRUE].size, CG.Max_alignment,
                     CG.Type.Struct, exported := FALSE, init := TRUE,
                     is_const := TRUE);
    CG.Comment (-1, FALSE, "module global data");
    CG.Bind_segment (t.globals[FALSE].seg, t.globals[FALSE].size, CG.Max_alignment,
                     CG.Type.Struct, exported := FALSE, init := TRUE,
                     is_const := FALSE);
  END GenLinkerInfo;

PROCEDURE AddFPTag (t: T;  VAR x: M3.FPInfo): CARDINAL =
  BEGIN
    ValueRep.FPStart (t, x, UnitKindRW[t.interface], 0, global := FALSE);
    RETURN 0;
  END AddFPTag;

PROCEDURE FPType (<*UNUSED*> t: T): Type.T =
  BEGIN
    RETURN NIL;
  END FPType;

PROCEDURE Current (): T =
  BEGIN
    RETURN curModule;
  END Current;

PROCEDURE Name (t: T): M3ID.T =
  BEGIN
    IF (t = NIL) THEN t := curModule;   END;
    IF (t = NIL) THEN RETURN M3ID.NoID; END;
    RETURN t.name;
  END Name;

PROCEDURE DataName (t: T): TEXT =
  BEGIN
    IF (t = NIL) THEN t := curModule; END;
    IF (t = NIL) THEN RETURN "";      END;
    IF (t.data_name = NIL) THEN
      t.data_name := GlobalDataPrefix [t.interface] & M3ID.ToText (t.name);
    END;
    RETURN t.data_name;
  END DataName;

PROCEDURE BinderName (nm: M3ID.T;  interface: BOOLEAN): TEXT =
  BEGIN
    RETURN M3ID.ToText (nm) & MainBodySuffix[interface];
  END BinderName;

PROCEDURE BinderDeclareParam (): CG.Var =
BEGIN
  RETURN CG.Declare_param (M3ID.Add ("mode"), Target.Integer.size,
                           Target.Integer.align, Target.Integer.cg_type,
                           Type.GlobalUID (Int.T), (*in_memory*) FALSE,
                           (*up_level*) FALSE, (*frequency*) CG.Always);
END BinderDeclareParam;

PROCEDURE GetNextCounter (VAR c: ARRAY [0..4] OF CHAR) =
  BEGIN
    <* ASSERT curModule # NIL *>
    WITH cnt = curModule.counter DO
      c := curModule.counter;

      (* bump the counter *)
      FOR j := LAST (cnt) TO FIRST (cnt) BY -1 DO
        IF (cnt[j] = '9')
           THEN cnt[j] := '0';
           ELSE cnt[j] := VAL (ORD (cnt[j]) + 1, CHAR);  EXIT;
        END;
      END;
    END;
  END GetNextCounter;

PROCEDURE GetTypeInfo (t: T): Type.ModuleInfo =
  BEGIN
    RETURN t.type_info;
  END GetTypeInfo;

PROCEDURE VisitImports (v: Visitor) =
  BEGIN
    <*ASSERT visit_proc = NIL *>
    visit_proc := v;
    INC (visit_age);
    External.Visit (curModule.externals, InnerVisit);
    visit_proc := NIL;
  END VisitImports;

PROCEDURE InnerVisit (t: T) =
  BEGIN
    IF (t # NIL) AND (t.visit_age < visit_age) THEN
      t.visit_age := visit_age;
      External.Visit (t.externals, InnerVisit);
      visit_proc (t);
    END;
  END InnerVisit;

BEGIN
END Module.
