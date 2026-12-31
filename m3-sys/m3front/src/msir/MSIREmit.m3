MODULE MSIREmit;

IMPORT MSIR, MSIRPrinter, MSIRVerifier, MSIRToLLVM, MSIRBuilder, M3ID, RTParams, Target, Text, FileWr, Stdio, Wr, Thread, OSError;
IMPORT RunTyme, Error, Fmt, Host, RTIO, MSIRRuntime, MSIRBarrier, MSIRNil, MSIRType,
       MSIRWhole;

<*FATAL Thread.Alerted, Wr.Failure*>

VAR
  enabled:    BOOLEAN     := FALSE;
  enabledSet: BOOLEAN     := FALSE;
  curModule:  MSIR.Module := NIL;
  lastModule: MSIR.Module := NIL;  (* last unit that verified; see LastModule *)
  llOutPath:  TEXT        := NIL;

  (* Names of units emitted as a MODULE (non-interface) in this compilation.
     A MODULE and its same-named INTERFACE both default their .ll filename to
     <ModuleName>.ll; the module's emission (body + <Mod>_M3 binder + info) is
     authoritative.  When an EXPORTS clause forces the interface to be
     RE-compiled after the module (e.g. MODULE A EXPORTS Main with INTERFACE A),
     its later interface-only emission would clobber the module's .ll and drop
     <Mod>_M3 — an MSIR-FAIL link error.  Skip writing a redundant interface
     .ll once its module has been emitted. *)
  emittedModuleNames: REF ARRAY OF TEXT := NIL;
  nEmittedModules:    INTEGER := 0;

PROCEDURE SetLLOutPath(path: TEXT) =
  BEGIN
    llOutPath := path;
  END SetLLOutPath;

PROCEDURE IsEnabled(): BOOLEAN =
  BEGIN
    IF NOT enabledSet THEN
      enabled := RTParams.IsPresent("m3front-msir")
              OR (Target.BackendMode IN Target.BackendMSIRSet)
              OR LowersM3CG();
      enabledSet := TRUE;
    END;
    RETURN enabled;
  END IsEnabled;

PROCEDURE LowersM3CG(): BOOLEAN =
  BEGIN
    RETURN NOT (Target.BackendMode IN Target.BackendMSIRSet)
       AND NOT (Target.BackendMode IN Target.BackendLlvmSet);
  END LowersM3CG;

(* The unit's memory is typed (O25) unless @M3m3front-msir-untyped says
   otherwise: on its own, for every unit; as -untyped=A,B, for the units
   named A and B.  A fallback for a module that breaks the rule O25 sets
   unsafe modules, not a mode to run in. *)
PROCEDURE TypedMemory(unit: TEXT): BOOLEAN =
  VAR v: TEXT;  start, k: INTEGER;
  BEGIN
    IF NOT RTParams.IsPresent("m3front-msir-untyped") THEN RETURN TRUE END;
    v := RTParams.Value("m3front-msir-untyped");
    IF v = NIL OR Text.Empty(v) THEN RETURN FALSE END;
    start := 0;
    LOOP
      k := Text.FindChar(v, ',', start);
      IF k < 0 THEN k := Text.Length(v) END;
      IF Text.Equal(Text.Sub(v, start, k - start), unit) THEN RETURN FALSE END;
      IF k >= Text.Length(v) THEN RETURN TRUE END;
      start := k + 1;
    END;
  END TypedMemory;

PROCEDURE BeginUnit(name: M3ID.T;  isInterface: BOOLEAN := FALSE) =
  VAR txt: TEXT;
  BEGIN
    IF NOT IsEnabled() THEN RETURN END;
    txt := M3ID.ToText(name);
    IF txt = NIL THEN txt := "<anonymous>" END;
    curModule := MSIR.NewModule(txt);
    lastModule := NIL;
    MSIR.ModuleSetIsInterface(curModule, isInterface);
    MSIR.ModuleSetTypedMemory(curModule, TypedMemory(txt));
    (* RT0.ModuleInfo.gc_flags, as Module.m3 sets it for the C payload. *)
    MSIR.SetModuleGcFlags(curModule,
      ORD(Host.doGenGC) * 1 + ORD(Host.doIncGC) * 2);
    (* The target as LLVM names it, from the configuration (LLVM_TRIPLE,
       LLVM_DATALAYOUT; MSIR-design O19).  The Builder has made sure of a
       triple where MSIRToLLVM writes the object. *)
    IF Target.LLVM_Triple # NIL THEN
      MSIR.SetModuleTarget(curModule, Target.LLVM_Triple,
                           Target.LLVM_DataLayout);
    END;
    MSIRBuilder.BeginModule();
  END BeginUnit;

VAR driverLowers := FALSE;

PROCEDURE SetDriverLowers(on: BOOLEAN) =
  BEGIN driverLowers := on END SetDriverLowers;

PROCEDURE Authoritative(): BOOLEAN =
  BEGIN
    RETURN driverLowers OR (Target.BackendMode IN Target.BackendMSIRSet);
  END Authoritative;

PROCEDURE LastModule(): MSIR.Module =
  VAR m := lastModule;
  BEGIN
    lastModule := NIL;
    RETURN m;
  END LastModule;

PROCEDURE CurrentModule(): MSIR.Module =
  BEGIN RETURN curModule END CurrentModule;

PROCEDURE RegisterImport(binder: TEXT) =
  BEGIN
    IF curModule = NIL THEN RETURN END;
    (* Keep every import the front end records, RTHooks included, as the C
       backend does.  The RTHooks link is what makes the linker pull in the
       RTHooks interface object, whose typecells (REF INTEGER among them)
       other units' type links resolve to; skipping it left p165's
       TYPECODE(REF INTEGER) link unresolved ("A compile-time type is
       missing").  The skip dated from the stub-runtime link test. *)
    MSIR.ModuleAddImportBinder(curModule, binder);
  END RegisterImport;

PROCEDURE RegisterExport(intf: TEXT) =
  BEGIN
    IF curModule = NIL THEN RETURN END;
    MSIR.ModuleAddExport(curModule, intf);
  END RegisterExport;

PROCEDURE AddProc(p: MSIR.Proc) =
  BEGIN
    IF curModule = NIL THEN RETURN END;
    MSIR.ModuleAddProc(curModule, p);
  END AddProc;

CONST RtHookOf = ARRAY MSIR.RtHook OF RunTyme.Hook {
  RunTyme.Hook.Abort,            (* ReportFault *)
  RunTyme.Hook.CheckIsType,
  RunTyme.Hook.RaiseEx,
  RunTyme.Hook.NewTracedRef,  RunTyme.Hook.NewUntracedRef,
  RunTyme.Hook.NewTracedObj,  RunTyme.Hook.NewUntracedObj,
  RunTyme.Hook.NewTracedArray, RunTyme.Hook.NewUntracedArray,
  RunTyme.Hook.CheckLoadTracedRef, RunTyme.Hook.CheckStoreTraced,
  RunTyme.Hook.CheckLoadTracedBlock, RunTyme.Hook.ScanTypecase,
  RunTyme.Hook.ResumeRaiseEx, RunTyme.Hook.PushEFrame, RunTyme.Hook.PopEFrame,
  RunTyme.Hook.CheckRaisesEx,
  RunTyme.Hook.TextLitInfo, RunTyme.Hook.TextLitGetChar,
  RunTyme.Hook.TextLitGetWideChar, RunTyme.Hook.TextLitGetChars,
  RunTyme.Hook.TextLitGetWideChars, RunTyme.Hook.RegisterCoverage };

PROCEDURE EndUnit() =
  VAR wr: Wr.T;  path: TEXT;  errs: REF ARRAY OF TEXT;
      (* The <unit>.msir dump: in the MSIR modes, with @M3m3front-msir, or
         on request (@M3msirdump); not by default, where MSIR only feeds
         M3CG. *)
      dump := (Target.BackendMode IN Target.BackendMSIRSet)
              OR RTParams.IsPresent("m3front-msir")
              OR RTParams.IsPresent("msirdump");
      (* The type table: where the MSIR is dumped, and for MSIRToC (ex_seh's
         and M3_MSIRC's every unit, MSIR-design O24 steps 7o and 7i). *)
      table := dump OR RTParams.IsPresent("msirc")
               OR RTParams.IsPresent("msircstrict") OR Target.Has_SEH
               OR Target.MSIRC;
  BEGIN
    IF curModule = NIL THEN RETURN END;
    (* Which reads need no read barrier; not with @M3nomsirbarrier, to
       compare.  Before the NIL checks are judged by the accesses left. *)
    IF NOT RTParams.IsPresent("nomsirbarrier") THEN
      MSIRBarrier.Resolve(curModule);
      IF RTParams.IsPresent("msirbarrierstats") THEN
        WITH c = MSIRBarrier.counts DO
          RTIO.PutText("msir barriers: gc.loads " & Fmt.Int(c.loads)
                       & ", reused " & Fmt.Int(c.reused)
                       & ", only compared " & Fmt.Int(c.compared)
                       & ", nil checks removed " & Fmt.Int(c.checks) & "\n");
          RTIO.Flush();
        END;
      END;
    END;
    (* Copies of records and arrays that another thread may be writing (O28);
       not with @M3nomsirwhole, to compare. *)
    IF NOT RTParams.IsPresent("nomsirwhole") THEN
      MSIRWhole.Expand(curModule, MSIRBuilder.CopyProcs());
    END;
    (* Which NIL checks the hardware makes: here, before anything reads the
       unit's code, so that the lowerings and the hooks below see only the
       tests to be made.  The other policies, to compare: @M3nomsirnil,
       @M3msirnilloads and @M3msirnilall. *)
    VAR policy := MSIRNil.Policy.Derefs;
    BEGIN
      IF RTParams.IsPresent("msirnilall") THEN
        policy := MSIRNil.Policy.All;
      ELSIF RTParams.IsPresent("msirnilloads") THEN
        policy := MSIRNil.Policy.Loads;
      ELSIF RTParams.IsPresent("nomsirnil") THEN
        policy := MSIRNil.Policy.None;
      END;
      MSIRNil.Resolve(curModule, policy);
    END;
    (* Register hook procs now — RTHooks is available after full compilation
       of the unit (imports resolved).  BeginUnit is too early: the Assert
       in RunTyme.LookUpProc fires if hooks = NIL (RTHooks not yet seen).
       Only the hooks the unit's code calls: looking a hook up declares it,
       which records an import of it in the unit's link information, as the
       C walk does only where it emits a call. *)
    VAR need := MSIRRuntime.Hooks(curModule);
    BEGIN
      FOR h := FIRST(MSIR.RtHook) TO LAST(MSIR.RtHook) DO
        IF h IN need THEN
          MSIR.SetModuleRtHook(curModule, h, RunTyme.HookProc (RtHookOf[h]));
        END;
      END;
    END;

    (* The type table (O24): the record, object and array types the
       unit's MSIR names, now that its code is built; where the unit's
       MSIR is dumped, and for MSIRToC (@M3msirc, @M3msircstrict), its
       readers.  Not by default, where MSIR only feeds M3CG: describing
       and checking it cost the front end some 5%. *)
    IF table THEN MSIRType.DescribeTypes() END;

    IF dump THEN
      path := MSIR.ModuleName(curModule) & ".msir";
      TRY
        wr := FileWr.Open(path);
        MSIRPrinter.Module(wr, curModule);
        Wr.Close(wr);
      EXCEPT
        OSError.E => (* best-effort *)
      END;
    END;
    IF RTParams.IsPresent("msirrbaudit") THEN
      (* Incremental read-barrier completeness audit: report every traced-ref
         acquisition that bypasses gc.load.  Informational (stderr), never
         fails the build — run with @M3msirrbaudit and grep 'rb-audit:'. *)
      VAR aud := MSIRVerifier.AuditReadBarriers(curModule);
      BEGIN
        IF aud # NIL THEN
          FOR i := 0 TO LAST(aud^) DO
            Wr.PutText(Stdio.stderr,
              "rb-audit: " & MSIR.ModuleName(curModule) & ": " & aud[i] & "\n");
          END;
          TRY Wr.Flush(Stdio.stderr) EXCEPT ELSE END;
        END;
      END;
    END;
    errs := MSIRVerifier.VerifyModule(curModule, typeTable := table);
    IF errs # NIL THEN
      FOR i := 0 TO LAST(errs^) DO
        Wr.PutText(Stdio.stderr, "msir-verify: " & errs[i] & "\n");
      END;
      (* In MSIRObj/MSIRAsm mode the MSIR lowering IS the object code, so a
         verifier failure means the emitted .ll is malformed — fail the build
         rather than silently shipping broken modules.  In parallel emission
         (@M3m3front-msir, backend = C) the C output is authoritative, so verify
         errors stay informational. *)
      IF Authoritative() THEN
        Error.Msg ("MSIR verification failed for " & MSIR.ModuleName(curModule)
                   & " (" & Fmt.Int(NUMBER(errs^)) & " error(s); first: "
                   & errs[0] & ")");
      END;
    END;
    IF errs = NIL THEN lastModule := curModule ELSE lastModule := NIL END;
    IF driverLowers AND lastModule # NIL THEN
      IF llOutPath = NIL AND NOT MSIR.ModuleIsInterface(curModule) THEN
        RecordEmittedModule(MSIR.ModuleName(curModule));
      END;
      curModule := NIL;  llOutPath := NIL;
      RETURN;
    END;
    IF llOutPath # NIL THEN
      path := llOutPath;
    ELSE
      path := MSIR.ModuleName(curModule) & ".ll";
    END;
    (* Skip a redundant INTERFACE emission whose same-named MODULE was already
       emitted to the same default path: the module's .ll is authoritative
       (it has the body and <Mod>_M3 binder), and an interface recompile
       triggered by EXPORTS must not clobber it.  Only applies to the default
       <ModuleName>.ll path (llOutPath = NIL). *)
    IF llOutPath = NIL
       AND MSIR.ModuleIsInterface(curModule)
       AND ModuleAlreadyEmitted(MSIR.ModuleName(curModule)) THEN
      curModule := NIL;  llOutPath := NIL;  RETURN;
    END;
    TRY
      wr := FileWr.Open(path);
      (* forRuntime selects runtime-owned TypeLink resolution (no harness ctor:
         the linked CM3 runtime's RTLinker.ResolveTypeLinks walks the defn chain
         and registers TypeCells).  True for MSIRObj/MSIRAsm self-hosting.  In
         parallel @M3m3front-msir emission (backend = C) the default is FALSE
         (a runtime-less standalone harness, e.g. the LLVM smoke test, needs the
         MSIR_InitTypeLinks ctor to populate TypeCells).  '@M3m3front-msir-forruntime'
         forces it TRUE so a parallel-mode .ll can be linked against the REAL
         runtime (the conformance harness) without the harness ctor clobbering
         the defn next-pointers the runtime walks.  Since the C backend
         lowers MSIR to M3CG (D25) it writes no .ll, so the standalone .ll
         now comes from MSIRObj with '@M3m3front-msir-standalone'
         (run-llvm-link-test.sh). *)
      MSIRToLLVM.Module(wr, curModule,
        forRuntime := ((Target.BackendMode IN Target.BackendMSIRSet)
                       AND NOT RTParams.IsPresent("m3front-msir-standalone"))
                   OR RTParams.IsPresent("m3front-msir-forruntime"));
      Wr.Close(wr);
      (* Record a successfully-written MODULE so a later same-named interface
         recompile (EXPORTS) won't clobber it. *)
      IF llOutPath = NIL AND NOT MSIR.ModuleIsInterface(curModule) THEN
        RecordEmittedModule(MSIR.ModuleName(curModule));
      END;
    EXCEPT
      OSError.E => (* best-effort *)
    ELSE
        (* MSIRToLLVM raised an unchecked exception (e.g. ASSERT failure).
           Log to stderr and continue; the .ll file may be incomplete. *)
        Wr.PutText(Stdio.stderr, "msir: MSIRToLLVM.Module crashed for "
          & MSIR.ModuleName(curModule) & "\n");
    END;
    curModule  := NIL;
    llOutPath  := NIL;
  END EndUnit;

PROCEDURE ModuleAlreadyEmitted(name: TEXT): BOOLEAN =
  BEGIN
    FOR i := 0 TO nEmittedModules - 1 DO
      IF Text.Equal(emittedModuleNames[i], name) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END ModuleAlreadyEmitted;

PROCEDURE RecordEmittedModule(name: TEXT) =
  BEGIN
    IF ModuleAlreadyEmitted(name) THEN RETURN END;
    IF emittedModuleNames = NIL THEN
      emittedModuleNames := NEW(REF ARRAY OF TEXT, 64);
    ELSIF nEmittedModules >= NUMBER(emittedModuleNames^) THEN
      VAR bigger := NEW(REF ARRAY OF TEXT, 2 * NUMBER(emittedModuleNames^));
      BEGIN
        FOR i := 0 TO nEmittedModules - 1 DO bigger[i] := emittedModuleNames[i] END;
        emittedModuleNames := bigger;
      END;
    END;
    emittedModuleNames[nEmittedModules] := name;
    INC(nEmittedModules);
  END RecordEmittedModule;

BEGIN
END MSIREmit.
