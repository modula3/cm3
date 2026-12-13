(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Procedure.m3                                          *)
(* Last Modified On Tue Jun 20 09:58:41 PDT 1995 by kalsow     *)
(*      Modified On Tue Jun 13 20:00:51 PDT 1995 by ericv      *)
(*      Modified On Thu Dec  5 17:21:10 PST 1991 by muller     *)

MODULE Procedure;

IMPORT M3, M3ID, M3CG, Value, ValueRep, Type, Scope, Error, Host;
IMPORT ProcType, Stmt, BlockStmt, Marker, Coverage;
IMPORT CallExpr, Token, Variable, ProcExpr, Tracer, RTIO, RTParams;
IMPORT Scanner, Decl, ESet, ProcBody, Target, Expr, Formal;
IMPORT Module, Int, Exceptionz;
IMPORT MSIR, MSIRBuilder, MSIRType, MSIREmit, CaptureAnalysis, IntRefTbl;
IMPORT WebInfo;
FROM Scanner IMPORT GetToken, Match, MatchID, cur;

VAR debug := FALSE;

REVEAL
  T = Value.T BRANDED OBJECT
        intf_peer    : T;
        impl_peer    : T;
        next_defn    : T;
        signature    : Type.T;
        syms         : Scope.T;
        block        : Stmt.T;
        body         : Body;
        result       : Variable.T;
        builtin      : BOOLEAN;
        (* ^A global, predefined, pseudo-procedure, e.g. NEW. *) 
        predefined   : BOOLEAN;
        (* ^Either 'builtin' or a procedure in an interface known to the 
           compiler, e.g. Word.Plus. *) 
        needs_raises : BOOLEAN;
        direct       : BOOLEAN;
        fails        : ESet.T;
        assignable   : BOOLEAN;
        (* ^Can be assigned to a variable and passed as a parameter. *) 
        cg_proc      : MSIR.Proc;
        next_cg_proc : T;
        cg_unit      : INTEGER;
        (* ^MSIR: its procedure (CGName, or its definition), on cg_procs,
           and the unit that made it (MSIRBuilder.Unit). *)
        end_origin   : INTEGER;
        captures     : REF ARRAY OF CaptureAnalysis.Capture := NIL;
        (* ^MSIR: a nested procedure's capture list (SetCaptures). *)
        frameVar     : Variable.T := NIL;
        (* ^MSIR: for a procedure declared in another, the hidden variable
           of the scope it is declared in (FrameVar). *)
        decls        : Module.Declaration := NIL;
        lastDecl     : Module.Declaration := NIL;
        (* ^MSIR: its formals' and locals' declarations (DeferDeclaration). *)
      OVERRIDES
        typeCheck   := Check;
        set_globals := ValueRep.NoInit;
        load        := Load;
        declare     := Declarer;
        const_init  := ValueRep.NoInit;
        need_init   := NeedInit;
        lang_init_msir := LangInitMSIR;
        capture     := Capture;
        toExpr      := ToExpr;
        toType      := ValueRep.NoType;
        typeOf      := TypeOf;
        repTypeOf   := TypeOf;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := FPType;
      END;

TYPE
  Body = ProcBody.T OBJECT
    self: T;
  OVERRIDES
    gen_decl := EmitDecl;
    gen_body := EmitBody;
  END;

VAR (*CONST*)
  resultName := M3ID.NoID;
  returnName := M3ID.NoID;

VAR
  named: IntRefTbl.T := NIL;  (* the procedures the unit has named *)
  declaring: T := NIL;  (* the procedure whose scope is being entered *)
  defined_procs: T := NIL;
  (* interface procedures that are implemented in the current compilation unit *)
  cg_procs: T := NIL;
  (* procedures with an MSIR procedure (cg_proc) in the current unit *)

PROCEDURE Reset () =
  VAR t, u: T;
  BEGIN
    (* disconnect the interface->implementation mappings *)
    t := defined_procs;
    WHILE (t # NIL) DO
      u := t;  t := t.next_defn;
      u.impl_peer := NIL;
      u.next_defn := NIL;
    END;
    defined_procs := NIL;
    (* forget the MSIR procedures *)
    t := cg_procs;
    WHILE (t # NIL) DO
      u := t;  t := t.next_cg_proc;
      u.cg_proc      := NIL;
      u.next_cg_proc := NIL;
    END;
    cg_procs := NIL;
    named := NIL;
    declaring := NIL;
  END Reset;

(* A scope in which a procedure is declared, other than a module's, has a
   hidden variable.  Its address stands for the activation the scope is in:
   MSIR puts it first in the environment of a closure of such a procedure,
   so that two closures of one procedure can be told to be of one
   activation or of two (EqualExpr), as the CG walk tells by the frame
   pointer in its closures.  Being a variable, it reaches a procedure that
   builds such a closure from elsewhere as any variable it uses from an
   enclosing procedure does, as a capture. *)
VAR frameID := M3ID.NoID;

PROCEDURE FrameVarOf (s: Scope.T): Variable.T =
  VAR fv: Variable.T;
  BEGIN
    IF frameID = M3ID.NoID THEN frameID := M3ID.Add ("_frame") END;
    (* Only FrameVarOf declares "_frame", which no identifier in the source
       can spell (an identifier starts with a letter). *)
    fv := Scope.LookUp (s, frameID, strict := TRUE);
    IF fv # NIL THEN RETURN fv END;
    fv := Variable.New (frameID, used := TRUE);
    Variable.BindType (fv, Int.T, indirect := FALSE, readonly := FALSE,
                       open_array_ok := FALSE, needs_init := FALSE);
    Scope.Insert (fv);
    RETURN fv;
  END FrameVarOf;

(* EXPORTED *)
PROCEDURE FrameVar (t: T): Variable.T =
  BEGIN
    IF (t = NIL) THEN RETURN NIL END;
    RETURN t.frameVar;
  END FrameVar;

PROCEDURE ParseDecl (READONLY att: Decl.Attributes;
                     headerOnly: BOOLEAN := FALSE) =
  TYPE TK = Token.T;
  VAR t: T;  id, final_id: M3ID.T;  cc := att.callingConv;
  BEGIN
    Match (TK.tPROCEDURE);
    id := MatchID ();
    t := Create (id);
    t.name := id;
    t.unused    := att.isUnused;
    t.obsolete  := att.isObsolete;
    IF (att.isExternal) THEN
      t.external := TRUE;
      IF (att.alias = M3ID.NoID)
        THEN t.extName := t.name;
        ELSE t.extName := att.alias;
      END;
    END;
    IF (cc = NIL) THEN cc := Target.DefaultCall; END;
    (* An EXTERNAL procedure always has a convention, the default if its
       pragma names none; it passes records as C does (#1539).  Any other
       procedure has one only from a pragma such as <*CALLBACK*>. *)
    t.signature := ProcType.ParseSignature (id, cc,
                     explicitCC := (att.callingConv # NIL)
                                   AND NOT att.isExternal);

    IF debug THEN
      RTIO.PutText ("ParseDecl id:");
      RTIO.PutText (M3ID.ToText (id));
      RTIO.PutText (" t:");
      RTIO.PutRef (t);
      RTIO.PutText (" signature:");
      RTIO.PutRef (t.signature);
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;

    Scope.Insert (t);
    IF NOT Scope.OuterMost (Scope.Top ()) THEN
      t.frameVar := FrameVarOf (Scope.Top ());
    END;
    IF (cur.token = TK.tEQUAL) THEN
      t.body := NEW (Body, self := t);
      ProcBody.Push (t.body);
      GetToken (); (* = *)
      IF (headerOnly) THEN
        Error.ID (id, "procedure declaration cannot include a body");
      END;
      IF (att.isExternal) THEN
        Error.WarnID (2, id, "external procedure cannot include a body");
        t.external := FALSE;
        t.extName  := M3ID.NoID;
      END;
      t.syms  := Scope.PushNew (TRUE, id);
      t.block := BlockStmt.Parse (FALSE);
      t.fails := BlockStmt.ExtractFails (t.block);
      t.end_origin := Scanner.offset;
      final_id := MatchID ();
      IF (final_id # id) THEN
        Error.ID (id, "Final procedure name must match Initial name (2.4.4).");
      END;
      Scope.PopNew ();
      ProcBody.Pop ();
    ELSIF (headerOnly) OR (att.isExternal) THEN
      (* ok *)
    ELSIF (cur.token = TK.tSEMI) THEN
      t.body := NEW (Body, self := t);
      ProcBody.Push (t.body);
      (* It's a syntax error, but try recovering from it by assuming 
         it's Modula-2 syntax *)
      Error.ID (id, "expecting \'=\' before procedure body");
      GetToken (); (* ; *)
      t.syms  := Scope.PushNew (TRUE, id);
      t.block := BlockStmt.Parse (FALSE);
      t.fails := BlockStmt.ExtractFails (t.block);
      t.end_origin := Scanner.offset;
      final_id := MatchID ();
      IF (final_id # id) THEN
        Error.ID (id, "Initial name doesn\'t match final name");
      END;
      Scope.PopNew ();
      ProcBody.Pop ();
    ELSE
      Error.ID (id, "procedure declaration must include a body");
    END;
    Match (TK.tSEMI);
  END ParseDecl;

PROCEDURE IsEqual (a, b: Value.T): BOOLEAN =
  VAR ta, tb: T;
  BEGIN
    a := Value.Base (a);
    b := Value.Base (b);
    IF (a = b) THEN RETURN TRUE END;
    TYPECASE a OF
    | NULL => RETURN FALSE;
    | T(t) => ta := t;
    ELSE      RETURN FALSE;
    END;
    TYPECASE b OF
    | NULL => RETURN FALSE;
    | T(t) => tb := t;
    ELSE      RETURN FALSE;
    END;
    RETURN (ta.intf_peer = tb) OR (tb.intf_peer = ta)
        OR (ta.impl_peer = tb) OR (tb.impl_peer = ta);
  END IsEqual;

PROCEDURE Create (name: M3ID.T): T =
  VAR t: T;
  BEGIN
    t := NEW (T);
    ValueRep.Init (t, name, Value.Class.Procedure);
    t.readonly     := TRUE;
    t.intf_peer    := NIL;
    t.impl_peer    := NIL;
    t.next_defn    := NIL;
    t.signature    := NIL;
    t.syms         := NIL;
    t.body         := NIL;
    t.block        := NIL;
    t.external     := FALSE;
    t.builtin      := FALSE;
    t.assignable   := TRUE;
    t.predefined   := FALSE;
    t.result       := NIL;
    t.extName      := M3ID.NoID;
    t.needs_raises := TRUE;
    t.fails        := NIL;
    t.cg_proc      := NIL;
    t.next_cg_proc := NIL;
    t.end_origin   := t.origin;
    RETURN t;
  END Create;

PROCEDURE DefinePredefined
                 (name      : TEXT;
                  methods   : CallExpr.MethodList;
                  reserved  : BOOLEAN;
                  signature : Type.T := NIL;
                  assignable: BOOLEAN := FALSE) =
  VAR t: T;  s: M3ID.T;  sig: Type.T;
  BEGIN
    IF (signature = NIL)
      THEN sig := ProcType.New (NIL);
      ELSE sig := signature;
    END;
    ProcType.SetMethods (sig, methods);
    s := M3ID.Add (name);
    t := Create (s);
    t.signature  := sig;
    t.builtin    := (signature = NIL);
    t.assignable := assignable; 
    t.predefined := TRUE;

    IF debug THEN
      RTIO.PutText ("DefinePredefined name:");
      RTIO.PutText (name);
      RTIO.PutText (" t:");
      RTIO.PutRef (t);
      RTIO.PutText (" signature:");
      RTIO.PutRef (t.signature);
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;

    Scope.Insert (t);
    IF (reserved) THEN Scanner.NoteReserved (s, t) END;
  END DefinePredefined;

PROCEDURE NoteExport (implv, intfv: Value.T) =
  VAR impl: T := Value.Base (implv);  intf: T := Value.Base (intfv);
  BEGIN
    IF (impl.intf_peer # NIL) OR (intf.impl_peer # NIL) THEN
      Redefined (impl, NIL(*intf*));
    ELSE
      IF NOT Type.IsAssignable (intf.signature, impl.signature) THEN
        Redefined (impl, NIL(*intf*));
      END;
      intf.next_defn := defined_procs;  defined_procs := intf;
      intf.impl_peer := impl;
      impl.intf_peer := intf;
      impl.scope     := intf.scope;  (* retain the exported module name *)
      impl.used      := TRUE;
    END;
  END NoteExport;

PROCEDURE TypeOf (p: T): Type.T =
  BEGIN
    RETURN p.signature;
  END TypeOf;

PROCEDURE Check (p: T;  VAR cs: Value.CheckState) =
  BEGIN
    EVAL Type.Check (p.signature);
    (* NOTE: don't save the signature returned by Type.Check cause if
       you do, the formals will be reused by procedures with the
       same signature. *)

    IF Module.IsInterface () THEN
      Formal.NameDefaultConstructors (p.signature, p.name, cs);
    END;

    Value.TypeCheck (p.intf_peer, cs);

    IF p.external THEN CheckExternalFormals (p) END;

    (* defer the rest to CheckBody *)
  END Check;

PROCEDURE CheckExternalFormals (p: T) =
(* A formal or the result of an EXTERNAL procedure, a C function, that is
   itself a procedure is called by C (a callback) or from Modula-3 through
   a procedure value.  Neither passes or returns records as C does (#1655). *)
  VAR formal := ProcType.Formals (p.signature);  info: Formal.Info;
      why: TEXT;
  BEGIN
    WHILE (formal # NIL) DO
      Formal.Split (formal, info);
      IF ProcType.CByValue (info.type, why) THEN
        Error.ID (p.name, "EXTERNAL procedure cannot take procedure"
          & " parameter '" & M3ID.ToText (info.name) & "': in the type of '"
          & M3ID.ToText (info.name) & "', " & why
          & "; only a direct call of an EXTERNAL procedure does that");
      END;
      formal := formal.next;
    END;
    IF ProcType.CByValue (ProcType.Result (p.signature), why) THEN
      Error.ID (p.name, "EXTERNAL procedure cannot return a procedure: in"
        & " the result's type, " & why
        & "; only a direct call of an EXTERNAL procedure does that");
    END;
  END CheckExternalFormals;

PROCEDURE CheckExternalValue (v: Value.T) =
  VAR why: TEXT;
  BEGIN
    TYPECASE Value.Base (v) OF
    | NULL =>
    | T(t) =>
        IF t.external AND ProcType.CByValue (t.signature, why) THEN
          (* Only a warning: the value is legal, and handed back to C (a
             callback) it is called with C's convention.  A call through
             it from Modula-3 passes the record by address. *)
          Error.WarnID (2, t.name, "EXTERNAL procedure with a record by value"
            & " used as a procedure value: a call through it from Modula-3 does"
            & " not use C's convention");
        END;
    ELSE
    END;
  END CheckExternalValue;

PROCEDURE CheckBody (p: T;  VAR cs: Value.CheckState) =
  VAR
    v         : Variable.T;
    formal    : Value.T;
    n_formals : INTEGER;
    result    : Type.T;
    zz        : Scope.T;
    raises    : ESet.T;
    save      : Value.CheckState;
    f_info    : Formal.Info;
    cconv     : M3CG.CallingConvention;
  BEGIN
    IF (p.body = NIL) THEN RETURN END;

    Coverage.NoteProcedure (p);
    zz := Scope.Push (p.syms);
    p.body.name := Value.GlobalName (p, with_module := FALSE);
    result := ProcType.Result (p.signature);
    cconv := ProcType.CallConv (p.signature);

      (* create a variable for the return result *)
      IF cconv.results_on_left THEN CheckResult (p, result); END;

      (* create local variables for each of the formals *)
      formal := ProcType.Formals (p.signature);  n_formals := 0;
      WHILE (formal # NIL) DO
        v := Variable.NewFormal (formal, formal.name);
        Scope.Insert (v);
        Formal.Split (formal, f_info);
        Variable.BindTrace (v, f_info.trace);
        formal.scope := v.scope;
          (* identify the full names of the formal & its local variable *)
        formal := formal.next;  INC (n_formals);
      END;

      (* create a variable for the return result *)
      IF NOT cconv.results_on_left THEN CheckResult (p, result); END;

      raises := ProcType.Raises (p.signature);
      save := cs;
      cs.raises_others := FALSE;
      ESet.TypeCheck (p.fails);
      ESet.Push (cs, raises, p.fails, stop := TRUE);

      p.checked := TRUE;
      INC (Type.recursionDepth);
        Scope.TypeCheck (p.syms, cs);
        Marker.PushProcedure (result, p.result, cconv);
        Stmt.TypeCheck (p.block, cs);
        Marker.Pop ();
        Scope.WarnUnused (p.syms);
      DEC (Type.recursionDepth);

      p.needs_raises := cs.raises_others;
      cs.raises_others := save.raises_others;
      ESet.Pop (cs, raises, p.fails, stop := TRUE);

    Scope.Pop (zz);
  END CheckBody;

PROCEDURE CheckResult (p: T;  result: Type.T) =
  VAR v: Variable.T;  formal: Value.T;
  BEGIN
    IF (result = NIL) THEN RETURN; END;
    IF (resultName = M3ID.NoID) THEN resultName := M3ID.Add ("_result"); END;
    IF (returnName = M3ID.NoID) THEN returnName := M3ID.Add ("_return"); END;

    IF ProcType.LargeResult (result) THEN
      formal := Formal.New (Formal.Info {returnName, Formal.Mode.mVAR,
                                         -1, result, NIL, FALSE, NIL});
      formal.imported := FALSE;
      formal.origin := p.origin;
      formal.used := TRUE;
      Scope.Insert (formal);
      v := Variable.NewFormal (formal, resultName);
    ELSE
      v := Variable.New (resultName, TRUE);
      Variable.BindType (v, result, indirect := FALSE,
                         readonly := FALSE, needs_init := FALSE,
                         open_array_ok := FALSE);
    END;
    v.imported := FALSE;
    v.origin := p.origin;
    v.used := TRUE;
    Scope.Insert (v);
    p.result := v;
  END CheckResult;

PROCEDURE NoteUsedMSIR (v: Value.T) =
  VAR t: T := v;
  BEGIN
    IF (t.impl_peer # NIL) THEN t := t.impl_peer; END;
    t.used := TRUE;
    Value.Declare (t);
  END NoteUsedMSIR;

(* Externally dispatched-to: t as a procedure value, a closure if it is
   nested. *)
PROCEDURE Load (t: T): MSIR.Value =
  VAR procType := Type.Base (Value.TypeOf (t));
  BEGIN
    IF NOT CheckValueUse (t) THEN
      (* reported; NIL in its place, as master loads *)
      RETURN MSIR.ConstNil (MSIR.TPtr (MSIR.TVoid ()));
    END;
    NoteUsedMSIR (t);
    IF IsNested (t) THEN
      IF NOT MSIRBuilder.InProc () THEN RETURN NIL END;
      VAR msirProc := CGName (t);
          resultT: MSIR.T;  formals: REF ARRAY OF MSIR.Param;
          fv := FrameVar (t);  frame: MSIRBuilder.Var := NIL;
      BEGIN
        IF msirProc = NIL THEN RETURN NIL END;
        (* for its closure shim *)
        resultT := MSIRType.TranslateResult (ProcType.Result (procType));
        formals := MSIRType.Params (ProcType.Formals (procType));
        IF resultT = NIL OR formals = NIL THEN
          MSIRBuilder.Abandon ("BuildClosureValue: shim creation failed");
          RETURN NIL;
        END;
        IF fv # NIL THEN frame := Variable.CGVar (fv) END;
        RETURN MSIRBuilder.BuildClosureValue (msirProc, resultT, formals^,
                                              CapturesMSIR (t), frame);
      END;
    END;
    VAR msirProc := CGName (t);
    BEGIN
      IF msirProc = NIL THEN
        MSIRBuilder.Abandon ("Procedure.Load: cannot get MSIR proc");
        RETURN NIL;
      END;
      RETURN MSIR.ConstProcRef (msirProc);
    END;
  END Load;

(* EXPORTED *)
PROCEDURE CGName (t: T): MSIR.Proc =
  VAR procType: Type.T;
      resultT: MSIR.T;  formals: REF ARRAY OF MSIR.Param;  cabi: BOOLEAN;
  BEGIN
    IF (t.impl_peer # NIL) THEN t := t.impl_peer; END;
    t.used := TRUE;
    Value.Declare (t);
    IF t.cg_proc # NIL THEN
      <*ASSERT t.cg_unit = MSIRBuilder.Unit ()*>
      RETURN t.cg_proc;
    END;
    (* Not compiled yet, or compiled elsewhere: a stub, which a definition
       in this unit fills in.  A C function (cabi) takes and returns records
       as C does. *)
    procType := Type.Base (Value.TypeOf (t));
    resultT := MSIRType.TranslateResult (ProcType.Result (procType));
    IF resultT = NIL THEN
      MSIRBuilder.Abandon ("unsupported result type in callee");
      RETURN NIL;
    END;
    cabi := Value.IsExternal (t);
    formals := MSIRType.Params (ProcType.Formals (procType), cabi);
    IF formals = NIL THEN
      MSIRBuilder.Abandon ("unsupported parameter type in callee");
      RETURN NIL;
    END;
    (* dots := FALSE: an <*EXTERNAL*> name is the procedure's own *)
    SetCGProc (t, MSIRBuilder.ImportProc (Value.GlobalName (t, dots := FALSE),
                                          resultT, formals^,
                                          MSIRType.CallConv (procType), cabi));
    IF cabi THEN MSIRType.MarkExternal (t.cg_proc, procType) END;
    RETURN t.cg_proc;
  END CGName;

(* t's MSIR procedure is p: its stub, or the definition BeginProc made or
   filled in. *)
PROCEDURE SetCGProc (t: T;  p: MSIR.Proc) =
  BEGIN
    IF t.cg_proc = NIL THEN
      t.next_cg_proc := cg_procs;  cg_procs := t;
      t.cg_proc := p;
      t.cg_unit := MSIRBuilder.Unit ();
    END;
    <*ASSERT t.cg_proc = p*>
  END SetCGProc;

(* Begin p's MSIR procedure, called name: its result's type, its captures'
   (ca) and its formals' are translated in that order (CaptureParams). *)
PROCEDURE BeginMSIR (p: T;  name: TEXT;  ca: CaptureAnalysis.T): BOOLEAN =
  VAR result := ProcType.Result (p.signature);
      resultT: MSIR.T;  capParams, formals: REF ARRAY OF MSIR.Param;
      resultDbg: MSIR.DbgT := NIL;
      src: REF ARRAY OF CaptureAnalysis.Capture := NIL;
      caps: REF ARRAY OF MSIRBuilder.Capture;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN RETURN FALSE END;
    resultT := MSIRType.TranslateResult (result);
    IF resultT = NIL THEN RETURN FALSE END;
    IF ca # NIL THEN src := CaptureAnalysis.GetCaptures (ca) END;
    caps := ToMSIR (src);
    capParams := MSIRBuilder.CaptureParams (caps);
    formals := MSIRType.Params (ProcType.Formals (p.signature));
    IF formals = NIL THEN RETURN FALSE END;
    IF MSIRType.ResultByRef (resultT) THEN
      resultDbg := MSIRType.DbgType (result);
    END;
    (* a capture passed by address is described as a VAR formal is *)
    FOR i := 0 TO NUMBER (capParams^) - 1 DO
      WITH t = capParams[i].type DO
        IF MSIR.Kind (t) = MSIR.TypeKind.Ptr
           AND MSIR.Kind (MSIR.EltType (t)) # MSIR.TypeKind.Void
           AND NOT MSIRBuilder.CapturedBitField (caps[i].var) THEN
          caps[i].dbg := MSIRType.DbgType (Value.TypeOf (src[i].var));
        END;
      END;
    END;
    RETURN MSIRBuilder.BeginProc (name, resultT, resultDbg, capParams, formals^,
                                  isExternal := TRUE, caps := caps);
  END BeginMSIR;

PROCEDURE CheckValueUse (v: Value.T): BOOLEAN =
  VAR t: T := v;  ok := TRUE;
  BEGIN
    IF t.builtin THEN
      Error.ID (t.name, "builtin operation is not a procedure");
      ok := FALSE;
    END;
    IF (t.impl_peer # NIL) THEN t := t.impl_peer; END;
    IF NOT t.assignable THEN
      Error.ID (t.name, "this predefined procedure cannot be passed or assigned");
      ok := FALSE;
    END;
    IF ok THEN CheckExternalValue (v) END;
    RETURN ok;
  END CheckValueUse;

PROCEDURE ImportProc (p: T;  name: TEXT;  cc: M3CG.CallingConvention) =
  (* the formals' types, for their link notes and WebInfo, the first time
     the unit names the procedure *)
  VAR zz: Scope.T;
  BEGIN
    IF NOT NoteName (M3ID.Add (name)) THEN
      (* named already *)
    ELSIF (p.syms # NIL) THEN
      zz := Scope.Push (p.syms);
      Scope.Enter (p.syms);
      Scope.Pop (zz);
    ELSE
      DeclareFormals (p, cc);
    END;
  END ImportProc;

PROCEDURE NoteName (n: M3ID.T): BOOLEAN =
  (* TRUE the first time the unit names a procedure n *)
  VAR ref: REFANY;
  BEGIN
    IF (named = NIL) THEN named := NEW (IntRefTbl.Default).init () END;
    IF named.get (n, ref) THEN RETURN FALSE END;
    EVAL named.put (n, NIL);
    RETURN TRUE;
  END NoteName;

PROCEDURE DeclareFormals (p: T;  cc: M3CG.CallingConvention) =
  VAR
    v       : Value.T;
    formals := ProcType.Formals (p.signature);
    result  := ProcType.Result (p.signature);
  BEGIN
    (* declare types for each of the formals *)
    v := formals;
    WHILE (v # NIL) DO
      Formal.EmitDeclaration (v, TRUE, TRUE);
      v := v.next;
    END;

    (* declare parameters for each of the formals *)
    IF cc.results_on_left THEN DeclareResult (result); END;
    v := formals;
    WHILE (v # NIL) DO
      Formal.EmitDeclaration (v, FALSE, TRUE);
      v := v.next;
    END;
    IF NOT cc.results_on_left THEN DeclareResult (result); END;
  END DeclareFormals;

PROCEDURE DeclareResult (result: Type.T) =
  BEGIN
    IF (result # NIL) AND ProcType.LargeResult (result) THEN
      (* the result's indirect type, for WebInfo *)
      EVAL WebInfo.Indirect (Type.GlobalUID (result));
    END;
  END DeclareResult;

(* Externally dispatched-to: what declaring p records -- its signature's
   link notes, and its formals' (WebInfo) when it is imported; TRUE: its
   uses need a version stamp *)
PROCEDURE Declarer (p: T): BOOLEAN =
  VAR zz: Scope.T;  name: TEXT;
  BEGIN
    IF p.predefined AND p.body = NIL AND NOT p.assignable THEN
      (* Don't bother declaring the signatures of procedures that can't be
         assigned or passed, but do generate a version stamp dependency *)
      RETURN TRUE;
    END;

    IF (p.intf_peer # NIL) THEN
      Type.Compile (p.intf_peer.signature);
    END;
    Type.Compile (p.signature);
    name := Value.GlobalName (p, dots := FALSE);

    IF (p.body = NIL) THEN
      (* it's not a local procedure *)
      IF p.impl_peer # NIL THEN
        (* it's an interface procedure that's implemented in this module *)
        Value.Declare (p.impl_peer);
        RETURN FALSE;
      ELSE
        (* it's an imported procedure *)
        ImportProc (p, name, ProcType.CallConv (p.signature));
        RETURN TRUE;
      END;
    END;

    EVAL NoteName (M3ID.Add (name));
    Scanner.offset := p.origin;
    IF (p.syms # NIL) THEN
      zz := Scope.Push (p.syms);
      EnterScope (p);
      Scope.Pop (zz);
    END;
    RETURN TRUE;
  END Declarer;

(* Scope.Enter (p.syms), with p the procedure being declared: its formals'
   and locals' declarations wait in p for its body (DeferDeclaration) *)
PROCEDURE EnterScope (p: T) =
  VAR save := declaring;
  BEGIN
    declaring := p;
    Scope.Enter (p.syms);
    declaring := save;
  END EnterScope;

(* EXPORTED *)
PROCEDURE DeferDeclaration (s: Scope.T;  d: Module.Declaration): BOOLEAN =
  VAR p := declaring;
  BEGIN
    IF (p = NIL) OR (p.syms # s) THEN RETURN FALSE END;
    IF (p.lastDecl = NIL)
      THEN p.decls := d;
      ELSE p.lastDecl.next := d;
    END;
    p.lastDecl := d;
    RETURN TRUE;
  END DeferDeclaration;

(* MSIR: at the start of p's body, p's formals and locals, bound in the
   order they were declared *)
PROCEDURE EmitDeclarations (p: T) =
  VAR d: Module.Declaration;
  BEGIN
    EnterScope (p);  (* nothing new unless p was never declared *)
    d := p.decls;
    WHILE (d # NIL) DO d.emit ();  d := d.next END;
  END EmitDeclarations;

PROCEDURE NeedInit (t: T): BOOLEAN =
  BEGIN
    RETURN (t.body # NIL) AND (t.body.level > 0);
  END NeedInit;

PROCEDURE CaptureOwnScopeInits (p: T;  ca: CaptureAnalysis.T) =
  (* Walk the initializer expressions of p's own formals/locals so that an
     up-level variable referenced ONLY inside such an initializer is still
     discovered as a capture.  The classic case is a nested compare/emit proc
     whose only use of an enclosing VAR is in binding its own locals, e.g.
     M3Build.CmpUnit's `VAR a := srcs[ax]` (srcs belongs to the enclosing
     DoGenTFile) — Stmt.Capture over the body statements never sees srcs
     because the body references only a/b.  Note records the OUTER variables
     these initializers read; FilterOwnScope (called next) then strips p's own
     locals/formals, leaving the genuine captures.  A proc body is parsed with
     BlockStmt.Parse(FALSE) so its locals live in p.syms, not p.block's scope —
     hence walking p.syms here rather than relying on BlockStmt.Capture. *)
  VAR sv    : Value.T;
      bscope: Scope.T;
  BEGIN
    sv := Scope.ToList (p.syms);
    WHILE sv # NIL DO
      Value.CaptureInit (sv, ca);
      sv := sv.next;
    END;
    bscope := BlockStmt.GetScope (p.block);
    IF bscope # NIL THEN
      sv := Scope.ToList (bscope);
      WHILE sv # NIL DO
        Value.CaptureInit (sv, ca);
        sv := sv.next;
      END;
    END;
  END CaptureOwnScopeInits;

PROCEDURE FilterOwnScope (p: T;  ca: CaptureAnalysis.T) =
  (* Keep only the variables declared in a scope enclosing p.  A variable
     declared anywhere inside p (a formal, a local, or a local of an inner
     block, FOR, WITH, TYPECASE or handler) lives in p's own frame.  A
     procedure nested in p that uses it sets its up_level, but it is not a
     capture of p and must not become one of p's capture parameters. *)
  VAR caps := CaptureAnalysis.GetCaptures (ca);
  BEGIN
    FOR i := 0 TO LAST (caps^) DO
      WITH v = caps[i].var DO
        IF NOT Scope.Encloses (v.scope, p.syms) THEN
          CaptureAnalysis.Remove (ca, v);
        END;
      END;
    END;
  END FilterOwnScope;

PROCEDURE NestedCaptures (p: T): CaptureAnalysis.T =
  (* The variables of enclosing procedures that nested procedure p uses: its
     lambda-lifted capture parameters.  The one computation behind
     PreRegisterNestedCaptures, GenBodyMSIR and GenBody's MSIR retry, so all
     three agree on p's signature. *)
  VAR ca := CaptureAnalysis.New ();
  BEGIN
    Stmt.Capture (p.block, ca);
    CaptureOwnScopeInits (p, ca);
    FilterOwnScope (p, ca);
    RETURN ca;
  END NestedCaptures;

(* Scope.ForEachValue visitor (pass 1): pre-register a nested procedure's
   capture list BEFORE any sibling body is compiled, so a call to a not-yet-
   compiled sibling passes the right capture args.  Pure analysis — no MSIR
   emission. *)
PROCEDURE PreRegisterNestedCaptures (v: Value.T) =
  VAR p: T;
  BEGIN
    IF Value.ClassOf (v) # Value.Class.Procedure THEN RETURN END;
    p := v;
    (* Once p's body is compiled its capture parameters are fixed, and its
       call sites must keep passing that list. *)
    IF p.body # NIL
       AND NOT (p.cg_proc # NIL AND MSIRBuilder.HasBody (p.cg_proc)) THEN
      SetCaptures (p, CaptureAnalysis.GetCaptures (NestedCaptures (p)));
    END;
  END PreRegisterNestedCaptures;

VAR capturesGrew := FALSE;
  (* set by SetCaptures when a procedure's capture count changes: another
     round of PreRegisterScopeCapturesMSIR's fixpoint is needed *)

PROCEDURE SetCaptures (p: T;  caps: REF ARRAY OF CaptureAnalysis.Capture) =
  VAR oldN, newN := 0;
  BEGIN
    IF p.captures # NIL THEN oldN := NUMBER (p.captures^) END;
    IF caps # NIL THEN newN := NUMBER (caps^) END;
    IF newN # oldN THEN capturesGrew := TRUE END;
    p.captures := caps;
  END SetCaptures;

PROCEDURE Captures (t: T): REF ARRAY OF CaptureAnalysis.Capture =
  BEGIN
    IF (t = NIL) THEN RETURN NIL END;
    RETURN t.captures;
  END Captures;

(* EXPORTED *)
PROCEDURE CaptureCallee (v: Value.T;  ca: CaptureAnalysis.T) =
  (* Example: P0_0 calls Dump0, which needs P0.LVisitNo; adding Dump0's
     captures to P0_0's makes P0 pass LVisitNo to P0_0, which passes it on
     to Dump0.  t's captures are those of the latest pre-registration
     round, which grow to a fixpoint (PreRegisterScopeCapturesMSIR).
     A global is not lambda-lifted: it is always reached through its own
     binding, and as a capture it would hide that binding's address from a
     caller that writes it (a VAR argument). *)
  VAR t: T := v;  type: Type.T;  global, indirect, traced: BOOLEAN;
  BEGIN
    IF NOT IsNested (t) OR t.captures = NIL THEN RETURN END;
    FOR i := 0 TO LAST (t.captures^) DO
      Variable.Split (t.captures[i].var, type, global, indirect, traced);
      IF NOT global THEN
        CaptureAnalysis.Note (ca, t.captures[i].var, t.captures[i].written);
      END;
    END;
  END CaptureCallee;

(* EXPORTED *)
PROCEDURE CapturesMSIR (t: T): REF ARRAY OF MSIRBuilder.Capture =
  BEGIN
    RETURN ToMSIR (Captures (t));
  END CapturesMSIR;

(* The captures caps as the builder takes them: each one's binding, the
   MSIR type of its storage, then its value's ZType if a read-only scalar
   passes by value (as the types were first translated, capture by
   capture), and its parameter's name. *)
PROCEDURE ToMSIR (caps: REF ARRAY OF CaptureAnalysis.Capture)
  : REF ARRAY OF MSIRBuilder.Capture =
  VAR r: REF ARRAY OF MSIRBuilder.Capture;
  BEGIN
    IF caps = NIL THEN RETURN NIL END;
    r := NEW (REF ARRAY OF MSIRBuilder.Capture, NUMBER (caps^));
    FOR i := 0 TO LAST (caps^) DO
      WITH c = caps[i], v = c.var, m = r[i] DO
        m.var     := Variable.CGVar (v);
        m.written := c.written;
        m.storage := MSIRType.Translate (Variable.StorageType (v));
        m.value   := NIL;
        IF NOT MSIRBuilder.CapturedBitField (m.var) AND NOT c.written
           AND m.storage # NIL AND MSIRBuilder.IsScalarType (m.storage) THEN
          m.value := MSIRType.ComputeType (Value.TypeOf (v));
        END;
        m.name    := "c." & Value.GlobalName (v, dots := FALSE, with_module := FALSE);
      END;
    END;
    RETURN r;
  END ToMSIR;

(* Externally dispatched-to: a procedure named from a nested procedure, as
   a value or called: building its closure, or calling it, needs its own
   captures, so the naming procedure captures them too, with the hidden
   variable of the scope t is declared in, whose address the closure holds
   (FrameVar), by reference.  Without this, a variable only the inner
   procedure uses was missing from the enclosing procedure's map (B35:
   caltech-other/magic MagCell.FlatMapAll.Recurse). *)
PROCEDURE Capture (t: T;  ca: CaptureAnalysis.T;  <*UNUSED*> written: BOOLEAN) =
  BEGIN
    IF t.frameVar # NIL THEN CaptureAnalysis.Note (ca, t.frameVar, TRUE) END;
    IF t.captures = NIL THEN RETURN END;
    FOR k := 0 TO LAST (t.captures^) DO
      CaptureAnalysis.Note (ca, t.captures[k].var, t.captures[k].written);
    END;
  END Capture;

(* Pre-register nested-proc captures, iterating to a FIXPOINT.  Transitive
   captures — a sibling call pulling in the callee's own captures (NoteCapture ->
   CaptureCallee) — propagate one hop per round, so a chain bar->foo->baz needs
   as many rounds as its depth.  Two fixed rounds handled only 2-hop chains and
   missed p035's coco (a capture reached `bar` only on a later round, so its
   closure shim was built with too few capture args -> msir-verify arg-count
   mismatch).  Capture sets grow monotonically (rounds only ADD transitive
   captures), so iterate until a round changes nothing; bounded for safety. *)
PROCEDURE PreRegisterScopeCapturesMSIR (syms: Scope.T) =
  (* Covers every procedure declared within syms at any depth, not only those
     declared directly in it: a procedure declared in an inner block of a
     nested procedure P adds its captures to P's (when P calls it), so it must
     be registered before P's own captures are computed. *)
  CONST MaxRounds = 64;
  VAR round := 0;  scopes: Scope.List;
  BEGIN
    IF syms = NIL OR NOT MSIRBuilder.InProc () THEN RETURN END;
    scopes := Scope.Within (syms);
    FOR i := 0 TO LAST (scopes^) DO  (* seed direct caps *)
      Scope.ForEachValue (scopes[i], PreRegisterNestedCaptures);
    END;
    LOOP
      capturesGrew := FALSE;
      FOR i := 0 TO LAST (scopes^) DO
        Scope.ForEachValue (scopes[i], PreRegisterNestedCaptures);
      END;
      INC (round);
      IF NOT capturesGrew OR round >= MaxRounds THEN EXIT END;
    END;
  END PreRegisterScopeCapturesMSIR;

(* Scope.ForEachValue visitor (pass 2): compile the MSIR body of a nested
   procedure declared in an enclosing proc's scope.  Non-procedure values
   (formals) and bodyless procs (external/imported) are skipped.  GenBodyMSIR's
   own HasBody guard prevents recompiling an already-emitted body. *)
(* lang_init_msir: a nested procedure's MSIR body is compiled inline, in the
   enclosing procedure's MSIR context, when Scope.InitValuesMSIR reaches it. *)
PROCEDURE LangInitMSIR (p: T) =
  BEGIN
    IF p.body # NIL AND p.body.level > 0 AND MSIRBuilder.InProc () THEN
      GenBodyMSIR (p);
    END;
  END LangInitMSIR;

(* The end of p's body: where the body falls through, by the statements'
   outcomes, what follows is at the END line, so that the return EndProc
   adds for a proper procedure is there and a debugger stops at END, not
   on the last statement; for a function, the warning and the
   NoReturnValue fault.  Nothing if the code's end is closed. *)
PROCEDURE EndBodyMSIR (p: T) =
  BEGIN
    IF NOT MSIRBuilder.InProc () OR MSIRBuilder.CurrentBlockTerminated ()
       OR NOT (Stmt.Outcome.FallThrough IN Stmt.GetOutcome (p.block)) THEN
      RETURN;
    END;
    (* the warning at the scanner's position before it moves to END, where
       the CG walk gave it *)
    IF ProcType.Result (p.signature) # NIL THEN
      Error.WarnID (1, p.name, "function may not return a value");
    END;
    Scanner.offset := p.end_origin;
    MSIRBuilder.GenLocation ();
    IF ProcType.Result (p.signature) # NIL AND Host.doReturnChk THEN
      MSIRBuilder.EmitFault (ORD (M3CG.RuntimeError.NoReturnValue));
    END;
  END EndBodyMSIR;

PROCEDURE GenBodyMSIR (p: T) =
  VAR ca: CaptureAnalysis.T;  outerTraces: Tracer.Saved;  save: INTEGER;
  BEGIN
    (* Guard against double compilation: a second call would bind p again
       with wrong captures (including variables accessible as formals/locals
       in the current proc). *)
    (* Skip only if p's body is ALREADY compiled (>= 1 block).  A bodyless
       forward stub (p called by an earlier-compiled sibling) must NOT be
       skipped — BeginProc reuses the stub and fills it in.  Capture
       pre-registration (PreRegisterNestedCaptures) ensures the sibling's call
       passed the matching capture args, so the reused stub's signature aligns. *)
    IF p.cg_proc # NIL AND MSIRBuilder.HasBody (p.cg_proc) THEN RETURN END;
    (* Scan the nested proc body to collect up-level variable captures, then
       remove p's own formals/locals whose up_level flag was set by nested procs
       referencing them — they live in p's own frame and are not captures of p. *)
    ca := NestedCaptures (p);
    (* Use the canonical Value.GlobalName — the SAME name the call site uses via
       CGName (Value.GlobalName(v, dots:=FALSE)).  It is
       already fully qualified (module + enclosing procs + a scope number that
       disambiguates shadowed same-named siblings), so the definition and every
       call agree by construction.  The old code passed the short name and let
       BeginProc reconstruct a parent-prefixed name, which omitted the scope
       number and so diverged from the call site for shadowed nested procs (e.g.
       p035's repeated `bar`/`foo` in `coco`) — an MSIR-FAIL undefined symbol. *)
    (* p's source position, as GenBody's: BeginProc takes the procedure's
       line from the scanner, which is still at the enclosing procedure's
       header (its scope's initialization reached p).  Restored at the end
       for the rest of the enclosing scope. *)
    save := Scanner.offset;
    Scanner.offset := p.origin;
    IF NOT BeginMSIR (p, Value.GlobalName (p, dots := FALSE), ca) THEN
      Scanner.offset := save;  RETURN
    END;
    EmitDeclarations (p);
    MSIRBuilder.SetCallConv (MSIRType.CallConv (p.signature));
    SetCGProc (p, MSIRBuilder.CurrentProc ());
    SetCaptures (p, CaptureAnalysis.GetCaptures (ca));
    NoteRaisesMSIR (p);
    (* The enclosing procedure's <*TRACE*> calls stay with it. *)
    outerTraces := Tracer.Suspend ();
    (* Compile p's OWN nested procedures inline first.  Nested procs live in
       p.syms (the procedure scope), not p.block's scope; as for a top-level
       proc, Scope.InitValuesMSIR (p.syms) below compiles them
       (LangInitMSIR -> GenBodyMSIR).  Without that a doubly-nested proc (R
       in Q in P) was declared and called but never defined — an MSIR-FAIL
       "missing nested-proc symbol".  First every nested proc's captures are
       pre-registered, so a sibling compiled before its callee still passes
       the right capture args (mutual/forward references among siblings),
       with the TRANSITIVE captures of sibling calls (e.g. P0_0 calling Dump0
       which needs P0.LVisitNo — UserProc.Capture adds Dump0's captures to
       P0_0's set once Dump0's are set). *)
    PreRegisterScopeCapturesMSIR (p.syms);  (* transitive captures to a fixpoint *)
    (* p's nested procedures, then its locals' initialization. *)
    (* p's procedure frame on Marker, as GenBody pushes it (D29a). *)
    Marker.PushProcedure (ProcType.Result (p.signature), p.result,
                          ProcType.CallConv (p.signature));
    TRY
      Scope.InitValuesMSIR (p.syms);
      Coverage.CountProcedureMSIR (p);
      TRY
        Stmt.CompileMSIR (p.block);
      EXCEPT ELSE
        MSIRBuilder.Abandon ("uncaught exception in procedure body MSIR compilation");
      END;
      EndBodyMSIR (p);
    FINALLY
      Marker.Pop ();
    END;
    Tracer.Resume (outerTraces);
    MSIRBuilder.EndProc ();
    Scanner.offset := save;
  END GenBodyMSIR;

PROCEDURE ToExpr (t: T): Expr.T =
  BEGIN
    RETURN ProcExpr.New (t);
  END ToExpr;

PROCEDURE IsNested (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND (t.body # NIL) AND (t.body.level # 0);
  END IsNested;

PROCEDURE EmitDecl (x: Body) =
  BEGIN
    Value.Declare (x.self);
  END EmitDecl;

PROCEDURE EmitBody (x: Body) =
  VAR p: T := x.self;
  BEGIN
    IF (x.level <= 0) OR (NOT Host.inline_nested_procs) THEN
      GenBody (p);
    END;
  END EmitBody;

PROCEDURE GenBody (p: T) =
  VAR
    tresult  : Type.T;
    zz       : Scope.T;
    cconv    : M3CG.CallingConvention;
    msirSkip : BOOLEAN;
    outer    : Tracer.T := NIL;
  BEGIN
    IF (Host.inline_nested_procs)
      AND (p.body # NIL) AND (p.body.level > 0) THEN
      (* The outer procedure's pending traces belong to the outer
         procedure, after its own initializations, in their order: set
         them aside while this one is compiled, inside the outer's
         initialization.  Emitting them here put a formal's trace after a
         local's that was scheduled first (p313, gcc backend). *)
      outer := Tracer.SetAside ();
    END;

    (* MSIR compiles a nested procedure inline, from the MSIR walk of its
       parent's scope (LangInitMSIR -> GenBodyMSIR; D29), whatever
       inline_nested_procs says for the C walk.  So this MSIR half never
       compiles one. *)
    msirSkip := (p.body # NIL) AND (p.body.level > 0);

    Scanner.offset := p.origin;
    zz := Scope.Push (p.syms);
    tresult := ProcType.Result (p.signature);
    cconv   := ProcType.CallConv (p.signature);

    IF NOT msirSkip THEN
      EVAL BeginMSIR (p, Value.GlobalName (p, dots := FALSE, with_module := TRUE),
                      NIL);
      IF MSIRBuilder.InProc () THEN
        EmitDeclarations (p);
        MSIRBuilder.SetCallConv (MSIRType.CallConv (p.signature));
        SetCGProc (p, MSIRBuilder.CurrentProc ());
        NoteRaisesMSIR (p);
      END;
    END;
    Scope.Enter (p.syms);

    (* Pre-register nested proc captures so sibling calls work: direct
       captures, then the transitive captures needed when one sibling calls
       another (e.g. P0_0 calling Dump0 needing P0.LVisitNo).
       UserProc.Capture adds the callee's captures to the caller's set once
       the callee's are set.  Must run before Scope.InitValuesMSIR, which
       triggers LangInitMSIR → GenBodyMSIR for each nested proc. *)
    IF NOT msirSkip AND MSIRBuilder.InProc () THEN
      PreRegisterScopeCapturesMSIR (p.syms);  (* transitive captures to a fixpoint *)
    END;
    (* The MSIR walk's initialization of p's scope (nested procedures'
       bodies and locals' initial values), then its body, inside the
       procedure's frame on Marker (D29a). *)
    Marker.PushProcedure (tresult, p.result, cconv);
    TRY
      IF NOT msirSkip AND MSIRBuilder.InProc () THEN
        Scope.InitValuesMSIR (p.syms);
      END;

      IF NOT msirSkip AND MSIRBuilder.InProc () THEN
        Coverage.CountProcedureMSIR (p);
        TRY
          Stmt.CompileMSIR (p.block);
        EXCEPT ELSE
          MSIRBuilder.Abandon ("uncaught exception in procedure body MSIR compilation");
        END;
        EndBodyMSIR (p);
      END;
    FINALLY
      Marker.Pop ();
    END;
    IF NOT msirSkip THEN
      MSIRBuilder.EndProc ();
    END;
    Scope.Pop (zz);
    Tracer.Restore (outer);
  END GenBody;

(* p's RAISES clause is enforced when Host.doRaisesChk holds and p's body
   can raise an exception the clause doesn't list (needs_raises), under
   ex_frame or ex_stack alike; the lowering decides what that takes. *)
PROCEDURE NoteRaisesMSIR (t: T) =
  VAR raises: ESet.T;  l: ESet.EList;  n := 0;
      excs: REF ARRAY OF MSIR.ExcDesc;
  BEGIN
    IF (NOT Host.doRaisesChk) OR (NOT t.needs_raises) THEN RETURN END;
    IF MSIRBuilder.CurrentProc () = NIL THEN RETURN END;
    raises := ProcType.Raises (t.signature);
    IF ESet.RaisesAny (raises) THEN RETURN END;
    l := ESet.ListE (raises);
    WHILE l # NIL DO INC (n);  l := l.next END;
    excs := NEW (REF ARRAY OF MSIR.ExcDesc, n);
    l := ESet.ListE (raises);
    FOR i := 0 TO n - 1 DO
      excs[i] := Exceptionz.DescMSIR (l.e);
      IF excs[i] = NIL THEN RETURN END;
      l := l.next;
    END;
    MSIRBuilder.SetProcRaises (excs^);
  END NoteRaisesMSIR;

PROCEDURE Redefined (t: T;  other: Value.T;) =
  VAR save: INTEGER;
  BEGIN
    save := Scanner.offset;
    IF (other = NIL)
      THEN Scanner.offset := t.origin;
      ELSE Scanner.offset := MIN (t.origin, other.origin);
    END;
    Error.ID (t.name, "procedure redefined");
    Scanner.offset := save;
  END Redefined;

PROCEDURE HasBody (t: T): BOOLEAN =
  BEGIN
    RETURN (t # NIL) AND (t.body # NIL);
  END HasBody;

PROCEDURE AddFPTag (t: T;  VAR x: M3.FPInfo): CARDINAL =
  BEGIN
    ValueRep.FPStart (t, x, "PROCEDURE ", 0, global := TRUE);
    RETURN 1;
  END AddFPTag;

PROCEDURE FPType (t: T): Type.T =
  BEGIN
    IF (t.intf_peer = NIL)
      THEN RETURN t.signature;
      ELSE RETURN t.intf_peer.signature;
    END;
  END FPType;

BEGIN
  debug := RTParams.IsPresent ("m3front-debug-procedure");
END Procedure.
