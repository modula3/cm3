(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TryStmt.m3                                            *)
(* Last modified on Tue May 23 15:36:40 PDT 1995 by kalsow     *)
(*      modified on Fri Oct  5 06:40:21 1990 by muller         *)

MODULE TryStmt;

IMPORT M3ID, M3CG, Variable, Scope, Exceptionz, Value, Error, Marker;
IMPORT Type, Stmt, StmtRep, TryFinStmt, Token;
IMPORT Scanner, ESet, Tracer;
IMPORT MSIR, MSIRBuilder, MSIRType, CaptureAnalysis;
FROM Scanner IMPORT Match, MatchID, GetToken, Fail, cur;
FROM M3 IMPORT QID;

TYPE
  P = Stmt.T OBJECT
        scope     : Scope.T;
        body      : Stmt.T;
        h_origin  : INTEGER;
        handles   : Handler;
        hasElse   : BOOLEAN;
        elseBody  : Stmt.T;
        handled   : ESet.T;
      OVERRIDES
        check       := Check;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

TYPE
  Handler = REF RECORD
              next   : Handler;
              tags   : Except;
              type   : Type.T;
              var    : Variable.T;
              scope  : Scope.T;
              body   : Stmt.T;
              origin : INTEGER;
            END;

TYPE
  Except = REF RECORD
             next : Except;
             name : QID;
             obj  : Value.T;
           END;
PROCEDURE Parse (): Stmt.T =
  TYPE TK = Token.T;
  VAR s: Stmt.T;  p: P;  bar: BOOLEAN;  here := Scanner.offset;
  BEGIN
    Match (TK.tTRY);
    s := Stmt.Parse ();
    IF (cur.token = TK.tFINALLY) THEN
      s := TryFinStmt.Parse (s);
      s.origin := here;
      RETURN s;
    END;

    p := NEW (P);
    StmtRep.Init (p);
    p.origin   := here;
    p.scope    := Scope.Top ();
    p.body     := s;
    p.hasElse  := FALSE;
    p.elseBody := NIL;
    p.handled  := NIL;
    p.handles  := NIL;

    Match (TK.tEXCEPT);
    p.h_origin := Scanner.offset;
    bar := (cur.token = TK.tBAR);
    IF (bar) THEN GetToken (); (* | *)  END;
    LOOP
      IF (cur.token = TK.tELSE) THEN EXIT END;
      IF (cur.token = TK.tEND) THEN EXIT END;
      bar := FALSE;
      ParseHandler (p);
      IF (cur.token # TK.tBAR) THEN EXIT END;
      bar := TRUE; GetToken (); (* | *)
    END;

    ReverseHandlers (p);
    IF (bar) THEN
      Fail ("missing handler");
    END;

    IF (cur.token = TK.tELSE) THEN
      GetToken (); (* ELSE *)
      p.hasElse := TRUE;
      p.elseBody := Stmt.Parse ();
    END;

    Match (TK.tEND);
    RETURN p;
  END Parse;

PROCEDURE ParseHandler (p: P) =
  TYPE TK = Token.T;
  VAR h: Handler;  e: Except;  id: M3ID.T;  trace: Tracer.T;
  VAR u: BOOLEAN := FALSE; (* Exception argument Id has UNUSED pragma. *)
  BEGIN
    h := NEW (Handler);
    h.next   := p.handles;  p.handles := h;
    h.tags   := NIL;
    h.type   := NIL;
    h.var    := NIL;
    h.scope  := NIL;
    h.body   := NIL;
    h.origin := Scanner.offset;
    LOOP
      e := NEW (Except);
      e.next := h.tags;  h.tags := e;
      e.obj  := NIL;
      e.name.module := M3ID.NoID;
      e.name.item   := MatchID ();
      IF (cur.token = TK.tDOT) THEN
        GetToken (); (* . *)
        e.name.module := e.name.item;
        e.name.item   := MatchID ();
      END;
      IF (cur.token # TK.tCOMMA) THEN EXIT END;
      GetToken (); (* , *)
    END;
    IF (cur.token = TK.tLPAREN) THEN
      GetToken (); (* ( *)
      IF cur.token = TK.tUNUSED THEN
        u := TRUE;
        GetToken (); (* UNUSED *)
        Match (TK.tENDPRAGMA);
      END;
      id := MatchID ();
      trace := Variable.ParseTrace ();
      Match (TK.tRPAREN);
      h.var := Variable.New (id, u);
      h.scope := Scope.New1 (h.var);
      Variable.BindTrace (h.var, trace);
      Match (TK.tIMPLIES);
      h.body := Stmt.Parse ();
      Scope.PopNew ();
    ELSE
      Match (TK.tIMPLIES);
      h.body := Stmt.Parse ();
    END;
  END ParseHandler;

PROCEDURE ReverseHandlers (p: P) =
  VAR h1, h2, h3: Handler;
  BEGIN
    h1 := p.handles;
    h3 := NIL;
    WHILE (h1 # NIL) DO
      h2 := h1.next;
      h1.next := h3;
      h3 := h1;
      h1 := h2;
    END;
    p.handles := h3;
  END ReverseHandlers;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR h: Handler;  handled: ESet.T;
  BEGIN
    h := p.handles;
    WHILE (h # NIL) DO CheckLabels (h, p.scope, cs); h := h.next; END;

    IF (p.hasElse) THEN
      Marker.PushTryElse (M3CG.No_label, M3CG.No_label, M3CG.No_label, NIL);
      handled := ESet.NewAny ();
    ELSE
      handled := ESet.NewEmpty (p.scope);
      h := p.handles;
      WHILE (h # NIL) DO PushRaises (h, handled); h := h.next; END;
      p.handled := handled;
      Marker.PushTry (M3CG.No_label, M3CG.No_label, M3CG.No_label, NIL, handled);
    END;
    ESet.TypeCheck (handled);

    ESet.Push (cs, handled, NIL, stop := FALSE);
    Stmt.TypeCheck (p.body, cs);
    ESet.Pop  (cs, handled, NIL, stop := FALSE);
    Marker.Pop ();

    (* check each handler *)
    PushHandler (NIL, 0, FALSE);
      h := p.handles;
      WHILE (h # NIL) DO CheckHandler (h, cs); h := h.next; END;
      Stmt.TypeCheck (p.elseBody, cs);
    PopHandler ();
  END Check;

PROCEDURE CheckLabels (h: Handler;  scope: Scope.T;  VAR cs: Stmt.CheckState) =
  VAR e: Except;  obj: Value.T;  t: Type.T;
  BEGIN
    Scanner.offset := h.origin;
    e := h.tags;
    WHILE (e # NIL) DO
      obj := Scope.LookUpQID (scope, e.name);
      IF (obj = NIL) THEN Error.QID (e.name, "undefined") END;
      e.obj := obj;
      Value.TypeCheck (obj, cs);
      IF (Value.ClassOf (obj) # Value.Class.Exception) THEN
        Error.QID (e.name, "is not an exception");
      ELSE
        IF (h.scope # NIL) THEN
          t := Exceptionz.ArgType (obj);
          IF (e = h.tags) THEN (* first one *)
            h.type := t;
          ELSIF NOT Type.IsEqual (t, h.type, NIL) THEN
            Error.Msg ("exceptions have incompatible types");
          END;
        END;
      END;
      e := e.next;
    END;
  END CheckLabels;

PROCEDURE PushRaises (h: Handler;  handled: ESet.T) =
  VAR e: Except;
  BEGIN
    Scanner.offset := h.origin;
    e := h.tags;
    WHILE (e # NIL) DO
      ESet.Add (handled, e.name, e.obj);
      e := e.next;
    END;
  END PushRaises;

PROCEDURE CheckHandler (h: Handler;  VAR cs: Stmt.CheckState) =
  VAR zz: Scope.T;
  BEGIN
    Scanner.offset := h.origin;
    IF (h.scope # NIL) THEN
      IF (h.type = NIL) THEN
        Error.Msg ("exception(s) don\'t have a return argument");
      END;
      Variable.BindType (h.var, h.type, indirect := FALSE, readonly := FALSE,
                         needs_init := FALSE, open_array_ok := FALSE);
      IF Exceptionz.ArgByReference (h.type) THEN
        Variable.NeedsAddress (h.var);
      END;
      Scope.TypeCheck (h.scope, cs);
      zz :=Scope.Push (h.scope);
        Stmt.TypeCheck (h.body, cs);
        Scope.WarnUnused (h.scope);
      Scope.Pop (zz);
    ELSE
      Stmt.TypeCheck (h.body, cs);
    END;
  END CheckHandler;

PROCEDURE CompileMSIR (p: P) =
  (* TRY body EXCEPT handlers [ELSE elseBody] END as EH scopes (D26): the
     body is an Except scope; each handler's code is a Handler scope it owns;
     the lowering (MSIREH) builds landing pads and dispatch.  Modula-3's EXIT
     and RETURN are exceptions, so with an ELSE, an EXIT or RETURN in the body
     goes to the ELSE code too (Marker.PushTryElse); the exception path reaches it
     through the ELSE handler. *)
  VAR
    outer, s, hs : MSIR.Scope;
    body, merge, elseCode, entry : MSIR.Block := NIL;
    actSlot : MSIR.Value := NIL;
    h  : Handler;
    e  : Except;
    mt : MSIR.T;
  BEGIN
    IF NOT MSIRBuilder.InProc() THEN RETURN END;
    IF p.handles = NIL AND NOT p.hasElse THEN
      Stmt.CompileMSIR(p.body);
      RETURN;
    END;

    outer := MSIRBuilder.CurrentScope();
    merge := MSIRBuilder.NewBlock("try.merge");
    IF p.hasElse THEN elseCode := MSIRBuilder.NewBlock("try.else") END;

    (* The protected body. *)
    s := MSIRBuilder.NewScope(MSIR.ScopeKind.Except, outer);
    EVAL MSIRBuilder.SetScope(s);
    body := MSIRBuilder.NewBlock("try.body");
    MSIR.ScopeSetEntry(s, body);
    IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
      MSIR.BuildBr(MSIRBuilder.CurrentBlock(), body, ARRAY OF MSIR.Value{});
    END;
    MSIRBuilder.SetCurrentBlock(body);
    IF p.hasElse THEN
      (* For Compiler.ThisException in the ELSE code: the activation of the
         exception that entered it, NIL if an EXIT or RETURN did. *)
      actSlot := MSIR.BuildAlloca(body, "", MSIR.TPtr(MSIR.TVoid()));
      MSIR.BuildStore(body, MSIR.ConstNil(MSIR.TPtr(MSIR.TVoid())), actSlot);
    END;
    (* As Compile: the protected body's frame on Marker (D29a). *)
    IF p.hasElse
      THEN Marker.PushTryElse(msirElse := elseCode, msirScope := s);
      ELSE Marker.PushTry(ex := p.handled, msirScope := s);
    END;
    Stmt.CompileMSIR(p.body);
    Marker.Pop();
    IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
      MSIRBuilder.EmitGoto(merge, ARRAY OF MSIR.Value{});
    END;

    (* Handlers: one Handler scope each, entered with the exception's
       argument when it has one. *)
    h := p.handles;
    WHILE h # NIL DO
      hs := MSIRBuilder.NewScope(MSIR.ScopeKind.Handler, outer, s);
      EVAL MSIRBuilder.SetScope(hs);
      (* The entry takes the argument only if the handler binds it, which
         Modula-3 allows only when every exception named has that type. *)
      mt := NIL;
      IF h.scope # NIL AND h.tags # NIL
         AND Exceptionz.ArgType(h.tags.obj) # NIL THEN
        mt := MSIRType.Translate(Exceptionz.ArgType(h.tags.obj));
      END;
      IF mt # NIL
        THEN entry := MSIRBuilder.NewBlockWithParam("h.entry", "arg", mt);
        ELSE entry := MSIRBuilder.NewBlock("h.entry");
      END;
      MSIR.ScopeSetEntry(hs, entry);
      e := h.tags;
      WHILE e # NIL DO
        MSIR.ScopeAddHandler(s, Exceptionz.DescMSIR(e.obj), entry);
        e := e.next;
      END;
      MSIRBuilder.SetCurrentBlock(entry);
      Scanner.offset := h.origin;
      MSIRBuilder.GenLocation();
      IF h.scope # NIL THEN
        (* EXCEPT E(v) => ...: bind v, a local of the handler's scope. *)
        Scope.Enter(h.scope);
        VAR container: MSIR.Value;
            varAddr := Variable.LoadLValue(h.var, container);
            argVal  : MSIR.Value;
        BEGIN
          IF mt # NIL AND varAddr # NIL THEN
            argVal := MSIR.BlockParamValue(entry, 0);
            VAR slotEltT := MSIR.EltType(MSIR.ValueType(varAddr));
            BEGIN
              IF NOT MSIR.Equal(MSIR.ValueType(argVal), slotEltT) THEN
                argVal := MSIRBuilder.CoerceToMSIR(entry, argVal, slotEltT);
              END;
            END;
            MSIR.BuildStore(entry, argVal, varAddr);
            (* The argument comes from the activation in the heap: a record
               or array holding traced references takes the block read
               barrier on the handler's copy (#1388), as Compile's does. *)
            VAR argT := Exceptionz.ArgType(h.tags.obj);
            BEGIN
              IF Type.IsStructured(argT) THEN
                MSIRBuilder.EmitLoadBlock(varAddr, MSIRType.BlockMap (argT));
              END;
            END;
          END;
        END;
        Variable.ScheduleTrace(h.var);
      END;
      PushHandlerMSIR(NIL);
      Stmt.CompileMSIR(h.body);
      PopHandler();
      IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
        MSIRBuilder.EmitGoto(merge, ARRAY OF MSIR.Value{});
      END;
      h := h.next;
    END;

    (* ELSE: its handler goes straight to the ELSE code, which EXIT and
       RETURN in the body also reach, recording its activation. *)
    IF p.hasElse THEN
      hs := MSIRBuilder.NewScope(MSIR.ScopeKind.Handler, outer, s);
      EVAL MSIRBuilder.SetScope(hs);
      entry := MSIRBuilder.NewBlock("else.entry");
      MSIR.ScopeSetEntry(hs, entry);
      MSIR.ScopeAddHandler(s, NIL, entry);
      MSIRBuilder.SetCurrentBlock(entry);
      Scanner.offset := p.h_origin;
      MSIRBuilder.GenLocation();
      MSIR.BuildStore(entry, MSIR.BuildHandlerActivation(entry, ""), actSlot);
      MSIRBuilder.EmitGoto(elseCode, ARRAY OF MSIR.Value{});
      EVAL MSIRBuilder.SetScope(outer);
      MSIRBuilder.SetCurrentBlock(elseCode);
      PushHandlerMSIR(actSlot);
      Stmt.CompileMSIR(p.elseBody);
      PopHandler();
      IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
        MSIR.BuildBr(MSIRBuilder.CurrentBlock(), merge, ARRAY OF MSIR.Value{});
      END;
    END;

    EVAL MSIRBuilder.SetScope(outer);
    MSIRBuilder.SetCurrentBlock(merge);
  END CompileMSIR;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  VAR h: Handler;  oc := Stmt.GetOutcome (p.body);
  BEGIN
    IF (p.hasElse) THEN
      (* EXITs and RETURNs from the body are caught by the ELSE clause *)
      oc := oc - Stmt.Outcomes {Stmt.Outcome.Returns, Stmt.Outcome.Exits};
    END;

    h := p.handles;
    WHILE (h # NIL) DO
      oc := oc + Stmt.GetOutcome (h.body);
      h := h.next;
    END;

    IF (p.hasElse) THEN
      oc := oc + Stmt.GetOutcome (p.elseBody)
    END;

    RETURN oc;
  END GetOutcome;

(*------------------------------- handler info for Compiler.ThisException ---*)

TYPE
  HandlerInfo = RECORD
    info   : M3CG.Var;
    offset : INTEGER;
    direct : BOOLEAN;
    msirActSlot: MSIR.Value;  (* NIL: handler.activation *)
  END;

VAR (* for "Compiler.ThisException()" *)
  tos   : INTEGER := 0;
  stack : ARRAY [0..50] OF HandlerInfo;

PROCEDURE PushHandler (info: M3CG.Var;  offset: INTEGER;   direct: BOOLEAN) =
  BEGIN
    WITH z = stack [tos] DO
      z.info   := info;
      z.offset := offset;
      z.direct := direct;
      z.msirActSlot := NIL;
    END;
    INC (tos);
  END PushHandler;

PROCEDURE PushHandlerMSIR (actSlot: MSIR.Value) =
  BEGIN
    PushHandler (NIL, 0, FALSE);
    stack[tos-1].msirActSlot := actSlot;
  END PushHandlerMSIR;

PROCEDURE ActivationMSIR (): MSIR.Value =
  VAR b := MSIRBuilder.CurrentBlock ();
  BEGIN
    IF (tos > 0) AND (stack[tos-1].msirActSlot # NIL) THEN
      RETURN MSIR.BuildLoad (b, "", MSIR.TPtr (MSIR.TVoid ()),
                             stack[tos-1].msirActSlot);
    END;
    RETURN MSIR.BuildHandlerActivation (b, "");
  END ActivationMSIR;

PROCEDURE PopHandler () =
  BEGIN
    DEC (tos);
    stack[tos].info := NIL;
    stack[tos].msirActSlot := NIL;
  END PopHandler;

PROCEDURE InHandler (): BOOLEAN =
  BEGIN
    RETURN (tos > 0);
  END InHandler;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  VAR h := p.handles;
  BEGIN
    Stmt.Capture (p.body, ca);
    WHILE h # NIL DO
      Stmt.Capture (h.body, ca);
      (* h.var is the exception value binding — local to the handler *)
      h := h.next;
    END;
    Stmt.Capture (p.elseBody, ca);
  END Capture;

BEGIN
END TryStmt.
