(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: TryFinStmt.m3                                         *)
(* Last modified on Fri May 19 07:50:09 PDT 1995 by kalsow     *)
(*      modified on Thu Dec  5 17:19:13 PST 1991 by muller     *)

MODULE TryFinStmt;

IMPORT M3ID, CG, Token, Scanner, Stmt, StmtRep, Marker, Target, Type, Addr;
IMPORT ProcBody, Scope, Fmt, TryStmt, Module;
IMPORT Jmpbufs;
IMPORT MSIR, MSIRBuilder, CaptureAnalysis;
FROM Stmt IMPORT Outcome;

TYPE
  P = Stmt.T OBJECT
        body     : Stmt.T;
        finally  : Stmt.T;
        forigin  : INTEGER;
        viaProc  : BOOLEAN;
        scope    : Scope.T;
        handler  : HandlerProc;
        jmpbufs  : Jmpbufs.Try;
      OVERRIDES
        check       := Check;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

TYPE
  HandlerProc = ProcBody.T OBJECT
    self: P;
    activation: CG.Var;
    jmpbufs : Jmpbufs.Proc;
  OVERRIDES
    gen_decl := EmitDecl;
    gen_body := EmitBody;
  END;

VAR
  last_name : INTEGER := 0;
  next_uid  : INTEGER := 0;

PROCEDURE Parse (body: Stmt.T;  ): Stmt.T =
  TYPE TK = Token.T;
  VAR p := NEW (P);
  BEGIN
    StmtRep.Init (p);
    p.body := body;
    Scanner.Match (TK.tFINALLY);
    p.forigin := Scanner.offset;
    IF Target.Has_stack_walker THEN
      p.viaProc := FALSE;
      p.scope   := NIL;
      p.finally := Stmt.Parse ();
    ELSE
      p.handler := NEW (HandlerProc, self := p);
      ProcBody.Push (p.handler);
      p.scope := Scope.PushNew (TRUE, M3ID.NoID);
      p.finally := Stmt.Parse ();
      Scope.PopNew ();
      ProcBody.Pop ();
    END;
    Scanner.Match (TK.tEND);
    RETURN p;
  END Parse;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR zz: Scope.T;  oc: Stmt.Outcomes;  name: INTEGER;
  BEGIN
    Jmpbufs.CheckTry (cs.jmpbufs, p.jmpbufs);
    Marker.PushFinally (CG.No_label, CG.No_label, CG.No_label, NIL);
    Stmt.TypeCheck (p.body, cs);
    Marker.Pop ();
    TryStmt.PushHandler (NIL, 0, FALSE);
    IF Target.Has_stack_walker THEN
      Stmt.TypeCheck (p.finally, cs);
    ELSE
      oc := Stmt.GetOutcome (p.finally);
      IF (Stmt.Outcome.Exits IN oc) OR (Stmt.Outcome.Returns IN oc) THEN
        p.viaProc := FALSE;
        Stmt.TypeCheck (p.finally, cs);
      ELSE
        p.viaProc := TRUE;
        name := p.forigin MOD 10000;
        p.handler.name := HandlerName (name);
        IF (name = last_name) THEN
          INC (next_uid);
          p.handler.name := p.handler.name & "_" & Fmt.Int (next_uid);
        ELSE
          last_name := name;
          next_uid := 0;
        END;
        zz := Scope.Push (p.scope);
          p.handler.jmpbufs := Jmpbufs.CheckProcPush (cs.jmpbufs,
                                                      M3ID.Add (p.handler.name));
          Scope.TypeCheck (p.scope, cs);
          Stmt.TypeCheck (p.finally, cs);
          Jmpbufs.CheckProcPop (cs.jmpbufs, p.handler.jmpbufs);
        Scope.Pop (zz);
      END;
    END;
    TryStmt.PopHandler ();
  END Check;

PROCEDURE HandlerName (uid: INTEGER): TEXT =
  CONST Insert = ARRAY BOOLEAN OF TEXT { "_M3_LINE_", "_I3_LINE_" };
  BEGIN
    RETURN M3ID.ToText (Module.Name (NIL))
           & Insert [Module.IsInterface ()]
           & Fmt.Int (uid);
  END HandlerName;

PROCEDURE EmitDecl (x: HandlerProc) =
  VAR p := x.self;  par: CG.Proc := NIL;
  BEGIN
    IF (p.viaProc) THEN
      IF (x.parent # NIL) THEN par := x.parent.cg_proc; END;
      x.cg_proc := CG.Declare_procedure (M3ID.Add (x.name), 1, CG.Type.Void,
                                         x.level, Target.DefaultCall,
                                         exported := FALSE, parent := par);
      x.activation := CG.Declare_param (M3ID.NoID, Target.Address.size,
                                        Target.Address.align, CG.Type.Addr,
                                        Type.GlobalUID (Addr.T),
                                        in_memory := FALSE, up_level := FALSE,
                                        f := CG.Always);
    END;
  END EmitDecl;

PROCEDURE EmitBody (<*UNUSED*> x: HandlerProc) =
  BEGIN
    (* Nothing: the MSIR walk compiles the FINALLY inline, as an EH scope
       (D26), with or without -noinline_nested_procs. *)
  END EmitBody;

PROCEDURE CompileMSIR (p: P) =
  (* TRY body FINALLY finally END as EH scopes (D26): the body is a Finally
     scope, the finally a FinallyCode scope it owns, ending in end_finally.
     The lowering (MSIREH) runs the finally on every way out of the body and
     continues what entered it. *)
  BEGIN
    IF NOT MSIRBuilder.InProc() THEN RETURN END;
    EmitFinallyMSIR(p.body, p.finally, NIL, 0, 0);
  END CompileMSIR;

PROCEDURE EmitFinallyMSIR (body, finally: Stmt.T;  obj: MSIR.Value;
                           midx, objUid: INTEGER) =
  VAR
    outer := MSIRBuilder.CurrentScope();
    merge := MSIRBuilder.NewBlock("fin.done");
    s     := MSIRBuilder.NewScope(MSIR.ScopeKind.Finally, outer);
    fs    := MSIRBuilder.NewScope(MSIR.ScopeKind.FinallyCode, outer, s);
    try, fin: MSIR.Block;
  BEGIN
    (* The protected body. *)
    EVAL MSIRBuilder.SetScope(s);
    try := MSIRBuilder.NewBlock("fin.try");
    MSIR.ScopeSetEntry(s, try);
    IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
      MSIR.BuildBr(MSIRBuilder.CurrentBlock(), try, ARRAY OF MSIR.Value{});
    END;
    MSIRBuilder.SetCurrentBlock(try);
    (* As Compile, under ex_stack for LOCK too: the protected body's frame
       on Marker (D29a). *)
    Marker.PushFinally(msirScope := s);
    Stmt.CompileMSIR(body);
    Marker.Pop();
    IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
      MSIRBuilder.EmitGoto(merge, ARRAY OF MSIR.Value{});
    END;

    (* The FINALLY code, ending by resuming what entered it. *)
    EVAL MSIRBuilder.SetScope(fs);
    fin := MSIRBuilder.NewBlock("fin.code");
    MSIR.ScopeSetEntry(fs, fin);
    MSIR.ScopeSetFinally(s, fin);
    MSIRBuilder.SetCurrentBlock(fin);
    IF obj # NIL THEN
      EVAL MSIRBuilder.EmitMethodCall("", obj, midx, MSIR.TVoid(),
                                      ARRAY OF MSIR.Value{}, "release",
                                      objUid);
    ELSE
      Stmt.CompileMSIR(finally);  (* NIL for an empty FINALLY *)
    END;
    IF NOT MSIRBuilder.CurrentBlockTerminated() THEN
      MSIR.BuildEndFinally(MSIRBuilder.CurrentBlock());
    END;

    EVAL MSIRBuilder.SetScope(outer);
    MSIRBuilder.SetCurrentBlock(merge);
  END EmitFinallyMSIR;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  VAR oc, xc, o: Stmt.Outcomes;
  BEGIN
    oc := Stmt.GetOutcome (p.body);
    xc := Stmt.GetOutcome (p.finally);
    o := Stmt.Outcomes {};
    IF Outcome.FallThrough IN xc THEN o := oc END;
    IF Outcome.Exits IN xc THEN o := o + Stmt.Outcomes {Outcome.Exits} END;
    IF Outcome.Returns IN xc THEN o := o + Stmt.Outcomes {Outcome.Returns} END;
    RETURN o;
  END GetOutcome;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Stmt.Capture (p.body,    ca);
    Stmt.Capture (p.finally, ca);
  END Capture;

BEGIN
END TryFinStmt.
