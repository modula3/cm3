(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TypeCaseStmt.m3                                       *)
(* Last modified on Wed Jun 29 17:17:47 PDT 1994 by kalsow     *)
(*      modified on Thu Feb 21 23:57:16 1991 by muller         *)

MODULE TypeCaseStmt;

IMPORT M3ID, CG, Expr, Stmt, StmtRep, Type, Variable, Scope;
IMPORT Error, Token, ObjectAdr, Scanner;
IMPORT Host, Reff, Target, Tracer, Module, RunTyme, Procedure;
IMPORT MSIR, MSIRBuilder, MSIRType, CaptureAnalysis;
FROM Scanner IMPORT Match, MatchID, GetToken, Fail, cur;

TYPE
  P = Stmt.T OBJECT
        expr       : Expr.T;
        cases      : Case;
        complete   : BOOLEAN;
        hasElse    : BOOLEAN;
        elseBody   : Stmt.T;
        elseOrigin : INTEGER;
      OVERRIDES
        check       := Check;
        compile     := Compile;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

TYPE
  Case = REF RECORD
           origin : INTEGER;
           next   : Case;
           nTags  : INTEGER;
           tags   : TypeList;
           var    : Variable.T;
           scope  : Scope.T;
           stmt   : Stmt.T;
         END;

TYPE TypeList = REF ARRAY OF Type.T;

PROCEDURE Parse (): Stmt.T =
  TYPE TK = Token.T;
  VAR p: P;  bar: BOOLEAN;
  BEGIN
    p := NEW (P);
    StmtRep.Init (p);
    p.cases      := NIL;
    p.complete   := FALSE;
    p.hasElse    := FALSE;
    p.elseBody   := NIL;
    p.elseOrigin := 0;

    Match (TK.tTYPECASE);
    p.expr := Expr.Parse ();
    Match (TK.tOF);
    bar := (cur.token = TK.tBAR);
    IF (bar) THEN GetToken ()(* | *)  END;
    LOOP
      IF (cur.token = TK.tELSE) THEN EXIT END;
      IF (cur.token = TK.tEND) THEN EXIT END;
      bar := FALSE;
      ParseCase (p);
      IF (cur.token # TK.tBAR) THEN EXIT END;
      bar := TRUE; GetToken (); (* | *)
    END;

    ReverseCases (p);
    IF (bar) THEN Fail ("missing case"); END;

    IF (cur.token = TK.tELSE) THEN
      p.elseOrigin := Scanner.offset;
      GetToken (); (* ELSE *)
      p.hasElse    := TRUE;
      p.elseBody   := Stmt.Parse ();
    END;

    Match (TK.tEND);
    RETURN p;
  END Parse;

PROCEDURE ParseCase (p: P) =
  TYPE TK = Token.T;
  VAR c: Case;  id: M3ID.T;  trace: Tracer.T;
  VAR u: BOOLEAN := FALSE; (* TYPECASE-bound Id has UNUSED pragma. *) 
  BEGIN
    c := NEW (Case);
    c.origin := Scanner.offset;
    c.next   := p.cases;  p.cases := c;
    c.var    := NIL;
    c.scope  := NIL;
    c.stmt   := NIL;
    c.nTags  := 0;
    c.tags   := NEW (TypeList, 2);

    LOOP
      IF (c.nTags > LAST (c.tags^)) THEN ExpandTags (c) END;
      c.tags[c.nTags] := Type.Parse ();
      INC (c.nTags);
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
      c.var := Variable.New (id, u);
      c.scope := Scope.New1 (c.var);
      Variable.BindTrace (c.var, trace);
      Variable.BindType (c.var, c.tags[0], indirect := FALSE,
                         readonly := FALSE, needs_init := FALSE,
                         open_array_ok := FALSE);
      Match (TK.tRPAREN);
      Match (TK.tIMPLIES);
      c.stmt := Stmt.Parse ();
      Scope.PopNew ();
    ELSE
      Match (TK.tIMPLIES);
      c.stmt := Stmt.Parse ();
    END;
  END ParseCase;

PROCEDURE ExpandTags (c: Case) =
  VAR new, old: TypeList;
  BEGIN
    old := c.tags;
    new := NEW (TypeList, 2 * NUMBER (old^));
    FOR i := 0 TO LAST (old^) DO new[i] := old[i] END;
    c.tags := new;
  END ExpandTags;

PROCEDURE ReverseCases (p: P) =
  VAR c1, c2, c3: Case;
  BEGIN
    c1 := p.cases;
    c3 := NIL;
    WHILE (c1 # NIL) DO
      c2 := c1.next;
      c1.next := c3;
      c3 := c1;
      c1 := c2;
    END;
    p.cases := c3;
  END ReverseCases;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR t: Type.T;  c: Case;
  BEGIN
    Expr.TypeCheck (p.expr, cs);
    t := Type.Base (Expr.TypeOf (p.expr));

    IF (NOT Type.IsSubtype (t, Reff.T))
      AND (NOT Type.IsSubtype (t, ObjectAdr.T)) THEN
      Error.Msg ("typecase selector must be a REF or OBJECT type");
    END;

    (* check each of the cases *)
    p.complete := p.hasElse;
    c := p.cases;
    WHILE (c # NIL) DO
      IF CheckCase (c, t, cs) THEN  p.complete := TRUE  END;
      c := c.next;
    END;

    Stmt.TypeCheck (p.elseBody, cs);

    IF (NOT p.complete) THEN
      Scanner.offset := p.origin;
      Error.Warn (1, "TYPECASE statement may not handle all cases");
    END;
  END Check;

PROCEDURE CheckCase (c: Case;  exprType: Type.T;
                                           VAR cs: Stmt.CheckState): BOOLEAN =
  VAR t, u: Type.T;  complete: BOOLEAN;  zz: Scope.T;
  BEGIN
    (* check the labels *)
    complete := FALSE;
    u := c.tags[0];
    FOR i := 0 TO c.nTags - 1 DO
      t := Type.Check (c.tags[i]);
      c.tags[i] := t;
      IF (c.scope # NIL) AND (NOT Type.IsEqual (t, u, NIL)) THEN
        Scanner.offset := c.origin;
        Error.Msg ("type labels are incompatible");
      END;
      IF NOT Type.IsSubtype (t, exprType) THEN
        (***** AND (NOT Type.IsSubtype (exprType, t)) THEN******)
        Scanner.offset := c.origin;
        Error.Msg ("type label incompatible with case expression");
      END;
      complete := complete OR Type.IsSubtype (exprType, t);
    END;

    (* check the body *)
    IF (c.scope # NIL) THEN
      zz := Scope.Push (c.scope);
        Scope.TypeCheck (c.scope, cs);
        Stmt.TypeCheck (c.stmt, cs);
        Scope.WarnUnused (c.scope);
      Scope.Pop (zz);
    ELSE
      Stmt.TypeCheck (c.stmt, cs);
    END;
    RETURN complete;
  END CheckCase;

PROCEDURE Compile (p: P): Stmt.Outcomes =
  VAR
    c: Case;
    ref: CG.Var;
    i: INTEGER;
    oc: Stmt.Outcomes; 
    foundForSure := FALSE;
    type_tbl  : INTEGER;
    addr_align: INTEGER;
    n_cases   := CntCases (p.cases);
    n_labels  := CntLabels (p.cases);
    l_base    := CG.Next_label (n_cases);
    l_else    := CG.Next_label ();
    l_exit    := CG.Next_label ();
    ref_type  := Type.Base (Expr.TypeOf (p.expr));
    labels    := NEW (REF ARRAY OF CG.Label, n_labels+1);
    cell_size := Target.Address.pack + Target.Address.pack;
    proc      : Procedure.T;
  BEGIN
    (* build and intialize the type table *)
    type_tbl := Module.Allocate ((n_labels + 1) * cell_size,
                                 Target.Address.align, FALSE,
                                 "TYPECASE type table");
    VAR
      label_cnt  := 0;
      case_label := l_base;
      uid_offset := type_tbl + Target.Address.size;
      label_type : Type.T;
    BEGIN
      c := p.cases;
      WHILE (c # NIL) DO
        FOR z := 0 TO c.nTags - 1 DO
          label_type := c.tags[z];
          labels [label_cnt] := case_label;  INC (label_cnt);
          CG.Init_intt (uid_offset, Target.Integer.size,
                        Type.GlobalUID (label_type), FALSE);
          INC (uid_offset, cell_size);
        END;
        c := c.next;
        INC (case_label);
      END;
      labels[label_cnt] := l_else;
    END;

    (* capture the ref *)
    Type.Compile (ref_type);
    Expr.Prep (p.expr);
    Expr.Compile (p.expr);
    ref := CG.Declare_local (M3ID.NoID, Target.Address.size,
                             Target.Address.align, CG.Type.Addr,
                             Type.GlobalUID (ref_type),
                             in_memory := FALSE, up_level := FALSE,
                             f := CG.Never);
    CG.Store_addr (ref);

    (* let the runtime scan the table *)
    proc := RunTyme.LookUpProc (RunTyme.Hook.ScanTypecase);
    addr_align := Expr.Alignment (p.expr);
    Procedure.StartCall (proc);
    IF Target.DefaultCall.args_left_to_right THEN
      CG.Load_addr (ref, 0, addr_align);
      CG.Pop_param (CG.Type.Addr);
      CG.Load_addr_of (Module.GlobalData (FALSE), type_tbl, CG.Max_alignment);
      CG.Pop_param (CG.Type.Addr);
    ELSE
      CG.Load_addr_of (Module.GlobalData (FALSE), type_tbl, CG.Max_alignment);
      CG.Pop_param (CG.Type.Addr);
      CG.Load_addr (ref, 0, addr_align);
      CG.Pop_param (CG.Type.Addr);
    END;
    Procedure.EmitCall (proc);
    IF p.complete AND NOT p.hasElse THEN
      (* An arm takes every value (foundForSure below), so ScanTypecase
         never returns the no-match index and the jump has no l_else.  With
         it, the C compiler saw a path from l_else, which has no fault here,
         to the end of a function that ends in this TYPECASE ("control
         reaches end of non-void function"). *)
      CG.Case_jump (SUBARRAY (labels^, 0, n_labels));
    ELSE
      CG.Case_jump (labels^);
    END;

    (* compile the case bodies *)
    oc := Stmt.Outcomes {};
    c := p.cases;  i := 0;
    WHILE (c # NIL) DO
      oc := oc + CompileCaseBody (p, c, ref, l_base + i, l_exit, foundForSure);
      c := c.next;
      INC (i);
    END;

    (* generate the else clause *)
    CG.Set_label (l_else);
    IF (p.hasElse) THEN
      IF foundForSure THEN
        Scanner.offset := p.elseOrigin;
        Error.Warn (1, "unreachable ELSE in TYPECASE");
      END;
      oc := oc + Stmt.Compile (p.elseBody);
    ELSIF (NOT foundForSure) AND (Host.doTCaseChk) THEN
      CG.Abort (CG.RuntimeError.UnhandledTypecase);
    END;

    CG.Set_label (l_exit);
    RETURN oc;
  END Compile;

PROCEDURE CntCases (c: Case): INTEGER =
  VAR n := 0;
  BEGIN
    WHILE (c # NIL) DO INC (n);  c := c.next END;
    RETURN n;
  END CntCases;

PROCEDURE CntLabels (c: Case): INTEGER =
  VAR n := 0;
  BEGIN
    WHILE (c # NIL) DO
      INC (n, c.nTags);
      c := c.next;
    END;
    RETURN n;
  END CntLabels;

PROCEDURE CompileCaseBody (p: P;  c: Case;  ref: CG.Var;
                           case_label, exit_label: CG.Label;
                           VAR done: BOOLEAN): Stmt.Outcomes =
  VAR oc: Stmt.Outcomes;  zz: Scope.T;
  BEGIN
    CG.Gen_location (c.origin);
    CG.Set_label (case_label);
    IF (done) THEN Error.Warn (1, "unreachable case"); END;

    IF (c.scope # NIL) THEN
      zz := Scope.Push (c.scope);
        Scope.Enter (c.scope);
        Scope.InitValues (c.scope);
        Variable.LoadLValue (c.var);
        CG.Load_addr (ref, 0, Target.Address.align);
        CG.Store_indirect (CG.Type.Addr, 0, Target.Address.size);
        Variable.ScheduleTrace (c.var);
        oc := Stmt.Compile (c.stmt);
        IF (Stmt.Outcome.FallThrough IN oc) THEN CG.Jump (exit_label); END;
        (* for the debugger's sake, this Jump should be inside the scope *)
        Scope.Exit (c.scope);
      Scope.Pop (zz);
    ELSE
      oc := Stmt.Compile (c.stmt);
      IF (Stmt.Outcome.FallThrough IN oc) THEN CG.Jump (exit_label); END;
    END;

    (* check to see if this case handles all incoming types *)
    IF NOT done THEN
      VAR u := Expr.TypeOf (p.expr); BEGIN
        FOR i := 0 TO c.nTags - 1 DO
          IF Type.IsSubtype (u, c.tags[i]) THEN
            done := TRUE; EXIT;
          END;
        END;
      END;
    END;

    RETURN oc;
  END CompileCaseBody;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  VAR c: Case;  oc := Stmt.Outcomes {};
  BEGIN
    c := p.cases;
    WHILE (c # NIL) DO
      oc := oc + Stmt.GetOutcome (c.stmt);
      c := c.next;
    END;
    IF (p.hasElse) THEN  oc := oc + Stmt.GetOutcome (p.elseBody)  END;
    RETURN oc;
  END GetOutcome;

PROCEDURE CompileMSIR (p: P) =
  VAR
    c        : Case;
    refVal   : MSIR.Value;
    merge    : MSIR.Block;
    elseBlk  : MSIR.Block;
    nLabels  : INTEGER;
    clauses  : REF ARRAY OF MSIR.TypecaseClause;
    cIdx     : INTEGER;
    cBlk     : MSIR.Block;
    varAddr  : MSIR.Value;
    narrowed : MSIR.Value;
    mt       : MSIR.T;
    foundForSure := FALSE;  (* a case so far matches every value, as in Compile *)
  BEGIN
    IF NOT MSIRBuilder.InProc () THEN RETURN END;
    Type.Compile (Type.Base (Expr.TypeOf (p.expr)));  (* as Compile *)

    (* Compile the discriminant expression. *)
    refVal := Expr.CompileMSIR (p.expr);
    IF refVal = NIL THEN
      MSIRBuilder.Abandon ("typecase: cannot compile selector expression");
      RETURN;
    END;

    (* Count total type labels across all cases. *)
    nLabels := 0;
    c := p.cases;
    WHILE c # NIL DO INC (nLabels, c.nTags);  c := c.next END;

    (* Build MSIR clause array: one entry per type label + ELSE terminator. *)
    clauses := NEW (REF ARRAY OF MSIR.TypecaseClause, nLabels + 1);
    cIdx := 0;
    c := p.cases;
    WHILE c # NIL DO
      cBlk := MSIRBuilder.NewBlock ("tc.case");
      FOR z := 0 TO c.nTags - 1 DO
        mt := MSIRType.Translate (c.tags[z]);
        clauses[cIdx].isElse     := FALSE;
        clauses[cIdx].uid        := Type.GlobalUID (c.tags[z]);
        clauses[cIdx].targetType := mt;
        clauses[cIdx].block      := cBlk;
        INC (cIdx);
      END;
      c := c.next;
    END;
    (* ELSE terminator (uid=0). *)
    elseBlk := MSIRBuilder.NewBlock ("tc.else");
    clauses[cIdx].isElse     := TRUE;
    clauses[cIdx].uid        := 0;
    clauses[cIdx].targetType := NIL;
    clauses[cIdx].block      := elseBlk;

    merge := MSIRBuilder.NewBlock ("tc.merge");

    (* Pre-register scoped case variables so LookupVarAddr works in case bodies. *)
    VAR preBlk := MSIRBuilder.CurrentBlock ();
    BEGIN
      c := p.cases;
      WHILE c # NIL DO
        IF c.scope # NIL THEN EVAL Variable.AddLocalMSIR (c.var, preBlk) END;
        c := c.next;
      END;
    END;

    (* Emit the typecase terminator on the current block. *)
    MSIR.BuildTypecase (MSIRBuilder.CurrentBlock (), refVal, clauses);

    (* Compile each case body.  The warnings for cases and an ELSE that
       cannot be reached are those Compile gives, in the same order, so the
       compiler's output does not depend on the path (c017). *)
    cIdx := 0;
    c := p.cases;
    WHILE c # NIL DO
      (* cBlk is the block for this case — all tags in a case share one block. *)
      MSIRBuilder.SetCurrentBlock (clauses[cIdx].block);
      (* the case's binding is at its line, as CompileCaseBody's
         Gen_location puts it, so the debugger stops at the case *)
      Scanner.offset := c.origin;
      MSIRBuilder.GenLocation ();
      IF foundForSure THEN
        Error.Warn (1, "unreachable case");
      END;

      (* Bind the narrowed variable if present. *)
      IF c.scope # NIL THEN
        varAddr := MSIRBuilder.LookupVarAddr (c.var);
        IF varAddr # NIL THEN
          mt := MSIRType.Translate (c.tags[0]);
          IF mt = NIL THEN mt := MSIR.ValueType (refVal) END;
          narrowed := MSIR.BuildConvert (
            MSIRBuilder.CurrentBlock (), "", refVal, mt);
          MSIR.BuildStore (MSIRBuilder.CurrentBlock (), narrowed, varAddr);
        END;
        Variable.ScheduleTrace (c.var);
      END;

      Stmt.CompileMSIR (c.stmt);
      IF NOT MSIRBuilder.CurrentBlockTerminated () THEN
        MSIR.BuildBr (MSIRBuilder.CurrentBlock (), merge,
                      ARRAY OF MSIR.Value {});
      END;

      IF NOT foundForSure THEN
        VAR u := Expr.TypeOf (p.expr); BEGIN
          FOR k := 0 TO c.nTags - 1 DO
            IF Type.IsSubtype (u, c.tags[k]) THEN foundForSure := TRUE; EXIT END;
          END;
        END;
      END;

      INC (cIdx, c.nTags);
      c := c.next;
    END;

    (* Compile the ELSE body. *)
    MSIRBuilder.SetCurrentBlock (elseBlk);
    IF p.hasElse THEN
      IF foundForSure THEN
        Scanner.offset := p.elseOrigin;
        Error.Warn (1, "unreachable ELSE in TYPECASE");
      END;
      Stmt.CompileMSIR (p.elseBody);
    ELSIF (NOT foundForSure) AND (Host.doTCaseChk) THEN
      (* no case holds the value's type, as Compile *)
      MSIRBuilder.EmitFault (ORD (CG.RuntimeError.UnhandledTypecase));
    END;
    IF NOT MSIRBuilder.CurrentBlockTerminated () THEN
      MSIR.BuildBr (MSIRBuilder.CurrentBlock (), merge,
                    ARRAY OF MSIR.Value {});
    END;

    MSIRBuilder.SetCurrentBlock (merge);
  END CompileMSIR;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  VAR c := p.cases;
  BEGIN
    Expr.Capture (p.expr, ca);
    WHILE c # NIL DO
      Stmt.Capture (c.stmt, ca);
      (* c.var is the typecase binding variable — local to the arm *)
      c := c.next;
    END;
    Stmt.Capture (p.elseBody, ca);
  END Capture;

BEGIN
END TypeCaseStmt.
