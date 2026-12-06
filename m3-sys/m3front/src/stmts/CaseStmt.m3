(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: CaseStmt.m3                                           *)
(* Last modified on Fri Oct 21 14:37:48 PDT 1994 by kalsow     *)
(*      modified on Fri Feb 15 04:03:38 1991 by muller         *)

MODULE CaseStmt;

IMPORT CG, Expr, Stmt, StmtRep, Type, Error, Target, TInt, Host;
IMPORT EnumExpr, Token, IntegerExpr, Scanner, ErrType;
FROM Scanner IMPORT Match, GetToken, Fail, cur;
IMPORT MSIR, MSIRBuilder, MSIRType, CaptureAnalysis;

TYPE
  P = Stmt.T BRANDED "CaseStmt.P" OBJECT
        expr     : Expr.T   := NIL;
        tree     : Tree     := NIL;
        bodies   : StmtList := NIL;
        complete : BOOLEAN  := FALSE;
        hasElse  : BOOLEAN  := FALSE;
        badLabels: BOOLEAN  := FALSE;
        elseBody : Stmt.T   := NIL;
        nCases   : INTEGER  := 0;
      OVERRIDES
        check       := Check;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

TYPE
  Tree = REF RECORD
           less    : Tree;
           greater : Tree;
           emin    : Expr.T;
           emax    : Expr.T;
           min     : Target.Int;
           max     : Target.Int;
           body    : INTEGER;
           origin  : INTEGER;
           bad     : BOOLEAN;
         END;

TYPE
  StmtList = REF ARRAY OF Stmt.T;

PROCEDURE Parse (): Stmt.T =
  TYPE TK = Token.T;
  VAR p: P;  bar: BOOLEAN;
  BEGIN
    p := NEW (P);
    StmtRep.Init (p);
    p.bodies := NEW (StmtList, 8);

    Match (TK.tCASE);
    p.expr := Expr.Parse ();
    Match (TK.tOF);
    bar := (cur.token = TK.tBAR);
    IF (bar) THEN GetToken () (* | *)  END;
    LOOP
      IF (cur.token = TK.tELSE) THEN EXIT END;
      IF (cur.token = TK.tEND) THEN EXIT END;
      bar := FALSE;
      ParseCase (p);
      IF (cur.token # TK.tBAR) THEN EXIT END;
      bar := TRUE; GetToken (); (* | *)
    END;
    IF (bar) THEN
      Fail ("missing case");
    END;
    IF (cur.token = TK.tELSE) THEN
      GetToken (); (* ELSE *)
      p.hasElse := TRUE;
      p.elseBody := Stmt.Parse ();
    END;
    Match (TK.tEND);

    RETURN p;
  END Parse;

PROCEDURE ParseCase (p: P) =
  TYPE TK = Token.T;
  VAR t: Tree;
  BEGIN
    LOOP
      t := NEW (Tree);
      t.origin  := Scanner.offset;
      t.less    := p.tree;   p.tree := t;
      t.greater := NIL;
      t.emin    := Expr.Parse ();
      t.emax    := NIL;
      t.body    := p.nCases;
      t.bad     := FALSE;
      IF (cur.token = TK.tDOTDOT) THEN
        GetToken (); (* .. *)
        t.emax := Expr.Parse ();
      END;
      IF (cur.token # TK.tCOMMA) THEN EXIT END;
      GetToken (); (* , *)
    END;
    Match (TK.tIMPLIES);
    IF (p.nCases > LAST (p.bodies^)) THEN ExpandBodies (p) END;
    p.bodies[p.nCases] := Stmt.Parse ();
    INC (p.nCases);
  END ParseCase;

PROCEDURE ExpandBodies (p: P) =
  VAR old, new: StmtList;
  BEGIN
    old := p.bodies;
    new := NEW (StmtList, NUMBER (old^) * 2);
    FOR i := 0 TO LAST (old^) DO new[i] := old[i] END;
    p.bodies := new;
  END ExpandBodies;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR t, u, v: Tree;  type: Type.T;  min, max, minE, maxE: Target.Int;
  BEGIN
    (* check out the selector *)
    Expr.TypeCheck (p.expr, cs);
    type := Expr.TypeOf (p.expr);
    IF NOT Type.IsOrdinal (type) THEN
      Error.Msg ("invalid expression type for case selector");
      p.badLabels := TRUE;
      type := ErrType.T;
    END;

    (* reverse the tree nodes so they're in source order *)
    t := p.tree;
    u := NIL;
    WHILE (t # NIL) DO
      v := t.less;
      t.less := u;
      u := t;
      t := v;
    END;
    p.tree := u;

    (* type check the cases & build a tree *)
    EVAL Type.GetBounds (type, min, max);
    t := p.tree;
    p.tree := NIL;
    WHILE (t # NIL) DO
      Scanner.offset := t.origin;
      u := t.less;
      p.tree := AddNode (p, p.tree, t, type, min, max, cs);
      t := u;
    END;

    (* type check the bodies *)
    FOR i := 0 TO p.nCases - 1 DO Stmt.TypeCheck (p.bodies[i], cs) END;

    (* check the else clause *)
    IF (p.hasElse) THEN Stmt.TypeCheck (p.elseBody, cs) END;

    (* check for a complete tree *)
    Expr.GetBounds (p.expr, minE, maxE);
    p.complete := p.hasElse OR CompleteTree (p.tree, minE, maxE);
    IF (NOT p.complete) AND (NOT p.badLabels) THEN
      Scanner.offset := p.origin;
      Error.Warn (1, "CASE statement does not handle all possible values");
    END;
  END Check;

PROCEDURE AddNode (p: P;  old, new: Tree;  type: Type.T;
                   READONLY min, max: Target.Int;
                   VAR cs: Stmt.CheckState): Tree =
  BEGIN
    new.min := CheckLabel (p, new, new.emin, type, cs);
    IF (new.emax # NIL)
      THEN new.max := CheckLabel (p, new, new.emax, type, cs);
      ELSE new.max := new.min;
    END;

    IF (new.bad) OR (p.badLabels) THEN
      (* don't generate another error message *)
    ELSIF TInt.LT (new.min, min) OR TInt.LT (max, new.max) THEN
      Error.Msg ("case labels out of range");
      new.bad := TRUE;
    END;

    RETURN AddToTree (p, old, new);
  END AddNode;

PROCEDURE CheckLabel (p: P;  tree: Tree;  e: Expr.T;  type: Type.T;
                                         VAR cs: Stmt.CheckState): Target.Int =
  VAR t: Type.T;  i: Target.Int;  n_errs, n_xxx, n_warns: INTEGER;
  BEGIN
    Error.Count (n_errs, n_warns);
      Expr.TypeCheck (e, cs);
    Error.Count (n_xxx, n_warns);
    IF (n_xxx > n_errs) THEN tree.bad := TRUE;  RETURN TInt.Zero; END;

    t := Expr.TypeOf (e);
    IF (NOT p.badLabels) AND NOT Type.IsAssignable (type, t) THEN
      Error.Msg ("case label not compatible with selector");
      tree.bad := TRUE;
    END;

    e := Expr.ConstValue (e);
    IF (e = NIL) AND (NOT tree.bad) THEN
      Error.Msg ("case label must be constant");
      tree.bad := TRUE;
    END;
    i := TInt.Zero;
    IF IntegerExpr.Split (e, i, t) OR EnumExpr.Split (e, i, t) THEN END;
    RETURN i;
  END CheckLabel;

PROCEDURE AddToTree (p: P;  old, new: Tree): Tree =
  VAR z: Tree;  new_min, new_max: BOOLEAN;
  BEGIN
    new.less    := NIL;
    new.greater := NIL;
    IF (new.bad) OR (p.badLabels) THEN
      (* ignore this node *)
    ELSIF (old = NIL) THEN
      old := new;
    ELSIF TInt.LT (new.max, old.min) THEN
      old.less := AddToTree (p, old.less, new);
    ELSIF TInt.LT (old.max, new.min) THEN
      old.greater := AddToTree (p, old.greater, new);
    ELSIF (new.body # old.body) THEN
      Error.Msg ("duplicate labels in case statement");
      new.bad := TRUE;
    ELSE
      (* new and old overlap, but are in the same case arm *)
      Error.Warn (2, "repeated labels in case arm");
      new_min := TInt.LT (new.min, old.min);
      new_max := TInt.LT (old.max, new.max);
      IF new_min AND new_max THEN
        z := NEW (Tree);  z^ := new^;
        EVAL TInt.Subtract (old.min, TInt.One, z.max);
        old.less := AddToTree (p, old.less, z);
        EVAL TInt.Add (old.max, TInt.One, new.min);
        old.greater := AddToTree (p, old.greater, new);
      ELSIF new_min THEN
        EVAL TInt.Subtract (old.min, TInt.One, new.max);
        old.less := AddToTree (p, old.less, new);
      ELSIF new_max THEN
        EVAL TInt.Add (old.max, TInt.One, new.min);
        old.greater := AddToTree (p, old.greater, new);
      END;
    END;
    RETURN old;
  END AddToTree;

PROCEDURE CompleteTree (t: Tree;  min, max: Target.Int): BOOLEAN =
  VAR x, y: Target.Int;
  BEGIN
    WHILE (t # NIL) DO
      IF TInt.LT (t.max, min) OR TInt.LT (max, t.min) THEN
        RETURN TInt.LT (max, min);
      END;
      IF    TInt.Subtract (t.min, min, x)
        AND TInt.Subtract (max, t.max, y)
        AND TInt.LT (y, x) THEN
        IF TInt.Add (t.max, TInt.One, x)
          AND NOT TInt.LT (x, Target.Integer.min)
          AND NOT TInt.LT (Target.Integer.max, x) THEN
          IF NOT CompleteTree (t.greater, x, max) THEN RETURN FALSE END;
        END;
        IF NOT TInt.Subtract (t.min, TInt.One, max)
          OR TInt.LT (x, Target.Integer.min)
          OR TInt.LT (Target.Integer.max, x) THEN
          RETURN TRUE;
        END;
        t := t.less;
      ELSE
        IF TInt.Subtract (t.min, TInt.One, x)
          AND NOT TInt.LT (x, Target.Integer.min)
          AND NOT TInt.LT (Target.Integer.max, x) THEN
          IF NOT CompleteTree (t.less, min, x) THEN RETURN FALSE END;
        END;
        IF NOT TInt.Add (t.max, TInt.One, min)
          OR TInt.LT (x, Target.Integer.min)
          OR TInt.LT (Target.Integer.max, x) THEN
          RETURN TRUE;
        END;
        t := t.greater;  
      END;
    END;
    RETURN TInt.LT (max, min);
  END CompleteTree;

PROCEDURE FlattenTree (t, tail: Tree): Tree =
  (* The search tree t, as a list in label order linked by greater and
     followed by tail.  Each node's less link is cleared, so the result is a
     plain list: flattening it again returns it unchanged.  (Left in place,
     a stale less link points back into the list, and a second flattening
     makes a cycle.) *)
  VAR less: Tree;
  BEGIN
    IF (t = NIL) THEN RETURN tail END;
    t.greater := FlattenTree (t.greater, tail);
    less := t.less;
    t.less := NIL;
    RETURN FlattenTree (less, t);
  END FlattenTree;

PROCEDURE SortedCopy (t, tail: Tree): Tree =
  (* Fresh nodes for t's ranges in label order, linked by greater and followed
     by tail.  t may be the parsed search tree or an already flattened list. *)
  VAR n: Tree;
  BEGIN
    IF (t = NIL) THEN RETURN tail END;
    n := NEW (Tree);
    n^ := t^;
    n.less := NIL;
    n.greater := SortedCopy (t.greater, tail);
    RETURN SortedCopy (t.less, n);
  END SortedCopy;

PROCEDURE CompileMSIR (p: P) =
  (* One case instruction on the selector, with the labels as written; MSIRToM3CG
     makes it a jump table or a chain of compares as Compile would, and
     MSIRToLLVM gives it to LLVM's switch (B54). *)
  VAR
    selVal:     MSIR.Value;
    selType:    MSIR.T;
    t:          Tree;
    nRanges:    INTEGER;
    cases:      REF ARRAY OF MSIR.CaseLabel;
    e_min,
    e_max:      Target.Int;
    selMin,
    selMax:     INTEGER;
    bodyBlks:   REF ARRAY OF MSIR.Block;
    elseBlk:    MSIR.Block;
    mergeBlk:   MSIR.Block;
    ranges:     Tree;
  BEGIN
    (* The labels in order.  A copy: the C walk owns p.tree (in the parallel
       mode it may compile this CASE after the MSIR walk, for a nested
       procedure). *)
    ranges := SortedCopy (p.tree, NIL);

    selType := MSIRType.Translate (Expr.TypeOf (p.expr));
    IF selType = NIL THEN
      MSIRBuilder.Abandon ("CASE selector type not supported in MSIR");
      RETURN;
    END;

    selVal := Expr.CompileMSIR (p.expr);
    IF selVal = NIL THEN RETURN END;

    bodyBlks := NEW (REF ARRAY OF MSIR.Block, p.nCases);
    FOR i := 0 TO p.nCases - 1 DO
      bodyBlks[i] := MSIRBuilder.NewBlock ("case.body");
    END;
    elseBlk  := MSIRBuilder.NewBlock ("case.else");
    mergeBlk := MSIRBuilder.NewBlock ("case.merge");

    nRanges := 0;
    t := ranges;
    WHILE t # NIL DO INC (nRanges);  t := t.greater END;
    cases := NEW (REF ARRAY OF MSIR.CaseLabel, nRanges);
    t := ranges;
    FOR k := 0 TO nRanges - 1 DO
      IF NOT TInt.ToInt (t.min, cases[k].lo)
         OR NOT TInt.ToInt (t.max, cases[k].hi) THEN
        MSIRBuilder.Abandon ("CASE label out of INTEGER range");
        RETURN;
      END;
      cases[k].block := bodyBlks[t.body];
      cases[k].line := LineOf (t.origin);
      t := t.greater;
    END;

    (* the selector's bounds, so the lowering tests only what its type
       allows *)
    Expr.GetBounds (p.expr, e_min, e_max);
    IF NOT TInt.ToInt (e_min, selMin) THEN selMin := FIRST (INTEGER) END;
    IF NOT TInt.ToInt (e_max, selMax) THEN selMax := LAST (INTEGER) END;

    MSIR.BuildCase (MSIRBuilder.CurrentBlock (), selVal, selMin, selMax,
                      elseBlk, cases);

    (* generate body blocks *)
    FOR i := 0 TO p.nCases - 1 DO
      MSIRBuilder.SetCurrentBlock (bodyBlks[i]);
      Stmt.CompileMSIR (p.bodies[i]);
      IF MSIRBuilder.InProc () AND NOT MSIRBuilder.CurrentBlockTerminated () THEN
        MSIR.BuildBr (MSIRBuilder.CurrentBlock (), mergeBlk, ARRAY OF MSIR.Value{});
      END;
    END;

    (* else block: the ELSE body, or the fault for a value no label
       covers, as Compile *)
    MSIRBuilder.SetCurrentBlock (elseBlk);
    IF p.hasElse THEN
      Stmt.CompileMSIR (p.elseBody);
    ELSIF (NOT p.complete) AND (Host.doCaseChk) THEN
      MSIRBuilder.EmitFault (ORD (CG.RuntimeError.UnhandledCase));
    END;
    IF MSIRBuilder.InProc () AND NOT MSIRBuilder.CurrentBlockTerminated () THEN
      MSIR.BuildBr (MSIRBuilder.CurrentBlock (), mergeBlk, ARRAY OF MSIR.Value{});
    END;

    MSIRBuilder.SetCurrentBlock (mergeBlk);
  END CompileMSIR;

(* The source line of a scanner position. *)
PROCEDURE LineOf (origin: INTEGER): INTEGER =
  VAR save := Scanner.offset;  file: TEXT;  line: INTEGER;
  BEGIN
    Scanner.offset := origin;
    Scanner.Here (file, line);
    Scanner.offset := save;
    RETURN line;
  END LineOf;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  VAR oc := Stmt.Outcomes {};
  BEGIN
    FOR i := 0 TO p.nCases - 1 DO
      oc := oc + Stmt.GetOutcome (p.bodies[i]);
    END;
    IF (p.hasElse) THEN
      oc := oc + Stmt.GetOutcome (p.elseBody);
    END;
    RETURN oc;
  END GetOutcome;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (p.expr, ca);
    IF p.bodies # NIL THEN
      FOR i := 0 TO p.nCases - 1 DO
        Stmt.Capture (p.bodies[i], ca);
      END;
    END;
    Stmt.Capture (p.elseBody, ca);
  END Capture;

BEGIN
END CaseStmt.
