(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIREHPlan;

IMPORT MSIR, RefSeq, M3RT;
FROM MSIR IMPORT Op;

PROCEDURE Plan (p: MSIR.Proc): T =
  VAR n := MSIR.ProcScopeCount (p);  t := NEW (T, n);  s: MSIR.Scope;
  BEGIN
    FOR k := 0 TO n - 1 DO
      s := MSIR.ProcScopeAt (p, k);
      t[k] := NEW (Exits);
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Finally THEN
        t[k].targets := NEW (RefSeq.T).init ();
      END;
    END;
    PlanExits (t, p);
    RETURN t;
  END Plan;

PROCEDURE IsProtected (s: MSIR.Scope): BOOLEAN =
  BEGIN
    RETURN MSIR.ScopeKindOf (s) IN SET OF MSIR.ScopeKind {
             MSIR.ScopeKind.Except, MSIR.ScopeKind.Finally };
  END IsProtected;

PROCEDURE HasPad (s: MSIR.Scope): BOOLEAN =
  BEGIN
    RETURN IsProtected (s) AND MSIR.ScopeCleanup (s) = NIL
             AND MSIR.ScopeMutex (s) = NIL;
  END HasPad;

PROCEDURE HandlerOwner (s: MSIR.Scope): MSIR.Scope =
  BEGIN
    WHILE s # NIL DO
      IF MSIR.ScopeKindOf (s) IN SET OF MSIR.ScopeKind {
           MSIR.ScopeKind.Handler, MSIR.ScopeKind.FinallyCode } THEN
        RETURN MSIR.ScopeOwner (s);
      END;
      s := MSIR.ScopeParent (s);
    END;
    RETURN NIL;
  END HandlerOwner;

PROCEDURE Depth (s: MSIR.Scope): INTEGER =
  VAR d := 0;
  BEGIN
    WHILE s # NIL DO INC (d);  s := MSIR.ScopeParent (s) END;
    RETURN d;
  END Depth;

PROCEDURE FirstFinally (from: MSIR.Scope;  target: MSIR.Block;
                        isReturn: BOOLEAN): MSIR.Scope =
  VAR s := from;
  BEGIN
    LOOP
      IF s = NIL THEN RETURN NIL END;
      IF NOT isReturn AND s = MSIR.BlockScope (target) THEN RETURN NIL END;
      IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Finally THEN RETURN s END;
      s := MSIR.ScopeParent (s);
    END;
  END FirstFinally;

PROCEDURE TargetCode (x: Exits;  target: MSIR.Block): INTEGER =
  BEGIN
    FOR k := 0 TO x.targets.size () - 1 DO
      IF x.targets.get (k) = target THEN RETURN FirstTarget + k END;
    END;
    x.targets.addhi (target);
    RETURN FirstTarget + x.targets.size () - 1;
  END TargetCode;

PROCEDURE NoteExit (t: T;  from: MSIR.Scope;  target: MSIR.Block;  isReturn: BOOLEAN) =
  VAR s := FirstFinally (from, target, isReturn);
  BEGIN
    IF s = NIL THEN RETURN END;
    IF isReturn THEN t[MSIR.ScopeIndex (s)].returns := TRUE
    ELSE EVAL TargetCode (t[MSIR.ScopeIndex (s)], target)
    END;
  END NoteExit;

(* Before emitting anything: every outcome each Finally scope's end_finally
   must continue, inner FINALLYs first, since continuing an outcome from an
   inner one can add outcomes to an outer one. *)
PROCEDURE PlanExits (t: T;  p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  codes := NEW (RefSeq.T).init ();
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        CASE MSIR.InsnOp (i) OF
        | Op.UnwindTo =>
            NoteExit (t, MSIR.BlockScope (b), MSIR.InsnBrTarget (i, 0), FALSE);
        | Op.RetThroughEnvelope => NoteExit (t, MSIR.BlockScope (b), NIL, TRUE);
        | Op.EndFinally => codes.addhi (MSIR.BlockScope (b));
        ELSE
        END;
      END;
    END;
    VAR n := codes.size ();  a := NEW (REF ARRAY OF MSIR.Scope, n);
        u: MSIR.Scope;  f: Exits;  out, o: MSIR.Scope;
    BEGIN
      FOR k := 0 TO n - 1 DO a[k] := codes.get (k) END;
      FOR k := 1 TO n - 1 DO
        u := a[k];
        VAR j := k;
        BEGIN
          WHILE j > 0 AND Depth (a[j-1]) < Depth (u) DO a[j] := a[j-1];  DEC (j) END;
          a[j] := u;
        END;
      END;
      FOR k := 0 TO n - 1 DO
        o := MSIR.ScopeOwner (a[k]);
        f := t[MSIR.ScopeIndex (o)];
        out := MSIR.ScopeParent (o);
        FOR j := 0 TO f.targets.size () - 1 DO
          NoteExit (t, out, f.targets.get (j), FALSE);
        END;
        IF f.returns THEN NoteExit (t, out, NIL, TRUE) END;
      END;
    END;
  END PlanExits;

PROCEDURE FrameClass (s: MSIR.Scope): M3RT.HandlerClass =
  BEGIN
    IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.Finally THEN
      IF MSIR.ScopeCleanup (s) # NIL THEN RETURN M3RT.HandlerClass.Cleanup END;
      IF MSIR.ScopeMutex (s) # NIL THEN RETURN M3RT.HandlerClass.Lock END;
      RETURN M3RT.HandlerClass.Finally;
    END;
    FOR k := 0 TO MSIR.ScopeHandlerCount (s) - 1 DO
      IF MSIR.ScopeHandler (s, k).exc = NIL THEN
        RETURN M3RT.HandlerClass.ExceptElse;
      END;
    END;
    RETURN M3RT.HandlerClass.Except;
  END FrameClass;

BEGIN
END MSIREHPlan.
