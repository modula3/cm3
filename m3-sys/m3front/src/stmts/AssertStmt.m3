(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: AssertStmt.m3                                         *)
(* Last modified on Sat Nov 19 10:15:44 PST 1994 by kalsow     *)
(*      modified on Sat Mar 16 02:01:05 1991 by muller         *)

MODULE AssertStmt;

IMPORT CG, Expr, Token, Scanner, Stmt, StmtRep, Error;
IMPORT Host, EnumExpr, Type, Bool, Target, TInt, ErrType;
IMPORT Textt, NarrowExpr, AssignStmt;
IMPORT TextExpr, M3String, CaptureAnalysis;
IMPORT MSIR, MSIRBuilder;

TYPE
  P = Stmt.T OBJECT
        cond : Expr.T;
        msg  : Expr.T;
        constFalse : BOOLEAN := FALSE;  (* cond is the constant FALSE; set by Check *)
      OVERRIDES
        check       := Check;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIRStmt;
        capture  := Capture;
      END;

CONST includeTextInAsserts = TRUE;

PROCEDURE Parse (): Stmt.T =
  VAR p: P;
      text: REF ARRAY OF CHAR := NIL;
      size := 0;
  BEGIN
    p := NEW (P);
    StmtRep.Init (p);
    IF includeTextInAsserts THEN
      Scanner.EnableTextCapture ();
    END;
    Scanner.Match (Token.T.tASSERT);
    p.cond := Expr.Parse ();
    p.msg  := NIL;
    IF (Scanner.cur.token = Token.T.tWITH)
      OR (Scanner.cur.token = Token.T.tCOMMA) THEN
      Scanner.GetToken ();  (* "," or "WITH" *)
      p.msg := Expr.Parse ();
    END;
    IF includeTextInAsserts THEN
      Scanner.DisableTextCapture (text, size);
      IF p.msg = NIL AND size > 3 THEN (* 3 is to remove "*>" *)
        p.msg := TextExpr.New8 (M3String.FromStr (text^, size - 3));
      END;
    END;
    IF (Scanner.cur.token # Token.T.tENDPRAGMA) THEN
      Scanner.Fail ("missing \'*>\'");
    END;
    Scanner.cur.token := Token.T.tSEMI;  (* for the statement parser *)
    RETURN p;
  END Parse;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR t: Type.T;  v: Expr.T;  i: Target.Int;  u: Type.T;
  BEGIN
    Expr.TypeCheck (p.cond, cs);
    t := Type.Base (Expr.TypeOf (p.cond));
    IF (t # Bool.T) AND (t # ErrType.T) THEN
      Error.Msg ("ASSERT condition must be a BOOLEAN");
    END;
    v := Expr.ConstValue (p.cond);
    p.constFalse := (v # NIL) AND EnumExpr.Split (v, i, u)
                    AND TInt.EQ (i, TInt.Zero);
    IF (p.msg # NIL) THEN
      Expr.TypeCheck (p.msg, cs);
      t := Type.Base (Expr.TypeOf (p.msg));
      IF Type.IsAssignable (Textt.T, t) THEN
        p.msg := CheckArg (Textt.T, t, p.msg, cs);
      ELSE
        Error.Msg ("ASSERT message must be assignable to TEXT");
      END;
    END;
  END Check;

PROCEDURE CheckArg (tlhs, trhs: Type.T;  e: Expr.T;
                    VAR cs: Stmt.CheckState): Expr.T =
  BEGIN
    AssignStmt.Check (tlhs, e, cs);
    IF Host.doNarrowChk AND NOT Type.IsSubtype (trhs, tlhs) THEN
      e := NarrowExpr.New (e, tlhs);
      Expr.TypeCheck (e, cs);
    END;
    RETURN e;
  END CheckArg;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  BEGIN
    (* As Compile returns: ASSERT (FALSE) does not fall through.  Known
       once the statement is checked; until then, as before. *)
    IF Host.doAsserts AND p.constFalse THEN RETURN Stmt.Outcomes {} END;
    RETURN Stmt.Outcomes {Stmt.Outcome.FallThrough};
  END GetOutcome;

PROCEDURE DoFaultMSIR (p: P;  faultCond: MSIR.Value) =
(* When faultCond is TRUE, fail the assertion.  With a message, call
   RTHooks__AssertFailed(module, line, msg) so the backstop prints
   `<*ASSERT*> failed: <msg>` (mirrors the CG path's Crash); otherwise a
   `fault` with AssertFailed, which yields the generic `<*ASSERT*> failed.`. *)
  VAR msgVal: MSIR.Value := NIL;
  BEGIN
    IF p.msg # NIL THEN msgVal := Expr.CompileMSIR (p.msg) END;
    IF msgVal # NIL THEN
      MSIRBuilder.EmitAssertFail (faultCond, msgVal);
    ELSE
      (* no message: the AssertFailed fault (D32) on the failing branch *)
      VAR fail := MSIRBuilder.NewBlock ("assert.fail");
          ok   := MSIRBuilder.NewBlock ("assert.ok");
      BEGIN
        MSIR.BuildCondBr (MSIRBuilder.CurrentBlock (), faultCond,
                          fail, ARRAY OF MSIR.Value {}, ok, ARRAY OF MSIR.Value {});
        MSIRBuilder.SetCurrentBlock (fail);
        MSIRBuilder.EmitFault (ORD (CG.RuntimeError.AssertFailed));
        MSIRBuilder.SetCurrentBlock (ok);
      END;
    END;
  END DoFaultMSIR;

PROCEDURE CompileMSIRStmt (p: P) =
(* MSIR analogue of Compile: raise RuntimeError.AssertFailed when the condition
   is false, carrying the assert message (the source expression text) so the
   backstop prints `<*ASSERT*> failed: <msg>` like the CG path's Crash. *)
  VAR v: Expr.T;  i: Target.Int;  u: Type.T;  cond, faultCond: MSIR.Value;
  BEGIN
    IF NOT Host.doAsserts OR NOT MSIRBuilder.InProc () THEN RETURN END;
    v := Expr.ConstValue (p.cond);
    IF v = NIL THEN
      cond := Expr.CompileMSIR (p.cond);
      IF cond = NIL THEN RETURN END;
      (* fault when the condition is false: icmp eq cond, 0 *)
      faultCond := MSIR.BuildICmp (MSIRBuilder.CurrentBlock (), "", MSIR.CmpPred.Eq,
                     cond, MSIR.ConstInt (MSIR.ValueType (cond), 0));
      DoFaultMSIR (p, faultCond);
    ELSIF EnumExpr.Split (v, i, u) AND TInt.EQ (i, TInt.Zero) THEN
      (* ASSERT(FALSE): unconditional fault. *)
      DoFaultMSIR (p, MSIR.ConstInt (MSIR.TI1 (), 1));
    END;
    (* ASSERT(TRUE): nothing to emit. *)
  END CompileMSIRStmt;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (p.cond, ca);
    Expr.Capture (p.msg,  ca);
  END Capture;

BEGIN
END AssertStmt.
