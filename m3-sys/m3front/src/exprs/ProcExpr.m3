(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ProcExpr.m3                                           *)
(* Last modified on Fri Feb 24 16:48:44 PST 1995 by kalsow     *)
(*      modified on Tue Oct 10 18:42:24 1989 by muller         *)

MODULE ProcExpr;
(* A PROCEDURE constant. *)

IMPORT M3, Expr, ExprRep, Type, Value, Procedure, M3Buf;
IMPORT Scope, MSIR, MSIRBuilder, CaptureAnalysis, Variable;

TYPE
  P = Expr.T OBJECT
        proc : Value.T;
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := TypeOf;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := ExprRep.Self;
        isEqual      := EqCheck;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := GenFPLiteral;
        genLiteralMSIR := GenLiteralMSIR;
        note_write   := ExprRep.NotWritable;
        compileMSIR  := CompileMSIR;
        capture      := Capture;
      END;

PROCEDURE New (proc: Value.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.proc := Value.Base (proc);
    RETURN p;
  END New;

PROCEDURE Split (e: Expr.T;  VAR proc: Value.T): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(p) => proc := p.proc; RETURN TRUE;
    ELSE      RETURN FALSE;
    END;
  END Split;

PROCEDURE Compare (a, b: Expr.T;  VAR sign: INTEGER): BOOLEAN =
  VAR x, y: Value.T;
  BEGIN
    TYPECASE a OF
    | NULL => RETURN FALSE;
    | P(p) => x := p.proc;
    ELSE      RETURN FALSE;
    END;
    TYPECASE b OF
    | NULL => RETURN FALSE;
    | P(p) => y := p.proc;
    ELSE      RETURN FALSE;
    END;
    IF (x = y) THEN sign := 0 ELSE sign :=  -3 END;
    RETURN TRUE;
  END Compare;

PROCEDURE TypeOf (p: P): Type.T =
  BEGIN
    RETURN Value.TypeOf (p.proc);
  END TypeOf;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  BEGIN
    Value.TypeCheck (p.proc, cs);
    p.type := Value.TypeOf (p.proc);
  END Check;

PROCEDURE EqCheck (a: P;  e: Expr.T;  <*UNUSED*> x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(b) => RETURN Procedure.IsEqual (a.proc, b.proc);
    ELSE      RETURN FALSE;
    END;
  END EqCheck;

PROCEDURE GenFPLiteral (p: P;  buf: M3Buf.T) =
  VAR s: Scope.IDStack;
  BEGIN
    s.top := 0;
    Scope.NameToPrefix (p.proc, s, dots := TRUE);
    Scope.PutStack (buf, s);
  END GenFPLiteral;

PROCEDURE GenLiteralMSIR (p: P;  <*UNUSED*> ft: MSIR.T): MSIR.Value =
(* Static/global-initializer constant.  This expr's CompileMSIR returns a pure
   ConstProc (no IR); use it, else NIL. *)
  VAR cv := CompileMSIR (p);
  BEGIN
    IF cv # NIL AND MSIR.GetValueKind (cv) = MSIR.ValueKind.ConstProc THEN RETURN cv END;
    RETURN NIL;
  END GenLiteralMSIR;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  (* A nested procedure used as a value: building its closure needs its own
     captures, so the enclosing procedure captures them too, as for a
     NamedExpr (NamedExpr.NoteCapture).  Without this, a variable only the
     inner procedure uses was missing from the enclosing procedure's map
     (B35: caltech-other/magic MagCell.FlatMapAll.Recurse). *)
  VAR caps := Procedure.Captures (p.proc);
      t: Type.T;  global, indirect, lhs: BOOLEAN;
      fv := Procedure.FrameVar (p.proc);
  BEGIN
    (* ... and the hidden variable of the scope the procedure is declared
       in, whose address the closure holds (Procedure.FrameVar) *)
    IF fv # NIL THEN CaptureAnalysis.Note (ca, fv, TRUE) END;
    IF caps = NIL THEN RETURN END;
    FOR k := 0 TO NUMBER (caps^) - 1 DO
      Variable.Split (caps[k].var, t, global, indirect, lhs);
      IF NOT global THEN
        CaptureAnalysis.Note (ca, caps[k].var, caps[k].written);
      END;
    END;
  END Capture;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR procType := Type.Base (Expr.TypeOf (p));
  BEGIN
    IF NOT Procedure.CheckValueUse (p.proc) THEN
      (* reported; NIL in its place, as the CG walk loaded *)
      RETURN MSIR.ConstNil (MSIR.TPtr (MSIR.TVoid ()));
    END;
    Procedure.NoteUsedMSIR (p.proc);
    IF Procedure.IsNested (p.proc) THEN
      RETURN MSIRBuilder.BuildClosureValue (p.proc, procType,
                                            Procedure.Captures (p.proc));
    END;
    VAR msirProc := MSIRBuilder.LookupOrCreateProc (p.proc, procType);
    BEGIN
      IF msirProc = NIL THEN
        MSIRBuilder.Abandon ("ProcExpr: cannot get MSIR proc");
        RETURN NIL;
      END;
      RETURN MSIR.ConstProcRef (msirProc);
    END;
  END CompileMSIR;

BEGIN
END ProcExpr.
