(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: VarExpr.m3                                            *)
(* Last modified on Fri Feb 24 16:48:13 PST 1995 by kalsow     *)
(*      modified on Sun Jan 21 10:57:47 1990 by muller         *)

MODULE VarExpr;

IMPORT M3, M3ID, Expr, ExprRep, Type, Value, Variable;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, CaptureAnalysis;

TYPE
  P = Expr.T OBJECT
        v : Variable.T;
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := Check;
        need_addr    := NeedsAddress;
        evaluate     := ExprRep.NoValue;
        isEqual      := EqCheck;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsAlways;
        isDesignator := ExprRep.IsAlways;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        note_write   := NoteWrites;
        capture  := Capture;
        captureLV := CaptureLV;
        compileMSIR  := CompileMSIR;
        bitLocMSIR   := BitLocMSIR;
      END;

PROCEDURE New (t: Type.T;  name: M3ID.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.v := Variable.New (name, TRUE);
    p.type := Type.Base (t);
    Variable.BindType (p.v, p.type, indirect := FALSE, readonly := FALSE,
                       open_array_ok := FALSE,  needs_init := TRUE);
    p.repType := p.type;
    RETURN p;
  END New;

PROCEDURE Obj (e: Expr.T): Variable.T =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN NIL;
    | P(p) => RETURN p.v;
    ELSE      RETURN NIL;
    END;
  END Obj;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  BEGIN
    Value.TypeCheck (p.v, cs);
  END Check;

PROCEDURE EqCheck (a: P;  e: Expr.T;  <*UNUSED*> x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(b) => RETURN (a.v = b.v);
    ELSE      RETURN FALSE;
    END;
  END EqCheck;

PROCEDURE NeedsAddress (p: P) =
  BEGIN
    Variable.NeedsAddress (p.v);
  END NeedsAddress;

PROCEDURE NoteWrites (p: P) =
  BEGIN
    Variable.ScheduleTrace (p.v);
  END NoteWrites;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  BEGIN
    RETURN Variable.Load (p.v);
  END CompileMSIR;

(* bitLocMSIR: a bit-field WITH alias's location, bound at WITH entry. *)
PROCEDURE BitLocMSIR (p: P;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN MSIRBuilder.BitLocOfVar (p.v, loc);
  END BitLocMSIR;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    IF Variable.IsUpLevel (p.v) THEN CaptureAnalysis.Note (ca, p.v, FALSE) END;
  END Capture;

PROCEDURE CaptureLV (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    IF Variable.IsUpLevel (p.v) THEN CaptureAnalysis.Note (ca, p.v, TRUE) END;
  END CaptureLV;

BEGIN
END VarExpr.
