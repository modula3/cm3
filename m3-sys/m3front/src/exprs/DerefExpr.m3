(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: DerefExpr.m3                                          *)
(* Last modified on Fri Feb 24 07:43:48 PST 1995 by kalsow     *)
(*      modified on Thu Nov 29 06:04:10 1990 by muller         *)

MODULE DerefExpr;

IMPORT Expr, ExprRep, RefType, Error, Type, RunTyme;
IMPORT NilChkExpr, CG, ErrType, Host;
IMPORT MSIR, MSIRBuilder, MSIRType, CaptureAnalysis;

TYPE
  P = ExprRep.Ta BRANDED "DerefExpr.P" OBJECT
        tmp: CG.Val;
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := RepTypeOf;
        check        := Check;
        need_addr    := NeedsAddress;
        prep         := Prep;
        compile      := Compile;
        prepLV       := PrepLV;
        compileLV    := CompileLV;
        prepBR       := ExprRep.PrepNoBranch;
        compileBR    := ExprRep.NoBranch;
        evaluate     := ExprRep.NoValue;
        isEqual      := ExprRep.EqCheckA;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsAlways;
        isDesignator := ExprRep.IsAlways;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        prepLiteral  := ExprRep.NoPrepLiteral;
        genLiteral   := ExprRep.NoLiteral;
        note_write   := NoteWrites;
        captureLV := CaptureLV;
        compileMSIR       := CompileMSIR;
        compileLValueMSIR := LValueMSIR;
      END;

PROCEDURE New (a: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a := NilChkExpr.New (a);
    p.origin := p.a.origin;
    p.tmp := NIL;
    RETURN p;
  END New;

PROCEDURE SetOffset (e: Expr.T; n: INTEGER) =
  BEGIN
    TYPECASE e OF
    | NULL => (* nothing *)
    | P(p) => NilChkExpr.SetOffset (p.a, n);
    ELSE      (* nothing *)
    END;
  END SetOffset;

PROCEDURE TypeOf (p: P): Type.T =
  VAR ta, target: Type.T;
  BEGIN
    ta := Expr.TypeOf (p.a);
    IF RefType.Split (ta, target)
      THEN RETURN target;
      ELSE RETURN ErrType.T;
    END;
  END TypeOf;

PROCEDURE RepTypeOf (p: P): Type.T =
  VAR ta, target: Type.T;
  BEGIN
    ta := Expr.RepTypeOf (p.a);
    IF RefType.Split (ta, target)
      THEN RETURN Type.StripPacked (target);
      ELSE RETURN ErrType.T;
    END;
  END RepTypeOf;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR tx, ta, target: Type.T;  err0, err1, warn: INTEGER;
  BEGIN
    Error.Count (err0, warn);
    Expr.TypeCheck (p.a, cs);
    tx := Expr.TypeOf (p.a);
    Error.Count (err1, warn);
    ta := Type.Base (tx);
    target := NIL;
    IF ((tx = NIL) OR (tx = ErrType.T)) AND (err0 # err1) THEN
      (* already an error, don't generate any more *)
      target := ErrType.T;
    ELSIF NOT RefType.Split (ta, target) THEN
      Error.Msg ("cannot dereference a non-REF value");
      target := ErrType.T;
    ELSIF (target = NIL) THEN
      Error.Msg ("cannot dereference REFANY, ADDRESS, or NULL");
      target := ErrType.T;
    END;
    p.type := target;
  END Check;

PROCEDURE NeedsAddress (<*UNUSED*> p: P) =
  BEGIN
    (* ok *)
  END NeedsAddress;

PROCEDURE Prep (p: P) =
  BEGIN
    Expr.Prep (p.a);
    IF Expr.LoadNeedsBarrier (NIL, p.type) THEN
      Compile (p, StaticOnly := FALSE);
      RunTyme.EmitCheckLoadTracedRef ();
      p.tmp := CG.Pop ();
    END
  END Prep;

PROCEDURE Compile (p: P; StaticOnly: BOOLEAN) =
  VAR t := p.type;  info: Type.Info;
  BEGIN
    <* ASSERT NOT StaticOnly *>
    IF p.tmp # NIL THEN
      CG.Push (p.tmp);
      CG.Free (p.tmp);
      p.tmp := NIL;
      RETURN;
    END;
    Expr.Compile (p.a, StaticOnly);
    (* A scalar referent is represented as its type less any BITS FOR
       (RepTypeOf): NEW allocates that and an assignment stores that, so
       that is what is loaded.  With BITS 16 FOR [-100 .. 100] eight bits
       were stored and sixteen loaded. *)
    IF NOT Type.IsStructured (t) THEN t := Type.StripPacked (t) END;
    EVAL Type.CheckInfo (t, info);
    CG.ForceStacked ();
    (* ^'cause alignment applies to the referent, not the pointer*)
    CG.Boost_addr_alignment (info.alignment);
    Type.LoadScalar (t);
  END Compile;

PROCEDURE PrepLV (p: P; traced: BOOLEAN) =
  VAR info: Type.Info;
  BEGIN
    Expr.Prep (p.a);
    IF traced AND Host.doGenGC THEN
      EVAL Type.CheckInfo (p.type, info);
      IF NOT info.isTraced THEN RETURN END;
      EVAL Type.CheckInfo (Expr.TypeOf (p.a), info);
      IF NOT info.isTraced THEN RETURN END;
      Expr.Compile (p.a);
      RunTyme.EmitCheckStoreTraced ();
      p.tmp := CG.Pop ();
    END
  END PrepLV;

PROCEDURE CompileLV (p: P; traced: BOOLEAN; StaticOnly: BOOLEAN) =
  VAR info: Type.Info;
  BEGIN
    <* ASSERT NOT StaticOnly *>
    IF p.tmp # NIL THEN
      <*ASSERT traced*>
      CG.Push (p.tmp);
      CG.Free (p.tmp);
      p.tmp := NIL;
    ELSE
      Expr.Compile (p.a);
    END;
    EVAL Type.CheckInfo (p.type, info);
    CG.ForceStacked ();
    (*^ Because alignment applies to the referent, not the pointer*)
    CG.Boost_addr_alignment (info.alignment);
  END CompileLV;

PROCEDURE NoteWrites (p: P) =
  BEGIN
    Expr.NoteWrite (p.a);
  END NoteWrites;

PROCEDURE LValueMSIR (p: P;  VAR container: MSIR.Value): MSIR.Value =
  VAR addr: MSIR.Value;  elemT: MSIR.T;
  BEGIN
    addr := Expr.CompileMSIR (p.a);
    IF addr = NIL THEN RETURN NIL END;
    (* A traced reference's referent is a heap object: a store through r^
       dirties it, as Compile's PrepLV (EmitCheckStoreTraced) does. *)
    IF MSIR.Kind (MSIR.ValueType (addr)) = MSIR.TypeKind.GcRef THEN
      container := addr;
    END;
    (* Retype to give callers the element type.  Preserve the GcRef wrapper
       when the ref is traced: QualifyExpr.LValueMSIR checks GcRef to detect a
       heap record. *)
    elemT := MSIRType.TranslateVar (p.type);
    IF elemT # NIL AND MSIR.Kind (elemT) # MSIR.TypeKind.Void THEN
      IF MSIR.Kind (MSIR.ValueType (addr)) = MSIR.TypeKind.GcRef THEN
        addr := MSIR.RetypeValue (addr, MSIR.TGcRef (elemT));
      ELSE
        addr := MSIR.RetypeValue (addr, MSIR.TPtr (elemT));
      END;
    END;
    RETURN addr;
  END LValueMSIR;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR addr: MSIR.Value;  ty: MSIR.T;
  BEGIN
    addr := Expr.CompileMSIR (p.a);
    IF addr = NIL THEN RETURN NIL END;
    ty := MSIRType.TranslateVar (p.type);
    IF ty = NIL THEN
      MSIRBuilder.Abandon ("unsupported deref target type");
      RETURN NIL;
    END;
    (* Traced ref referent (REF TEXT / REF REFANY etc.): as the front end
       decides (D30), as Prep does for the C payload. *)
    IF MSIR.Kind (ty) = MSIR.TypeKind.GcRef THEN
      RETURN MSIRBuilder.LoadTracedRef (addr, ty,
               Expr.LoadNeedsBarrier (NIL, p.type));
    END;
    (* A record or array referent holding traced references: its copy out
       of the heap takes the block read barrier (#1388). *)
    IF Type.IsStructured (p.type) THEN
      RETURN MSIRBuilder.LoadBlock (addr, ty, p.type,
                                    Expr.CopyNeedsBarrier (p));
    END;
    (* Load at the referent's MType (storage width), then widen to its ZType
       (machine/computation width) so the produced value is uniform machine
       width — matching local/formal reads.  For a non-ordinal, ComputeType =
       Translate, so this is a no-op. *)
    VAR v  := MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", ty, addr);
        zt := MSIRType.ComputeType (p.type);
    BEGIN
      IF zt # NIL AND NOT MSIR.Equal (zt, ty) THEN
        v := MSIRBuilder.CoerceToMSIR (MSIRBuilder.CurrentBlock (), v, zt);
      END;
      RETURN v;
    END;
  END CompileMSIR;

PROCEDURE CaptureLV (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    (* p^ := rhs modifies heap memory, not the pointer variable p itself.
       The pointer is only read, so scan (not scanLV) the sub-expression. *)
    Expr.Capture (p.a, ca);
  END CaptureLV;

BEGIN
END DerefExpr.
