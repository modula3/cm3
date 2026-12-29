(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: NilChkExpr.m3                                         *)
(* Last Modified On Thu Jun 30 08:50:41 PDT 1994 By kalsow     *)
(*      Modified On Thu Nov 29 03:28:30 1990 By muller         *)

MODULE NilChkExpr;

IMPORT M3CG, Expr, ExprRep, Type, AddressExpr, CallExpr, LoopholeExpr;
IMPORT Target, TInt, RefType, Host, OpenArrayType, M3RT;
IMPORT MSIR, MSIRBuilder;

TYPE
  P = ExprRep.Ta BRANDED "NilChkExpr.P" OBJECT
        offset       : INTEGER;
      OVERRIDES
        typeOf       := TypeOf;
        repTypeOf    := RepTypeOf;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckA;
        getBounds    := Bounder;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        note_write   := NoteWrites;
        compile           := Compile;
        compileLV := CompileLV;
      END;

PROCEDURE New (a: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    IF (NOT Host.doNilChk) OR (TYPECODE (a) = TYPECODE (P)) THEN RETURN a END;
    p := NEW (P);
    ExprRep.Init (p);
    p.origin := a.origin;
    p.a := a;
    p.offset := LAST (INTEGER);
    RETURN p;
  END New;

PROCEDURE SetOffset (a: Expr.T; offset: INTEGER) =
  BEGIN
    TYPECASE a OF
    | NULL => (* skip *)
    | P(p) => p.offset := MIN (p.offset, offset);
    ELSE      (* skip *)
    END;
  END SetOffset;

PROCEDURE TypeOf (p: P): Type.T =
  BEGIN
    RETURN Expr.TypeOf (p.a)
  END TypeOf;

PROCEDURE RepTypeOf (p: P): Type.T =
  BEGIN
    RETURN Expr.RepTypeOf (p.a)
  END RepTypeOf;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR target: Type.T;  x: INTEGER;  info: Type.Info;
  BEGIN
    Expr.TypeCheck (p.a, cs);
    p.type := Type.Check (Expr.TypeOf (p.a));
    IF RefType.Split (p.type, target) THEN 
      IF OpenArrayType.Is (target)
        THEN x := MIN (M3RT.OA_elt_ptr, M3RT.OA_size_0);
        ELSE EVAL Type.CheckInfo (target, info);  x := info.size;
      END;
      p.offset := MIN (p.offset, x);
    END;
  END Check;

PROCEDURE Fold (p: P): Expr.T =
  VAR e: Expr.T;  i: Target.Int;
  BEGIN
    e := Expr.ConstValue (p.a);
    IF (e = NIL) THEN RETURN NIL END;
    IF  NOT AddressExpr.Split (e, i) THEN RETURN NIL END;
    IF TInt.EQ (i, TInt.Zero) THEN RETURN NIL END;
    RETURN e;
  END Fold;

PROCEDURE Bounder (p: P;  VAR min, max: Target.Int) =
  BEGIN
    Expr.GetBounds (p.a, min, max);
  END Bounder;

PROCEDURE NoteWrites (p: P) =
  BEGIN
    Expr.NoteWrite (p.a);
  END NoteWrites;

PROCEDURE Compile (p: P): MSIR.Value =
  VAR v := Expr.Compile (p.a);
  BEGIN
    IF v # NIL THEN Emit (v, p.a, p.offset) END;
    RETURN v;
  END Compile;

(* The dereference is an error if v is NIL, whether or not anything uses
   what it reaches (2.6.3).  A test is needed where the use is at an unknown
   offset or beyond the first readable page, so that it would not reliably
   fault in hardware; elsewhere, only if no access is sure to be made, which
   MSIRNil decides once the procedure is complete.  An address made a
   reference by LOOPHOLE, only to dereference it, is the unsafe idiom for
   passing C an address that may be NIL (LOOPHOLE (a, UNTRACED REF T)^ as a
   VAR actual), so nothing is checked where it is not read or written. *)
PROCEDURE Emit (v: MSIR.Value;  e: Expr.T;  offset: INTEGER) =
  VAR EasyCheck := Target.First_readable_addr * Target.Char.size;
      need := MSIR.NilNeed.Deref;
  BEGIN
    IF NOT Host.doNilChk
       OR NOT MSIR.Kind (MSIR.ValueType (v)) IN
                SET OF MSIR.TypeKind {MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef} THEN
      RETURN;
    END;
    IF (offset < 0) OR (EasyCheck <= offset) THEN
      need := MSIR.NilNeed.Always;
    ELSIF IsLoophole (e) THEN
      need := MSIR.NilNeed.Access;
    END;
    MSIRBuilder.EmitNilCheck (v, ORD (M3CG.RuntimeError.BadMemoryReference),
                              need);
  END Emit;

PROCEDURE IsLoophole (e: Expr.T): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | CallExpr.T (ce) =>
        RETURN ce.args # NIL AND NUMBER (ce.args^) > 0
           AND LoopholeExpr.Operand (ce.args[0]) # ce.args[0];
    ELSE RETURN FALSE;
    END;
  END IsLoophole;

PROCEDURE CompileLV (p: P;  VAR container: MSIR.Value): MSIR.Value =
  BEGIN
    RETURN Expr.HeapLValue (p.a, container);
  END CompileLV;

BEGIN
END NilChkExpr.
