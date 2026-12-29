(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: InExpr.m3                                             *)
(* Last modified on Fri Jul  8 09:48:45 PDT 1994 by kalsow     *)
(*      modified on Thu Nov 29 03:31:28 1990 by muller         *)

MODULE InExpr;

IMPORT Expr, ExprRep, Type, SetType, Bool, SetExpr;
IMPORT Target, TInt;
IMPORT MSIR, MSIRBuilder, MSIRType;

TYPE
  P = ExprRep.Tab BRANDED "InExpr.P" OBJECT
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := Check;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckAB;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        note_write   := ExprRep.NotWritable;
        exprAlign    := ExprRep.ExprBoolAlign;
        compile      := Compile;
      END;

PROCEDURE New (a, b: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a       := a;
    p.b       := b;
    p.type    := Bool.T;
    p.repType := Bool.T;
    RETURN p;
  END New;

PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR ta, tb, tc: Type.T;
  BEGIN
    Expr.TypeCheck (p.a, cs);
    Expr.TypeCheck (p.b, cs);
    ta := Type.Base (Expr.TypeOf (p.a));
    tb := Type.Base (Expr.TypeOf (p.b));
    IF SetType.Split (tb, tc) AND Type.IsSubtype (ta, Type.Base (tc)) THEN
      (*ok *)
    ELSE
      p.type := Expr.BadOperands ("IN", ta, tb);
    END;
  END Check;

PROCEDURE Compile (p: P): MSIR.Value =
  (* IN yields a BOOLEAN — widen the i1 membership result to ZType (i64). *)
  VAR r := CompileRaw (p);
  BEGIN
    IF r # NIL AND MSIR.Kind (MSIR.ValueType (r)) = MSIR.TypeKind.I1 THEN
      r := MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", r,
                           MSIR.TI (Target.Integer.size));
    END;
    RETURN r;
  END Compile;

PROCEDURE CompileRaw (p: P): MSIR.Value =
  VAR
    set, range              : Type.T;
    b                       : BOOLEAN;
    min, max, emin, emax    : Target.Int;
    info                    : Type.Info;
    minI, maxI              : INTEGER;
    minOrd, maxOrd          : INTEGER;
    needRangeCheck          : BOOLEAN;
    elt, setVal, shifted, bit : MSIR.Value;
    blk                       : MSIR.Block;
    ti                        : MSIR.T;
  BEGIN
    set := Type.Base (Type.CheckInfo (Expr.TypeOf (p.b), info));
    b := SetType.Split (set, range);
    IF NOT b THEN MSIRBuilder.Abandon ("InExpr: SetType.Split failed"); RETURN NIL END;
    b := Type.GetBounds (range, min, max);
    IF NOT b THEN MSIRBuilder.Abandon ("InExpr: GetBounds failed"); RETURN NIL END;
    Expr.GetBounds (p.a, emin, emax);
    needRangeCheck := TInt.LT (emin, min) OR TInt.LT (max, emax);

    IF NOT TInt.ToInt (min, minI) THEN
      MSIRBuilder.Abandon ("InExpr: set domain min out of INTEGER range");
      RETURN NIL;
    END;
    minOrd := minI;
    maxOrd := 0;
    IF needRangeCheck THEN
      IF NOT TInt.ToInt (max, maxI) THEN
        MSIRBuilder.Abandon ("InExpr: set domain max out of INTEGER range");
        RETURN NIL;
      END;
      maxOrd := maxI;
    END;

    ti  := MSIRType.SetT (info.size);
    blk := MSIRBuilder.CurrentBlock ();
    setVal := Expr.Compile (p.b);
    IF setVal = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    elt := Expr.Compile (p.a);
    IF elt = NIL THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    (* Enum-typed element values are integers in representation; retype to TI(N)
       so that arithmetic operations receive consistently-kinded operands.
       RetypeValue emits no instruction — TEnum and TI(N) both lower to iN. *)
    IF MSIR.Kind (MSIR.ValueType (elt)) = MSIR.TypeKind.Enum THEN
      elt := MSIR.RetypeValue (elt, MSIR.TI (MSIR.BitWidth (MSIR.ValueType (elt))));
    END;

    IF MSIRBuilder.IsWideSet (MSIR.ValueType (setVal)) THEN
      (* A multi-word set: set_member on the element's bit index, which
         must lie in the set's domain (D19); outside it the answer is FALSE. *)
      VAR iT := MSIR.TI (Target.Integer.size);
          et := iT;
          adj, inRange, member: MSIR.Value;
      BEGIN
        IF NOT needRangeCheck THEN
          RETURN MSIR.BuildSetMember (blk, "", setVal,
                                      MSIRBuilder.SetIndex (blk, elt, minOrd));
        END;
        (* compared at the element's own width, before a LONGINT is narrowed
           to an INTEGER *)
        IF MSIR.BitWidth (MSIR.ValueType (elt)) > Target.Integer.size THEN
          et := MSIR.TI (MSIR.BitWidth (MSIR.ValueType (elt)));
        END;
        adj := MSIRBuilder.CoerceToMSIR (blk, elt, et);
        IF minOrd # 0 THEN
          adj := MSIR.BuildISub (blk, "", adj, MSIR.ConstInt (et, minOrd));
        END;
        inRange := MSIR.BuildICmp (blk, "", MSIR.CmpPred.Ule, adj,
                                   MSIR.ConstInt (et, maxOrd - minOrd));
        adj := MSIRBuilder.CoerceToMSIR (blk, adj, iT);
        adj := MSIR.BuildSelect (blk, "", inRange, adj, MSIR.ConstZero (iT));
        member := MSIR.BuildSetMember (blk, "", setVal, adj);
        RETURN MSIR.BuildIAnd (blk, "", inRange, member);
      END;
    END;

    (* Work in the wider of the set type and the element type so that all
       operands to binary instructions have the same type.  setVal is
       zero-extended (set bits stay in the low bits); elt is sign-extended
       so that negative ordinals become large unsigned values and correctly
       fail the range check. *)
    VAR wt := ti;
        wBW := info.size;
    BEGIN
      IF MSIR.BitWidth (MSIR.ValueType (elt)) > info.size THEN
        wt  := MSIR.ValueType (elt);
        wBW := MSIR.BitWidth (wt);
      END;
      IF MSIR.BitWidth (MSIR.ValueType (setVal)) < wBW THEN
        setVal := MSIR.BuildZExt (blk, "", setVal, wt);
      END;
      IF MSIR.BitWidth (MSIR.ValueType (elt)) < wBW THEN
        elt := MSIR.BuildSExt (blk, "", elt, wt);
      END;

      (* adj = elt - minOrd; negative/large elt → large unsigned → range check fails *)
      VAR adj := elt;
      BEGIN
        IF minOrd # 0 THEN
          adj := MSIR.BuildISub (blk, "", elt,
                                 MSIR.ConstInt (wt, minOrd));
        END;

        (* Clamp the shift count so lshr is always defined (a shift amount
           >= the bit width is poison in LLVM).  A bitmask (adj AND wBW-1)
           only works when wBW is a power of two; multi-word sets have
           non-power-of-two widths (e.g. SET OF [0..191] is i192), where
           masking would corrupt valid shift amounts (98 AND 191 = 34).  Use a
           select: an out-of-range adj (unsigned compare, so negative adj maps
           to a huge value too) shifts by 0, and for those the inRange guard
           below zeroes the membership result. *)
        VAR isValid   := MSIR.BuildICmp (blk, "", MSIR.CmpPred.Ult, adj,
                           MSIR.ConstInt (wt, wBW));
            adjMasked := MSIR.BuildSelect (blk, "", isValid, adj,
                           MSIR.ConstZero (wt));
        BEGIN
          shifted := MSIR.BuildILShr (blk, "", setVal, adjMasked);
          bit     := MSIR.BuildIAnd  (blk, "", shifted, MSIR.ConstInt (wt, 1));
          VAR membership := MSIR.BuildICmp (blk, "", MSIR.CmpPred.Ne,
                                            bit, MSIR.ConstZero (wt));
          BEGIN
            IF needRangeCheck THEN
              (* inRange: (adj as unsigned) <= (maxOrd - minOrd) *)
              VAR cardinality := maxOrd - minOrd;
                  inRange     := MSIR.BuildICmp (blk, "", MSIR.CmpPred.Ule, adj,
                                                 MSIR.ConstInt (wt, cardinality));
              BEGIN
                RETURN MSIR.BuildIAnd (blk, "", inRange, membership);
              END;
            END;
            RETURN membership;
          END;
        END;
      END;
    END;
  END CompileRaw;

PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2, e3: Expr.T;
  BEGIN
    e1 := Expr.ConstValue (p.b);
    e2 := Expr.ConstValue (p.a);
    e3 := NIL;
    IF (e1 = NIL) OR (e2 = NIL) THEN
    ELSIF SetExpr.Member (e1, e2, e3) THEN
    END;
    RETURN e3;
  END Fold;

BEGIN
END InExpr.
