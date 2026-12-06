(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: SubscriptExpr.m3                                      *)
(* Last modified on Thu Nov 10 12:06:15 PST 1994 by kalsow     *)
(*      modified on Thu Mar  7 01:44:07 1991 by muller         *)

MODULE SubscriptExpr;

IMPORT CG, Expr, ExprRep, ArrayType, Error, Type, Int, LInt;
IMPORT ArrayExpr, OpenArrayType, Host, EnumExpr;
IMPORT CheckExpr, SubtractExpr, IntegerExpr, ErrType;
IMPORT RefType, DerefExpr, Target, TInt, M3RT, RunTyme;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType, CaptureAnalysis;

TYPE
  P = ExprRep.Tab BRANDED "SubscriptExpr.P" OBJECT
        biased_b     : Expr.T; (* Subscript minus lowerBound. *) 
        lhsOpenDepth : INTEGER; (* Open depth of lhs's type. *)
        tmp          : CG.Val;
        OMDopeVal    : CG.Val (* Dope of outermost array, if it's open. *);
        OMOpenDepth  : INTEGER := 0 (* Open depth of outermost array. *); 
        taBase       : Type.T; 
        leftSs       : P; (* p.a if it's a P; NIL otherwise. *) 
        ssDepth      : INTEGER; (* 1-origin, R to L depth of this subscript in an
                                   unbroken sequence of subscripts. *)
        shapeSs      : INTEGER; (* L to R shape subscript corresponding to
                                   this array subscript, in OMDopeVal. *)
        checkedPass1 : BOOLEAN 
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
        evaluate     := Fold;
        isEqual      := ExprRep.EqCheckAB;
        getBounds    := ExprRep.NoBounds;
        isWritable   := IsWritable;
        isDesignator := IsDesignator;
        isZeroes     := ExprRep.IsNever;
        genFPLiteral := ExprRep.NoFPLiteral;
        prepLiteral  := ExprRep.NoPrepLiteral;
        genLiteral   := ExprRep.NoLiteral;
        note_write   := NoteWrites;
        exprAlign    := SubscriptExprAlign;
        captureLV := CaptureLV;
        compileMSIR       := CompileMSIR;
        compileLValueMSIR := LValueMSIR;
        bitLocMSIR        := BitLocElemMSIR;
        inFrame           := InFrame;
      END;

(* EXPORTED: *) 
PROCEDURE New (a, b: Expr.T): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.a            := a;
    p.b            := b;
    p.leftSs       := NIL; 
    p.ssDepth      := 0;
    p.shapeSs      := 0;
    p.biased_b     := NIL;
    p.lhsOpenDepth := 0;
    p.tmp          := NIL;
    p.checkedPass1 := FALSE; 
    p.checked      := FALSE; 
    RETURN p;
  END New;

(* Externally dispatched-to: *) 
PROCEDURE TypeOf (p: P): Type.T =
  VAR ta, ti, te: Type.T;
  BEGIN
    ta := Type.Base (Expr.TypeOf (p.a));

    IF RefType.Is (ta) THEN
      (* auto-magic dereference *)
      p.a := DerefExpr.New (p.a);
      p.a.origin := p.origin;
      ta := Type.Base (Expr.TypeOf (p.a));
    END;

    IF ArrayType.Split (ta, ti, te)
      THEN RETURN te;
      ELSE RETURN ta;
    END;
  END TypeOf;

(* Externally dispatched-to: *)
PROCEDURE RepTypeOf (p: P): Type.T =
  VAR ta, ti, te: Type.T;
  BEGIN
    ta := Type.Base (Expr.RepTypeOf (p.a));

    IF RefType.Is (ta) THEN
      (* auto-magic dereference *)
      p.a := DerefExpr.New (p.a);
      p.a.origin := p.origin;
      ta := Type.Base (Expr.RepTypeOf (p.a));
    END;

    IF ArrayType.Split (ta, ti, te)
      THEN RETURN te;
      ELSE RETURN ta;
    END;
  END RepTypeOf;

PROCEDURE GenRangeCheck
  (p: P; mini, maxi, minb, maxb: Target.Int; VAR cs: Expr.CheckState) =
  VAR z: Target.Int;
  VAR b: BOOLEAN; 
  BEGIN
    IF TInt.LT (minb, mini) AND TInt.LT (maxi, maxb) THEN
      b := TInt.Subtract (maxi, mini, z);  <*ASSERT b *>
      p.biased_b := CheckExpr.New (p.biased_b, TInt.Zero, z,
                                   CG.RuntimeError.SubscriptOutOfRange);
      p.biased_b.origin := p.origin;
      Expr.TypeCheck (p.biased_b, cs);
    ELSIF TInt.LT (minb, mini) THEN
      IF TInt.LT (maxb, mini) THEN
        Error.Warn (2, "Will raise runtime error if executed: "
          & "subscript is below array index type.");
      END;
      p.biased_b := CheckExpr.NewLower (p.biased_b, TInt.Zero,
                                   CG.RuntimeError.SubscriptOutOfRange);
      p.biased_b.origin := p.origin;
      Expr.TypeCheck (p.biased_b, cs);
    ELSIF TInt.LT (maxi, maxb) THEN
      IF TInt.LT (maxi, minb) THEN
        Error.Warn (2, "Will raise runtime error if executed: "
          & "subscript is above array index type.");
      END;
      b := TInt.Subtract (maxi, mini, z);  <*ASSERT b *>
      p.biased_b := CheckExpr.NewUpper (p.biased_b, z,
                                   CG.RuntimeError.SubscriptOutOfRange);
      p.biased_b.origin := p.origin;
      Expr.TypeCheck (p.biased_b, cs);
    END;
  END GenRangeCheck;
  
(* Externally dispatched-to: *)
(* Called only with the rightmost (topmost) of an uninterrupted sequence
   of subscripts.  An implicit dereference counts as an interruption. *) 
PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  BEGIN
    DirectCheckPass1 (p, cs); 
    DirectCheckPass2 (p, cs, ssDepth := 1); 
  END Check;

PROCEDURE DirectCheckPass1 (p: P; VAR cs: Expr.CheckState) =
(* For this SubscriptExpr, do just enough to ascertain whether an implied
   dereference of its left operand is needed.  Fully check deeper LHS
   subexpression nodes that are not Ps.
   POST: p.leftSs and p.type are computed.
   POST: p.checkedPass1. *) 
  VAR ta, ti: Type.T;
  BEGIN
    IF p = NIL THEN RETURN END;
    IF p.checkedPass1 THEN RETURN END;
    TYPECASE p.a OF
    | NULL =>
        p.type := ErrType.T;
        p.checkedPass1 := TRUE; 
        RETURN;
    | P (pa) => (* Left operand is another subscript expression node. *)  
      DirectCheckPass1 (pa, cs);
      ta := Type.Check(Type.Base (Expr.TypeOf (p.a)));
      IF RefType.Is (ta) THEN (* Insert an implicit dereference. *)
        (* But first finish subscript node pa, as top-level. *)
        DirectCheckPass2 (pa, cs, ssDepth := 1); 
        p.leftSs := NIL; 
        p.a := DerefExpr.New (pa);
        p.a.origin := p.origin;
        Expr.TypeCheck (p.a, cs);
        ta := Type.Check (Type.Base (Expr.TypeOf (p.a)));
      ELSE
        p.leftSs := pa;
      END;
    ELSE
      Expr.TypeCheck (p.a, cs);
      ta := Type.Check (Type.Base (Expr.TypeOf (p.a)));
      IF RefType.Is (ta) THEN (* Insert an implicit dereference. *)
        p.a := DerefExpr.New (p.a);
        p.a.origin := p.origin;
        Expr.TypeCheck (p.a, cs);
        ta := Type.Check (Type.Base (Expr.TypeOf (p.a)));
      END; 
      IF OpenArrayType.Is (ta) THEN
        (* An array constructor of an open array type is subscripted as an
           open array, through its dope.  Left to itself it is represented
           as a fixed array with no dope (its shape is static), and the
           subscript read its first elements as one. *)
        ArrayExpr.NoteTargetType (p.a, ta);
      END;
    END; 
    IF NOT ArrayType.Split (ta, ti, p.type) THEN
      Error.Msg
        ("Subscripted expression must be an array or reference thereto.");
      p.type := ErrType.T;
      ta := ErrType.T;
    END;
    p.taBase := ta;
    p.checkedPass1 := TRUE; 
  END DirectCheckPass1;

PROCEDURE DirectCheckPass2 (p: P; VAR cs: Expr.CheckState; ssDepth: INTEGER) =
(* We need the ssDepth parameter for recursing between immediately
   successive subscript nodes. *) 
  VAR
    ti, te, tb: Type.T;
    mini, maxi, minb, maxb: Target.Int;
    b: BOOLEAN;
  BEGIN
    IF p = NIL THEN RETURN END;
    IF p.checked THEN RETURN END;
    p.ssDepth := ssDepth;
    IF p.leftSs # NIL THEN
      DirectCheckPass2 (p.leftSs, cs, ssDepth+1);
    END;

    IF p.taBase = NIL OR p.taBase = ErrType.T THEN
      p.checked := TRUE;
      RETURN;
    END; 
    
    p.lhsOpenDepth := OpenArrayType.OpenDepth (p.taBase);
    IF p.leftSs = NIL THEN p.shapeSs := 0
    ELSE p.shapeSs := p.leftSs.shapeSs + 1
    END; 
    
    IF p.ssDepth = 1 AND p.lhsOpenDepth > 1
       AND OpenArrayType.EltsAreBitAddressed(p.type) THEN 
      Error.Msg
        ("CM3 restriction: Open array of non-byte-aligned elements cannot "
          & "be partially subscripted (2.2.5).");
      p.type := ErrType.T;
    END; 

    Expr.NeedsAddress (p.a);
    b := ArrayType.Split (p.taBase, ti, te); <* ASSERT b *>

    EVAL Type.GetBounds (ti, mini, maxi);
    Expr.TypeCheck (p.b, cs);
    tb := Expr.TypeOf (p.b);

    Expr.GetBounds (p.b, minb, maxb);

    p.biased_b := p.b;
    IF (ti = NIL) THEN (* p.a has open array type. *)
      IF NOT Type.IsSubtype (tb, Int.T) THEN
        Error.Msg ("open arrays must be indexed by INTEGER expressions");
        tb := Int.T;
      END;
    ELSIF Type.IsSubtype (tb, Type.Base (ti)) THEN
      (* the index value's type has a common base type with the index type *)
      IF NOT TInt.EQ (mini, TInt.Zero) THEN
        IF Type.IsSubtype (tb, LInt.T)
          THEN ti := LInt.T;
          ELSE ti := Int.T;
        END;
        p.biased_b :=
            SubtractExpr.New (p.b, IntegerExpr.New (ti, mini), TRUE);
        p.biased_b.origin := p.origin;
        Expr.TypeCheck (p.biased_b, cs);
      END;
      GenRangeCheck (p, mini, maxi, minb, maxb, cs)

    ELSE
      Error.Msg ("Subscript not assignable to array's index type.");
    END;
    p.checked := TRUE; 
  END DirectCheckPass2;

(* Externally dispatched-to: *) 
PROCEDURE NeedsAddress (p: P) =
  BEGIN
    Expr.NeedsAddress (p.a);
  END NeedsAddress;

PROCEDURE SubscriptExprAlign (p: P): Type.BitAlignT =
  VAR arrayAlign, eltPack: INTEGER;
  VAR ta, ti, te, targetType: Type.T;
  VAR minb, maxb: Target.Int;
  BEGIN
    arrayAlign := Expr.Alignment(p.a);
    ta := Type.Base (Expr.TypeOf(p.a));
    IF RefType.Split (ta, (*OUT*)targetType) THEN (* Implicit dereference. *)
       ta := Type.Base (targetType)
    END;
    eltPack := ArrayType.EltPack(ta);
    IF ArrayType.Split(ta, ti, te) THEN
      IF ti # NIL THEN (* Fixed array. *)
        Expr.GetBounds (p.b, minb, maxb);
        IF TInt.LE (maxb, minb) THEN (* one or fewer elements accessible. *)
          RETURN arrayAlign (* element's align is no smaller than array's. *);
        END
      END;
      RETURN CG.GCD (arrayAlign, eltPack);
    END;
    RETURN Expr.Alignment (p.a);
  END SubscriptExprAlign;

(* The storage holding the elements: the array itself if it is fixed, or
   NIL (the heap, or an open array parameter's referent) if it is open. *)
PROCEDURE ElementStorage (p: P): Expr.T =
  BEGIN
    IF OpenArrayType.Is (Expr.TypeOf (p.a)) THEN RETURN NIL END;
    RETURN p.a;
  END ElementStorage;

PROCEDURE InFrame (p: P): BOOLEAN =
  VAR s := ElementStorage (p);
  BEGIN
    RETURN (s # NIL) AND s.inFrame ();
  END InFrame;

(* Externally dispatched-to: *) 
PROCEDURE Prep (p: P) =
  BEGIN
    PrepLV (p, traced := FALSE);
    IF Expr.LoadNeedsBarrier (ElementStorage (p), p.type) THEN
      Compile (p, StaticOnly := FALSE);
      RunTyme.EmitCheckLoadTracedRef ();
      p.tmp := CG.Pop ();
    END
  END Prep;

(* Externally dispatched-to: *) 
PROCEDURE PrepLV (p: P; traced: BOOLEAN) =
  VAR e := Expr.ConstValue (p.biased_b);
  BEGIN
    IF (e # NIL) THEN p.biased_b := e; END;
    EVAL Expr.CheckUseFailure (p.a);
    IF Expr.IsDesignator (p.a)
      THEN Expr.PrepLValue (p.a, traced);
      ELSE Expr.Prep (p.a);
    END;
    Expr.Prep (p.biased_b);
  END PrepLV;

(* Externally dispatched-to: *) 
PROCEDURE Compile (p: P; StaticOnly: BOOLEAN) =
  BEGIN
    <* ASSERT NOT StaticOnly *>
    IF p.tmp = NIL THEN
      CompileLV (p, StaticOnly := StaticOnly);
      Type.LoadScalar (p.type) (* Loads only if not a struct. *);
    ELSE
      CG.Push (p.tmp);
      CG.Free (p.tmp);
      p.tmp := NIL;
    END
  END Compile;

PROCEDURE StaticSs (p: P; VAR subscript: INTEGER): BOOLEAN (* It's static *) =
  VAR e: Expr.T;
  VAR ssIsStatic := FALSE;
  VAR t: Type.T;
  VAR subs: Target.Int;
  BEGIN
    e := Expr.ConstValue (p.biased_b);
    IF e = NIL THEN RETURN FALSE
    ELSE 
      ssIsStatic
        := IntegerExpr.Split (e, subs, t) OR EnumExpr.Split (e, subs, t);
      ssIsStatic := ssIsStatic AND TInt.ToInt (subs, subscript);
      RETURN ssIsStatic
    END;
  END StaticSs; 

(* Externally dispatched-to: *) 
PROCEDURE CompileLV (p: P; traced := FALSE; StaticOnly: BOOLEAN) =
  VAR
    ti, te      : Type.T;
    subscript   : INTEGER;
    newShapeLast: INTEGER;
    ta          := Type.Base (Expr.TypeOf (p.a));
    tb          := Type.Base (Expr.TypeOf (p.b));
    elt_pack    := ArrayType.EltPack (ta);
    newDopeVar  : CG.Var;
    b             := ArrayType.Split (ta, ti, te);
  BEGIN
    <* ASSERT NOT StaticOnly *>
    <* ASSERT b *>

    IF Expr.IsDesignator (p.a)
      THEN Expr.CompileLValue (p.a, traced);
      ELSE Expr.Compile (p.a);
    END;

    IF (p.lhsOpenDepth = 0) THEN
    (* p.a has fixed array type.
       Top of CG stack is address of the elements.
       Replace it by address of subscripted element. *) 

      IF StaticSs (p, subscript) THEN
        IF subscript # 0 THEN
          CG.Add_offset (subscript * elt_pack (* bits. *));
        END 
      ELSE
        Expr.Compile (p.biased_b);
        IF Type.IsSubtype (tb, LInt.T) THEN
          CG.Loophole (Target.Longint.cg_type, Target.Integer.cg_type);
        END;
        ArrayType.GenIndex (ta);
        CG.Boost_addr_alignment (ArrayType.EltAlign (ta));
      END;

    ELSE (* p.a has open array type. *) 
      IF p.leftSs = NIL THEN
        (* This is the leftmost subscript, to the outermost array.  Top of CG stack
           is address of the dope.  Save the dope in p.OMDopeVal and replace it
           on the CG stack by the elements' addr. *) 
        p.OMDopeVal := CG.Pop ();
        CG.Push (p.OMDopeVal);
        CG.Open_elt_ptr (ArrayType.EltAlign (ta));
        p.OMOpenDepth := p.lhsOpenDepth;
      ELSE (* Copy OMDopeVal and OMOpenDepth up from the subscript to the left. *) 
        p.OMDopeVal := p.leftSs.OMDopeVal;
        (* Top of CG stack is already the address of the elements. *)
        p.OMOpenDepth := p.leftSs.OMOpenDepth;
      END; 

      IF p.ssDepth = 1 AND p.lhsOpenDepth > 1 THEN
      
      (* This is the RM subscript, but p.a has additional open dimensions after
         this one. The final result will be an open array, so must build new
         dope and leave its address on the CG stack.  Check will have prevented
         non-open elements from being non-byte-aligned. *)
         
        (* allocate a new dope vector *)
        newDopeVar := OpenArrayType.DeclareDopeTemp (te);
        newShapeLast := p.OMOpenDepth - p.shapeSs - 2; 

        (* copy the suffix of the shape portion of the dope vector *)
        FOR i := 0 TO newShapeLast DO
          CG.Push (p.OMDopeVal);
          CG.Open_size (i+p.shapeSs+1);
          CG.Store_int
           (Target.Integer.cg_type, newDopeVar,
            M3RT.OA_sizes + i * Target.Integer.pack);
        END;

        (* build the new data pointer *)

        Expr.Compile (p.biased_b);
        IF Host.doRangeChk THEN (* range check the subscript *)
          CG.Push (p.OMDopeVal);
          CG.Open_size (p.shapeSs);
          CG.Check_index (CG.RuntimeError.SubscriptOutOfRange);
        END;

        FOR i := 0 TO newShapeLast DO
          CG.Load_int (Target.Integer.cg_type,
                       newDopeVar, M3RT.OA_sizes + i * Target.Integer.pack);
          CG.Multiply (Target.Word.cg_type);
        END;
        (* This is where we cannot handle sub-byte elements.  newDopeVar can only
           hold a byte-aligned address or better, and Index_bytes requires a
           bit size that is a multiple of byte size. *) 
        CG.Index_bytes (elt_pack);
        CG.Store_addr (newDopeVar, M3RT.OA_elt_ptr);
        CG.Load_addr_of_temp (newDopeVar, 0, Target.Address.align);
      ELSE
      (* Either there is another subscript to the right, or the element
         is not an array.  Either way, leave the address of the element
         on top of the CG stack.  It will be a CG.Val, and can represent
         a bit-level component. *)
         
        Expr.Compile (p.biased_b);
        IF Host.doRangeChk THEN (* range check the subscript *)
          CG.Push (p.OMDopeVal);
          CG.Open_size (p.shapeSs);
          CG.Check_index (CG.RuntimeError.SubscriptOutOfRange);
        END;
        FOR I := p.shapeSs + 1 TO p.OMOpenDepth - 1 DO 
          CG.Push (p.OMDopeVal);
          CG.Open_size (I);
          CG.Multiply (Target.Word.cg_type); 
        END;
(* CHECK: Can we just use some CG op directly here? See CG.Index_bits. *)
        ArrayType.GenIndex (ta); 
        CG.Boost_addr_alignment (OpenArrayType.EltAlign (ta));
      END;
    END;
  END CompileLV;

(* Externally dispatched-to: *) 
PROCEDURE IsDesignator (p: P;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsDesignator (p.a);
  END IsDesignator;

(* Externally dispatched-to: *) 
PROCEDURE IsWritable (p: P;  lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN Expr.IsWritable (p.a, lhs);
  END IsWritable;

(* Externally dispatched-to: *) 
PROCEDURE Fold (p: P): Expr.T =
  VAR e1, e2, e3: Expr.T;
  BEGIN
    e1 := Expr.ConstValue (p.a);
    e2 := Expr.ConstValue (p.b);
    e3 := NIL;
    IF e1 = NIL OR e2 = NIL THEN RETURN NIL
    ELSIF ArrayExpr.ConstSubscript (e1, e2, e3) THEN RETURN e3
    ELSE RETURN NIL; END;
  END Fold;

PROCEDURE NoteWrites (p: P) =
  BEGIN
    Expr.NoteWrite (p.a);
  END NoteWrites;

(* MSIR support: fixed (non-open) 1-D subscript only for v0. The index is
   already biased to 0..N-1 in p.biased_b. *)
PROCEDURE CheckIndexMSIR (idx, oa: MSIR.Value) =
  (* As Compile's CG.Check_index: with Host.doRangeChk, fault unless idx is
     below the length of dimension 0 of oa, an open array (or a constant one
     compiled to a fixed array).  Unsigned, so a negative idx faults too. *)
  VAR blk := MSIRBuilder.CurrentBlock ();
      intT := MSIR.TI (Target.Integer.size);
      len, i: MSIR.Value;
  BEGIN
    IF NOT Host.doRangeChk OR idx = NIL THEN RETURN END;
    CASE MSIR.Kind (MSIR.ValueType (oa)) OF
    | MSIR.TypeKind.OpenArray =>
        len := MSIR.BuildOpenArraySize (blk, "", oa, 0);
    | MSIR.TypeKind.FixedArray =>
        len := MSIR.ConstInt (intT, MSIR.FixedArrayLen (MSIR.ValueType (oa)));
    ELSE
      RETURN;
    END;
    i := MSIRBuilder.CoerceToMSIR (blk, idx, MSIR.ValueType (len));
    MSIRBuilder.EmitSubscriptCheck (i, len,
                                    ORD (CG.RuntimeError.SubscriptOutOfRange));
  END CheckIndexMSIR;

PROCEDURE CheckFlatIndexMSIR (idx: MSIR.Value;  n: INTEGER) =
  (* As CheckIndexMSIR, for an array of n elements. *)
  VAR intT := MSIR.TI (Target.Integer.size);
  BEGIN
    IF NOT Host.doRangeChk OR idx = NIL THEN RETURN END;
    MSIRBuilder.EmitSubscriptCheck (
      MSIRBuilder.CoerceToMSIR (MSIRBuilder.CurrentBlock (), idx, intT),
      MSIR.ConstInt (intT, n), ORD (CG.RuntimeError.SubscriptOutOfRange));
  END CheckFlatIndexMSIR;

PROCEDURE FlatElemMSIR (p: P;  flat, idxVal: MSIR.Value): MSIR.Value =
  (* p.a has an open array type but is laid out flat at "flat", with no dope
     (a constructor or constant whose shape is static): the address of its
     element idxVal.  An element that is itself an open array gets a dope
     here, so what a subscript yields is laid out as its type says. *)
  VAR elem, dope: MSIR.Value;  mt: MSIR.T;
  BEGIN
    CheckFlatIndexMSIR (idxVal,
      ArrayExpr.FlatLengthMSIR (p.a, flat, OpenArrayType.EltPack (p.taBase)));
    elem := MSIR.BuildArrayElemAddr (MSIRBuilder.CurrentBlock (), "", flat,
                                     idxVal);
    IF p.lhsOpenDepth <= 1 THEN RETURN elem END;
    IF NOT ArrayExpr.IsFlatMSIR (elem) THEN
      MSIRBuilder.Abandon ("open array laid out flat: element is not an array");
      RETURN NIL;
    END;
    dope := ArrayExpr.DopeOverFlatMSIR (elem, p.a, 1, p.lhsOpenDepth - 1,
                                        OpenArrayType.EltPack (p.taBase));
    IF dope = NIL THEN RETURN NIL END;
    mt := MSIRType.Translate (p.type);
    IF mt = NIL OR MSIR.Kind (mt) # MSIR.TypeKind.OpenArray THEN
      RETURN MSIRBuilder.BuildPtrByteOff (MSIRBuilder.CurrentBlock (), "",
                                          dope, 0);
    END;
    RETURN MSIR.RetypeValue (dope, MSIR.TPtr (mt));
  END FlatElemMSIR;

PROCEDURE LValueMSIR (p: P;  VAR container: MSIR.Value): MSIR.Value =
  VAR blk: MSIR.Block;
      arrAddr, idxVal, oa: MSIR.Value;
      oaBase_outer : MSIR.Value := NIL;  (* heap ptr for OA, for depth-2 fix *)
      heapBase := FALSE;
  BEGIN
    (* A sub-byte element of a packed array has no byte address
       (BitLocElemMSIR locates it).  Decide before evaluating anything, so a
       caller that then asks for the bit location evaluates once (B8). *)
    IF (p.lhsOpenDepth = 0 AND ArrayType.EltsAreBitAddressed (p.taBase))
       OR (p.lhsOpenDepth = 1
           AND OpenArrayType.EltsAreBitAddressed (p.taBase)) THEN
      RETURN NIL;
    END;
    idxVal := Expr.CompileMSIR (p.biased_b);
    IF idxVal = NIL THEN RETURN NIL END;
    (* GEP indices are sign-extended by LLVM; narrow types (e.g. i1 for
       BOOLEAN) must be zero-extended to i64 before use as an array index.
       Use ZExt here since subscript indices represent non-negative array
       positions; the signed-arithmetic widening fix is in AddExpr/MultiplyExpr
       where the index EXPRESSION is computed. *)
    VAR idxBits := MSIR.BitWidth (MSIR.ValueType (idxVal));
        intBits := Target.Integer.size;
    BEGIN
      IF idxBits > 0 AND idxBits < intBits THEN
        blk := MSIRBuilder.CurrentBlock ();
        idxVal := MSIR.BuildZExt (blk, "", idxVal, MSIR.TI (intBits));
      END;
    END;
    IF p.lhsOpenDepth # 0 THEN
      (* Open array: try LValueMSIR on the base to detect a heap gc_ref.
         - If LValueMSIR succeeds (e.g. Subarray.LValueMSIR → ptr(OAT), or
           DerefExpr.LValueMSIR → gc_ref(OAT)): load the dope vector from the
           result.  For gc_ref(OAT), also set the GC write-barrier container.
         - If the base has no lvalue (NIL without abandoning), fall back to
           CompileMSIR, which returns the dope vector value directly.  If it
           abandoned, the procedure is lost: stop.
         This avoids double-emitting code (do NOT call both LValueMSIR and
         CompileMSIR for the same expression). *)
      VAR oaBase     : MSIR.Value;
      BEGIN
        oaBase := Expr.HeapLValueMSIR (p.a, container);
        oaBase_outer := oaBase;  (* save for depth-2+ fix *)
        IF ArrayExpr.IsFlatMSIR (oaBase) THEN
          RETURN FlatElemMSIR (p, oaBase, idxVal);
        ELSIF oaBase # NIL THEN
          VAR oaBaseT := MSIR.ValueType (oaBase);
          BEGIN
            IF MSIR.Kind (oaBaseT) = MSIR.TypeKind.GcRef THEN
              heapBase := TRUE;
              container := oaBase;  (* a heap open array *)
            END;
            (* Load the dope vector through the pointer (ptr or gc_ref).
               When oaBase came from a capture param (TPtr(TVoid())), EltType
               yields TVoid — use the known open-array type from p.taBase instead. *)
            blk := MSIRBuilder.CurrentBlock ();
            VAR eltT := MSIR.EltType (oaBaseT);
            BEGIN
              IF MSIR.Kind(eltT) = MSIR.TypeKind.Void THEN
                eltT := MSIRType.Translate(p.taBase);
              END;
              oa := MSIR.BuildLoad (blk, "", eltT, oaBase);
            END;
          END;
        ELSE
          (* No lvalue: CompileMSIR returns the dope VALUE. *)
          IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
          container := NIL;
          oa := Expr.CompileMSIR (p.a);
        END;
      END;
      IF oa = NIL THEN RETURN NIL END;
      blk := MSIRBuilder.CurrentBlock ();
      (* The subscript indexes dimension 0 of what is left of the array. *)
      CheckIndexMSIR (idxVal, oa);
      blk := MSIRBuilder.CurrentBlock ();
      (* CONST open arrays may compile to FixedArray in MSIR (size known at
         compile time).  Spill to an alloca and use BuildArrayElemAddr so the
         element address is computed without needing a dope vector. *)
      IF MSIR.Kind (MSIR.ValueType (oa)) = MSIR.TypeKind.FixedArray THEN
        VAR tmp := MSIR.BuildAlloca (blk, "", MSIR.ValueType (oa));
        BEGIN
          MSIR.BuildStore (blk, oa, tmp);
          blk := MSIRBuilder.CurrentBlock ();
          RETURN MSIR.BuildArrayElemAddr (blk, "", tmp, idxVal);
        END;
      END;
      (* FLAT rank-N model (M3 runtime dope contract): the MSIR open-array rank
         now equals the remaining M3 open depth; data is flat row-major.  A
         PARTIAL subscript (rank > 1) consumes dimension 0 and yields a rank-1
         lower virtual sub-dope over the flat data:
           rowBytes = (n1 * .. * n_{rank-1} * eltPack) / 8
           row_ptr  = data + idx * rowBytes.
         eltPack is the packed bit size of the nearest NON-open element (CG's
         NonopenEltPack) — bit-accurate so sub-byte packs (BITS 4) work. *)
      VAR msirRank := MSIR.OpenArrayRank (MSIR.ValueType (oa));
      BEGIN
        IF msirRank > 1 THEN
          VAR intT    := MSIR.TI (Target.Integer.size);
              shapeB     := M3RT.OA_sizes DIV Target.Byte;
              intB    := Target.Integer.size DIV Target.Byte;
              eltPack := OpenArrayType.EltPack (p.taBase);
              zeros   := NEW (REF ARRAY OF MSIR.Value, msirRank);
              rowElts, rowBytes, dataPtr : MSIR.Value;
          BEGIN
            IF eltPack < 0 THEN  (* 0: elements of no size, rows of no bytes *)
              MSIRBuilder.Abandon ("open-array partial subscript: no element pack");
              RETURN NIL;
            END;
            FOR k := 0 TO msirRank - 1 DO zeros[k] := MSIR.ConstInt (intT, 0) END;
            dataPtr := MSIR.BuildOpenArrayElemAddr (blk, "", oa, zeros^);
            rowElts := MSIR.BuildOpenArraySize (blk, "", oa, 1);
            FOR k := 2 TO msirRank - 1 DO
              rowElts := MSIR.BuildIMul (blk, "", rowElts,
                           MSIR.BuildOpenArraySize (blk, "", oa, k));
            END;
            IF eltPack MOD Target.Byte = 0 THEN
              rowBytes := MSIR.BuildIMul (blk, "", rowElts,
                            MSIR.ConstInt (intT, eltPack DIV Target.Byte));
            ELSE
              (* Sub-byte: rows of legal full-subscript chains are byte-aligned
                 (CM3 rejects partial subscripting of non-byte-aligned rows);
                 compute bytes = (rowElts*pack + 7) >> 3. *)
              rowBytes := MSIR.BuildILShr (blk, "",
                            MSIR.BuildIAdd (blk, "",
                              MSIR.BuildIMul (blk, "", rowElts,
                                MSIR.ConstInt (intT, eltPack)),
                              MSIR.ConstInt (intT, Target.Byte - 1)),
                            MSIR.ConstInt (intT, 3));
            END;
            VAR rowOff := MSIR.BuildIMul (blk, "", idxVal, rowBytes);
                rowPtr := MSIR.BuildPtrAddDyn (blk, "", dataPtr, rowOff);
                dopeT  := MSIR.TOpenArray (msirRank - 1,
                            MSIR.OpenArrayElt (MSIR.ValueType (oa)));
                dopeA  := MSIR.BuildAlloca (blk, "", dopeT);
            BEGIN
              MSIR.BuildStore (blk, rowPtr,
                MSIRBuilder.BuildPtrByteOff (blk, "", dopeA, 0));
              FOR k := 1 TO msirRank - 1 DO
                MSIR.BuildStore (blk,
                  MSIR.BuildOpenArraySize (blk, "", oa, k),
                  MSIRBuilder.BuildPtrByteOff (blk, "", dopeA,
                                               shapeB + (k - 1) * intB));
              END;
              RETURN dopeA;
            END;
          END;
        END;
      END;
      (* Final dimension.  Sub-byte packed elements have no element ADDRESS —
         return NIL (recoverable, NOT Abandon); BitLocElemMSIR locates them. *)
      IF OpenArrayType.EltsAreBitAddressed (p.taBase) THEN RETURN NIL END;
      VAR slot := MSIR.BuildOpenArrayElemAddr (blk, "", oa,
                                               ARRAY OF MSIR.Value{idxVal});
      BEGIN
        IF heapBase THEN
          VAR elemT := MSIRType.Translate (p.type);
          BEGIN
            IF elemT # NIL AND MSIR.Kind (elemT) = MSIR.TypeKind.GcRef THEN
              RETURN MSIR.RetypeValue (slot, MSIR.TGcSlot (MSIR.EltType (elemT)));
            END;
          END;
        END;
        RETURN slot;
      END;
    END;
    (* The base's lvalue (VAR designators, CONST arrays, call results).  If it
       has none (NIL without abandoning), materialize its value in a temp
       alloca; if it abandoned, the procedure is lost: stop. *)
    BEGIN
      arrAddr := Expr.HeapLValueMSIR (p.a, container);
      IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
      IF arrAddr = NIL THEN
        container := NIL;
        VAR arrVal := Expr.CompileMSIR (p.a);
            arrT2  : MSIR.T;
        BEGIN
          IF arrVal = NIL THEN RETURN NIL END;
          arrT2 := MSIR.ValueType (arrVal);
          IF MSIR.Kind (arrT2) # MSIR.TypeKind.FixedArray THEN
            MSIRBuilder.Abandon ("rvalue subscript base is not a fixed array in MSIR");
            RETURN NIL;
          END;
          blk := MSIRBuilder.CurrentBlock ();
          VAR tmp := MSIR.BuildAlloca (blk, "", arrT2);
          BEGIN
            MSIR.BuildStore (blk, arrVal, tmp);
            (* A designator with no address (an array packed at a bit
               offset in a record): the temporary is a copy to read from,
               and a store to an element of it would be lost.  The
               verifier rejects one. *)
            IF Expr.IsDesignator (p.a) THEN MSIR.MarkCopy (tmp) END;
            arrAddr := tmp;
          END;
        END;
      END;
    END;
    IF arrAddr = NIL THEN RETURN NIL END;
    (* Verify the array type is a FixedArray (or ptr→FixedArray or gc_ref→FixedArray)
       before calling BuildArrayElemAddr.  Packed / sub-word-element arrays
       produce non-FixedArray MSIR types and are not yet supported.
       For gc_ref(FixedArray) — heap-allocated fixed array via REF ARRAY[0..N-1] OF T —
       save the base as the GC write-barrier container and retype to ptr before GEP. *)
    VAR arrT := MSIR.ValueType (arrAddr);  arrayT: MSIR.T;
    BEGIN
      IF MSIR.Kind(arrT) = MSIR.TypeKind.Ptr THEN
        arrayT := MSIR.EltType (arrT);
      ELSIF MSIR.Kind(arrT) = MSIR.TypeKind.GcRef THEN
        arrayT := MSIR.EltType (arrT);
        heapBase := TRUE;
      ELSE
        arrayT := arrT;
      END;
      (* ByteArrayFallback: packed array with sub-byte elements (no element lvalue).
         Detect via EltsAreBitAddressed on the M3 type, NOT the MSIR element type,
         since ARRAY OF BOOLEAN also produces [N x i8] after the eltPack override. *)
      VAR baseM3 := Type.Base (Expr.TypeOf (p.a));  iT, eT: Type.T;
      BEGIN
        IF ArrayType.Split (baseM3, iT, eT)
           AND ArrayType.EltsAreBitAddressed (baseM3) THEN
          RETURN NIL;
        END;
      END;
      IF MSIR.Kind(arrayT) # MSIR.TypeKind.FixedArray THEN
        MSIRBuilder.Abandon ("packed/sub-word array subscript not yet supported in MSIR");
        RETURN NIL;
      END;
      IF heapBase THEN
        container := arrAddr;  (* a heap fixed array *)
        arrAddr := MSIR.RetypeValue (arrAddr, MSIR.TPtr (arrayT));
      END;
    END;
    blk := MSIRBuilder.CurrentBlock ();
    VAR slot := MSIR.BuildArrayElemAddr (blk, "", arrAddr, idxVal);
    BEGIN
      IF heapBase THEN
        VAR elemT := MSIRType.Translate (p.type);
        BEGIN
          IF elemT # NIL AND MSIR.Kind (elemT) = MSIR.TypeKind.GcRef THEN
            RETURN MSIR.RetypeValue (slot, MSIR.TGcSlot (MSIR.EltType (elemT)));
          END;
        END;
      END;
      (* An element of a constant array of multi-word sets is [N x i64] words
         as data (ArrayExpr.ConstArrayMSIR); its address addresses the set's
         wide-integer value. *)
      IF MSIR.Kind (MSIR.EltType (MSIR.ValueType (slot)))
           = MSIR.TypeKind.FixedArray THEN
        VAR elemT := MSIRType.Translate (p.type);
        BEGIN
          IF elemT # NIL AND MSIR.Kind (elemT) = MSIR.TypeKind.IWide THEN
            RETURN MSIR.RetypeValue (slot, MSIR.TPtr (elemT));
          END;
        END;
      END;
      RETURN slot;
    END;
  END LValueMSIR;

PROCEDURE GetPackedElemBase (p: P;  VAR idxVal: MSIR.Value;
                             VAR eltPack: INTEGER): MSIR.Value =
(* Shared helper for packed-element fixed-array subscripts.
   Computes the base pointer (points to the ByteArrayFallback byte array),
   the element index (biased, extended to Integer width), and eltPack.
   Returns NIL on failure (base not lvalue or index compilation failed). *)
  VAR arrBase: MSIR.Value;  blk: MSIR.Block;
      idxType: MSIR.T;  idxBits, intBits: INTEGER;
  BEGIN
    eltPack := ArrayType.EltPack (p.taBase);
    arrBase := Expr.LValueMSIR (p.a);
    IF arrBase = NIL THEN RETURN NIL END;
    idxVal := Expr.CompileMSIR (p.biased_b);
    IF idxVal = NIL THEN RETURN NIL END;
    idxType := MSIR.ValueType (idxVal);
    idxBits := MSIR.BitWidth (idxType);
    intBits := Target.Integer.size;
    IF idxBits > 0 AND idxBits < intBits THEN
      blk    := MSIRBuilder.CurrentBlock ();
      idxVal := MSIR.BuildZExt (blk, "", idxVal, MSIR.TI (intBits));
    END;
    RETURN arrBase;
  END GetPackedElemBase;

PROCEDURE OpenIndexMSIR (p: P): MSIR.Value =
(* p's index, less the lower bound, as an INTEGER. *)
  VAR idx := Expr.CompileMSIR (p.biased_b);  bits: INTEGER;
  BEGIN
    IF idx = NIL THEN RETURN NIL END;
    bits := MSIR.BitWidth (MSIR.ValueType (idx));
    IF bits > 0 AND bits < Target.Integer.size THEN
      idx := MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", idx,
                             MSIR.TI (Target.Integer.size));
    END;
    RETURN idx;
  END OpenIndexMSIR;

PROCEDURE OpenChainMSIR (p: P;  VAR oa, idx: MSIR.Value): BOOLEAN =
(* p subscripts an open array of elements under a byte, in a chain of
   subscripts a[i0]..[ik] of one open array a.  Set oa to a's dope and idx
   to the row-major index, among the elements at p's level, of the one p
   names: idx(left) * n(p.shapeSs) + ik.  Such an array is laid out with its
   elements side by side across all its open dimensions, so a row need not
   start on a byte and has no dope of its own (CompileLV works the same
   way, from its OMDopeVal).  Each index is checked against its dimension.
   The indexes are evaluated right to left, then a, as LValueMSIR does. *)
  VAR
    i, left, n, base: MSIR.Value;  blk: MSIR.Block;  cont: MSIR.Value;
    eltT: MSIR.T;
  BEGIN
    i := OpenIndexMSIR (p);
    IF i = NIL THEN RETURN FALSE END;
    IF p.leftSs # NIL THEN
      IF NOT OpenChainMSIR (p.leftSs, oa, left) THEN RETURN FALSE END;
    ELSE
      (* the outermost array: the address of its dope, or its dope *)
      base := ArrayExpr.OpenLValueMSIR (p.a, cont);
      IF base # NIL THEN
        eltT := MSIR.EltType (MSIR.ValueType (base));
        IF MSIR.Kind (eltT) # MSIR.TypeKind.OpenArray THEN
          eltT := MSIRType.Translate (p.taBase);
        END;
        IF eltT = NIL THEN RETURN FALSE END;
        oa := MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", eltT, base);
      ELSE
        IF MSIRBuilder.IsAbandoned () THEN RETURN FALSE END;
        oa := Expr.CompileMSIR (p.a);
      END;
      IF oa = NIL
         OR MSIR.Kind (MSIR.ValueType (oa)) # MSIR.TypeKind.OpenArray THEN
        RETURN FALSE;
      END;
      left := NIL;
    END;
    blk := MSIRBuilder.CurrentBlock ();
    n := MSIR.BuildOpenArraySize (blk, "", oa, p.shapeSs);
    IF Host.doRangeChk THEN
      MSIRBuilder.EmitSubscriptCheck (
        i, n, ORD (CG.RuntimeError.SubscriptOutOfRange));
      blk := MSIRBuilder.CurrentBlock ();
    END;
    IF left = NIL THEN
      idx := i;
    ELSE
      idx := MSIR.BuildIAdd (blk, "", MSIR.BuildIMul (blk, "", left, n), i);
    END;
    RETURN TRUE;
  END OpenChainMSIR;

PROCEDURE GetOpenPackedBase (p: P;  VAR idxVal: MSIR.Value;
                             VAR eltPack: INTEGER): MSIR.Value =
(* For an element under a byte of an open array (the last open dimension):
   the address of the array's elements, the element's index among them,
   and the element pack.  eltPack for open arrays is a power of two dividing
   Target.Byte (CM3 restriction: open scalar packs divide 64), so the
   Extract/InsertBitFieldDyn byte path applies and containerBits is unused. *)
  VAR oa: MSIR.Value;  blk: MSIR.Block;
      zeros: REF ARRAY OF MSIR.Value;
  BEGIN
    eltPack := OpenArrayType.EltPack (p.taBase);
    IF eltPack <= 0 OR eltPack >= Target.Byte THEN RETURN NIL END;
    IF NOT OpenChainMSIR (p, oa, idxVal) THEN RETURN NIL END;
    blk := MSIRBuilder.CurrentBlock ();
    zeros := NEW (REF ARRAY OF MSIR.Value,
                  MSIR.OpenArrayRank (MSIR.ValueType (oa)));
    FOR k := 0 TO LAST (zeros^) DO
      zeros[k] := MSIR.ConstInt (MSIR.TI (Target.Integer.size), 0);
    END;
    RETURN MSIR.BuildOpenArrayElemAddr (blk, "", oa, zeros^);
  END GetOpenPackedBase;

PROCEDURE BitLocElemMSIR (p: P;  VAR loc: MSIRBitLoc.T): BOOLEAN =
(* bitLocMSIR: the location of an element that has no byte address, with
   the array and index evaluated once: an element of a packed array whose
   elements are addressed by bits, or an element of any fixed array that is
   itself at a bit location.  FALSE, emitting nothing, for an element that
   has a byte address. *)
  VAR base, idxVal: MSIR.Value;  eltPack: INTEGER;  info: Type.Info;
  BEGIN
    IF p.lhsOpenDepth = 1
       AND OpenArrayType.EltsAreBitAddressed (p.taBase) THEN
      (* Final dimension of a packed open array: flat bit-packed data. *)
      base := GetOpenPackedBase (p, idxVal, eltPack);
      IF base = NIL THEN
        MSIRBuilder.Abandon ("packed open-array element not representable");
        RETURN FALSE;
      END;
      info.size := 0;  (* open-array packs are powers of two (byte path) *)
    ELSIF p.lhsOpenDepth = 0 THEN
      (* An array that is itself at a bit location (a field BITS 24 FOR
         ARRAY [0..2] OF CHAR after one of four bits; an element BITS 4 FOR
         ARRAY [0..3] OF BITS 1 FOR BOOLEAN): the element's location is the
         array's plus the index times the element's bits. *)
      VAR aLoc: MSIRBitLoc.T;  eInfo: Type.Info;
      BEGIN
        IF NOT ArrayType.EltsAreBitAddressed (p.taBase) THEN
          (* Elements of whole bytes.  One that is not just bits (a
             float, an address) is not read and written as bits: it is
             taken from the array's value, as before.  So is one that
             holds a traced reference, though its array cannot be at a
             bit location: BITS FOR is refused for a type that holds one
             (PackedType.Check). *)
          EVAL Type.CheckInfo (p.type, eInfo);
          IF eInfo.isTraced
             OR NOT (Type.IsOrdinal (p.type) OR Type.IsStructured (p.type)) THEN
            RETURN FALSE;
          END;
        END;
        IF Expr.BitLocMSIR (p.a, aLoc) THEN
          RETURN ElemOfBitLoc (p, aLoc, loc);
        END;
      END;
      IF MSIRBuilder.IsAbandoned () THEN RETURN FALSE END;
      IF NOT ArrayType.EltsAreBitAddressed (p.taBase) THEN RETURN FALSE END;
      base := GetPackedElemBase (p, idxVal, eltPack);
      IF base = NIL THEN
        MSIRBuilder.Abandon ("packed array element: array has no address");
        RETURN FALSE;
      END;
      EVAL Type.CheckInfo (p.taBase, info);
    ELSE
      RETURN FALSE;
    END;
    loc := MSIRBitLoc.T {base := base,  width := eltPack,  type := p.type,
                         idx := idxVal,  containerBits := info.size};
    RETURN TRUE;
  END BitLocElemMSIR;

PROCEDURE ElemOfBitLoc (p: P;  READONLY aLoc: MSIRBitLoc.T;
                        VAR loc: MSIRBitLoc.T): BOOLEAN =
(* The location of an element of the fixed array at aLoc. *)
  VAR
    eltPack := ArrayType.EltPack (p.taBase);
    intT    := MSIR.TI (Target.Integer.size);
    k, aScale, g: INTEGER;  idxVal, aIdx: MSIR.Value;
    blk: MSIR.Block;  info: Type.Info;
  BEGIN
    loc := aLoc;
    loc.containerBits := 0;
    IF loc.idx # NIL AND loc.scale = 0 THEN loc.scale := loc.width END;
    IF StaticSs (p, k) THEN
      INC (loc.bitOff, k * eltPack);
    ELSE
      idxVal := IndexMSIR (p);
      IF idxVal = NIL THEN
        MSIRBuilder.Abandon ("element of an array at a bit location: no index");
        RETURN FALSE;
      END;
      blk := MSIRBuilder.CurrentBlock ();
      IF loc.idx = NIL THEN
        loc.idx := idxVal;
        IF loc.bitOff MOD Target.Byte = 0 THEN
          (* the array is at a byte: located by the index alone *)
          IF loc.bitOff # 0 THEN
            loc.base := MSIR.BuildPtrAdd (blk, "", loc.base,
                                          loc.bitOff DIV Target.Byte);
            loc.bitOff := 0;
          END;
          loc.scale := 0;
          EVAL Type.CheckInfo (p.taBase, info);
          loc.containerBits := info.size;
        ELSE
          loc.scale := eltPack;
        END;
      ELSE
        (* both run-time parts in one, in units of their common divisor *)
        aScale := loc.scale;
        g := GCD (aScale, eltPack);
        aIdx := loc.idx;
        IF MSIR.BitWidth (MSIR.ValueType (aIdx)) < Target.Integer.size THEN
          aIdx := MSIR.BuildZExt (blk, "", aIdx, intT);
        END;
        IF aScale # g THEN
          aIdx := MSIR.BuildIMul (blk, "", aIdx,
                                  MSIR.ConstInt (intT, aScale DIV g));
        END;
        IF eltPack # g THEN
          idxVal := MSIR.BuildIMul (blk, "", idxVal,
                                    MSIR.ConstInt (intT, eltPack DIV g));
        END;
        loc.idx   := MSIR.BuildIAdd (blk, "", aIdx, idxVal);
        loc.scale := g;
      END;
    END;
    loc.width := eltPack;
    loc.type  := p.type;
    RETURN TRUE;
  END ElemOfBitLoc;

PROCEDURE GCD (a, b: INTEGER): INTEGER =
  VAR t: INTEGER;
  BEGIN
    WHILE b # 0 DO t := a MOD b;  a := b;  b := t END;
    RETURN a;
  END GCD;

PROCEDURE IndexMSIR (p: P): MSIR.Value =
(* The element's index from the array's first, as an integer of the
   target's INTEGER size; NIL if it does not compile. *)
  VAR idxVal := Expr.CompileMSIR (p.biased_b);  bits: INTEGER;
  BEGIN
    IF idxVal = NIL THEN RETURN NIL END;
    bits := MSIR.BitWidth (MSIR.ValueType (idxVal));
    IF bits > 0 AND bits < Target.Integer.size THEN
      idxVal := MSIR.BuildZExt (MSIRBuilder.CurrentBlock (), "", idxVal,
                                MSIR.TI (Target.Integer.size));
    END;
    RETURN idxVal;
  END IndexMSIR;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR addr    : MSIR.Value;
      ty      : MSIR.T;
      blk     : MSIR.Block;
      addrType: MSIR.T;
      addrEltT: MSIR.T;
      addrBits: INTEGER;
      tyBits  : INTEGER;
      loaded  : MSIR.Value;
      lo, hi  : Target.Int;
      stripped: Type.T;
      hasBnds : BOOLEAN;
      doSExt  : BOOLEAN;
  BEGIN
    (* Packed-element fixed array: ByteArrayFallback [N x i1] sentinel. *)
    (* Packed fixed array, or the final dimension of a packed OPEN array
       (flat bit-packed data, p277, p269 EI4): no element address. *)
    VAR loc: MSIRBitLoc.T;
    BEGIN
      IF BitLocElemMSIR (p, loc) THEN RETURN MSIRBuilder.ExtractBitLoc (loc) END;
      IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
    END;
    addr := Expr.LValueMSIR (p);
    IF addr = NIL THEN RETURN NIL END;
    addrType := MSIR.ValueType (addr);
    (* ZType (machine width) so an ordinal element read is uniform width; the
       load below reads storage width (addrEltT) and widens to ty. *)
    ty := MSIRType.ComputeType (p.type);
    IF ty = NIL THEN
      MSIRBuilder.Abandon ("unsupported subscript element type");
      RETURN NIL;
    END;
    (* A traced reference element: as the front end decides (D30), from the
       array's storage, as Prep does for the C payload. *)
    IF MSIR.Kind (ty) = MSIR.TypeKind.GcRef THEN
      RETURN MSIRBuilder.LoadTracedRef (addr, ty,
               Expr.LoadNeedsBarrier (ElementStorage (p), p.type));
    END;
    (* A record or array element holding traced references, from storage
       outside the frame: the block read barrier on its copy (#1388). *)
    IF Type.IsStructured (p.type) THEN
      RETURN MSIRBuilder.LoadBlock (addr, ty, p.type,
                                    Expr.CopyNeedsBarrier (p));
    END;
    blk := MSIRBuilder.CurrentBlock ();
    (* When the array's actual element storage width differs from the natural
       expression type, load at the storage width and cast:
       - narrow storage → wide type: ZExt (unsigned) or SExt (signed).
         E.g. [0..255] stored as i8, natural type i64 → ZExt.
       - wide storage → narrow type: Trunc.
         E.g. BOOLEAN stored as i8, natural type i1 → Trunc. *)
    addrEltT := MSIR.EltType (addrType);
    addrBits := MSIR.BitWidth (addrEltT);
    tyBits   := MSIR.BitWidth (ty);
    IF addrBits > 0 AND tyBits > 0 AND addrBits # tyBits THEN
      loaded := MSIR.BuildLoad (blk, "", addrEltT, addr);
      IF addrBits < tyBits THEN
        stripped := Type.StripPacked (p.type);
        hasBnds  := Type.GetBounds (stripped, lo, hi);
        doSExt   := hasBnds AND TInt.LT (lo, TInt.Zero);
        IF doSExt
          THEN RETURN MSIR.BuildSExt (blk, "", loaded, ty);
          ELSE RETURN MSIR.BuildZExt (blk, "", loaded, ty);
        END;
      ELSE
        RETURN MSIR.BuildINarrow (blk, "", loaded, ty);
      END;
    END;
    RETURN MSIR.BuildLoad (blk, "", ty, addr);
  END CompileMSIR;

PROCEDURE CaptureLV (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    (* Assigning a[i] modifies the array variable a — propagate the lvalue
       context.  The subscript b is always a read. *)
    Expr.CaptureLV (p.a, ca);
    Expr.Capture   (p.b, ca);
  END CaptureLV;

BEGIN
END SubscriptExpr.
