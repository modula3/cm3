(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Expr.m3                                               *)
(* Last Modified On Tue Jun 20 15:44:34 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 13:07:24 PDT 1995 By ericv      *)
(*      Modified On Fri Dec 21 01:21:51 1990 By muller         *)

MODULE Expr EXPORTS Expr, ExprRep;

IMPORT M3, M3ID, M3Buf, Type, Scanner, ExprParse;
IMPORT Target, TInt, ErrType, Error;
IMPORT NamedExpr, ConsExpr, OpenArrayType, ArrayType, Value;
IMPORT Bool, Int;
IMPORT SetExpr, RecordExpr, ArrayExpr;
IMPORT Constant, RTTypeSRC, Host, Module;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType, TFloat, CaptureAnalysis;

(********************************************************************)

(* EXPORTED: *)
PROCEDURE Parse (): T =
  BEGIN
    RETURN ExprParse.E0 (FALSE);
  END Parse;

PROCEDURE Init (t: T) =
  BEGIN
    t.origin               := Scanner.offset;
    t.type                 := NIL;
    t.align                := Target.UnknownAlign (* => uncached. *);
    t.checked              := FALSE;
    t.doDirectAssign       := FALSE;
    t.isNamedConst         := FALSE;
  END Init;

(********************************************************************)

(* EXPORTED: *)
PROCEDURE TypeOf (t: T): Type.T =

(* This is a confused mess.  Some expression kinds eagerly compute the type
   in 'New'.  Some give it a tentative non-nil value in 'New', but change it
   in 'Check', sometimes only to ErrType.T, sometimes to the real type.
   'TypeOf' will return the tentative value if called prior to 'Check'.
   All such would ASSERT FALSE, if their 'typeOf' method were called, which
   fortunately, can't happen.  For the others, 'TypeOf' computes and caches
   the type on-demand, using the expression's 'typeOf' method.
*)
  BEGIN
    IF (t = NIL) THEN RETURN ErrType.T END;
    IF (t.type = NIL) THEN t.type := t.typeOf () END;
    RETURN t.type;
  END TypeOf;

(* EXPORTED: *)
PROCEDURE SemTypeOf (t: T): Type.T =
  BEGIN
    RETURN TypeOf (t);
  END SemTypeOf;

(* EXPORTED: *)
PROCEDURE RepTypeOf (t: T): Type.T =
(* Works the same way as TypeOf. *)
  VAR stripped: T;
  BEGIN
    stripped := StripNamedCons (t);
    IF stripped = NIL THEN stripped := t END;
    IF stripped.repType = NIL THEN
      (* Pre-set a cycle breaker before dispatching: an illegal recursive
         declaration (CONST N = N + 1, e019) re-enters RepTypeOf on the SAME
         expression — StripNamedCons resolves the name straight to its
         defining expression, bypassing Value.RepTypeOf's inTypeOf guard —
         and recursed to a stack overflow.  A legal expression can never
         contain itself, so only the illegal cycle sees the sentinel. *)
      stripped.repType := ErrType.T;
      stripped.repType := stripped.repTypeOf ();
    END;
    RETURN stripped.repType;
  END RepTypeOf;

(* EXPORTED: *)
PROCEDURE StaticLength (t: T): lengthTyp =
  BEGIN
    IF (t = NIL) THEN RETURN lengthInvalid END;
    RETURN t.staticLength ();
  END StaticLength;

(* EXPORTED: (ExprRep)*)
PROCEDURE StaticLengthDefault (t: T): lengthTyp =
  VAR exprType: Type.T := RepTypeOf (t);
  BEGIN
    IF exprType = NIL THEN
      RETURN lengthInvalid
    ELSIF OpenArrayType.Is (exprType) THEN
      RETURN lengthNonStatic
    ELSIF NOT ArrayType.Is (exprType) THEN
      RETURN lengthNonArray
    ELSE RETURN lengthInvalid
    END
  END StaticLengthDefault;

(* EXPORTED: (ExprRep)*)
PROCEDURE UsesAssignProtocolDefault (<*UNUSED*>t: T): BOOLEAN =
  BEGIN
    RETURN FALSE
  END UsesAssignProtocolDefault;

(* EXPORTED: (ExprRep)*)
PROCEDURE DefaultUseCanSucceed (<*UNUSED*>e: M3.Expr): BOOLEAN =
  BEGIN
    RETURN TRUE;
  END DefaultUseCanSucceed;

(* EXPORTED: (ExprRep)*)
PROCEDURE DefaultCheckUseFailure (<*UNUSED*>e: M3.Expr): BOOLEAN =
  BEGIN
    RETURN TRUE;
  END DefaultCheckUseFailure;

(* EXPORTED: (ExprRep)*)
PROCEDURE NoBitLoc (<*UNUSED*> e: M3.Expr;
                        <*UNUSED*> VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    RETURN FALSE;
  END NoBitLoc;

(* EXPORTED: *)
PROCEDURE TypeCheck (t: T;  VAR cs: CheckState) =
  VAR save: INTEGER;
  BEGIN
    IF (t = NIL) THEN RETURN END;
    IF (t.checked) THEN RETURN END;
    save := Scanner.offset;
    Scanner.offset := t.origin;
    t.check (cs);
    Scanner.offset := save;
    t.checked := TRUE;
  END TypeCheck;

(********************************************************************)

(* EXPORTED: *)
PROCEDURE ConstValue (t: T): T =
  VAR new: T;  cs: CheckState;
  BEGIN
    IF (t = NIL) THEN RETURN NIL END;
    (*** NOT necessarily: <* ASSERT t.checked *> ***)
    new := t.evaluate ();
    IF (new # t) THEN
      cs := M3.OuterCheckState; (* OK since constants don't raise exceptions *)
      TypeCheck (new, cs);
    END;
    RETURN new;
  END ConstValue;

(* EXPORTED: *)
PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int) =
  BEGIN
    IF (t = NIL) THEN min := TInt.Zero; max := TInt.MOne; RETURN END;
    <* ASSERT t.checked *>
    t.getBounds (min, max);
  END GetBounds;

(* EXPORTED: *)
PROCEDURE IsDesignator (t: T): BOOLEAN =
  BEGIN
    IF (t = NIL) THEN RETURN TRUE END;
    <* ASSERT t.checked *>
    RETURN t.isDesignator ();
  END IsDesignator;

(* EXPORTED: *)
PROCEDURE LoadNeedsBarrier (container: T;  loaded: Type.T): BOOLEAN =
  BEGIN
    IF NOT TracedRefLoad (loaded) THEN RETURN FALSE END;
    IF container = NIL THEN RETURN TRUE END;
    <* ASSERT container.checked *>
    RETURN NOT (container.inFrame () OR ConstValue (container) # NIL);
  END LoadNeedsBarrier;

PROCEDURE TracedRefLoad (loaded: Type.T): BOOLEAN =
  (* The half of LoadNeedsBarrier that does not depend on the storage: is
     the loaded value a traced reference, under incremental collection? *)
  VAR info: Type.Info;
  BEGIN
    IF NOT Host.doIncGC THEN RETURN FALSE END;
    EVAL Type.CheckInfo (loaded, info);
    IF NOT info.isTraced THEN RETURN FALSE END;
    CASE info.class OF
    | Type.Class.Object, Type.Class.Opaque, Type.Class.Ref => RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END TracedRefLoad;

(* Is 'src' a designator of global, heap or indirect storage, which another
   thread may write? *)
PROCEDURE IsShared (src: T): BOOLEAN =
  BEGIN
    IF src = NIL THEN RETURN FALSE END;
    <* ASSERT src.checked *>
    RETURN src.isDesignator ()
           AND NOT (src.inFrame () OR ConstValue (src) # NIL);
  END IsShared;

(* EXPORTED: *)
PROCEDURE CopyNeedsBarrier (src: T): BOOLEAN =
  VAR info: Type.Info;  t: Type.T;
  BEGIN
    IF NOT Host.doIncGC THEN RETURN FALSE END;
    IF src = NIL THEN RETURN FALSE END;
    <* ASSERT src.checked *>
    t := TypeOf (src);
    IF NOT Type.IsStructured (t) THEN RETURN FALSE END;
    EVAL Type.CheckInfo (t, info);
    IF NOT info.isTraced THEN RETURN FALSE END;
    RETURN IsShared (src);
  END CopyNeedsBarrier;

(* EXPORTED: *)
PROCEDURE IsWritable (t: T;  lhs: BOOLEAN): BOOLEAN =
  BEGIN
    IF (t = NIL) THEN RETURN TRUE END;
    <* ASSERT t.checked *>
    RETURN t.isWritable (lhs)
  END IsWritable;

(* EXPORTED: *)
PROCEDURE IsZeroes (t: T): BOOLEAN =
(* PRE: t is checked. *)
  BEGIN
    IF (t = NIL) THEN RETURN TRUE END;
    <* ASSERT t.checked *>
    RETURN t.isZeroes ()
  END IsZeroes;

(********************************************************************)

(* EXPORTED: *)
PROCEDURE NeedsAddress (t: T) =
  BEGIN
    IF (t = NIL) THEN RETURN END;
    <*ASSERT t.checked *>
    t.need_addr ();
  END NeedsAddress;

(********************************************************************)

(* EXPORTED: *)
PROCEDURE IsAnonConstructor (t: T): BOOLEAN =
(* t is a non-named array, record, or set constructor. *)
  VAR locExpr: T;
  BEGIN
    (* Let's avoid creating yet another dispatching method with 83
       potential override sites to be checked by some poor maintainer. *)
    locExpr := t;
    IF locExpr = NIL THEN RETURN FALSE END;
    IF NamedExpr.Is (locExpr) THEN RETURN FALSE END;
    IF ConsExpr.Is (locExpr) THEN RETURN TRUE END;
    IF ArrayExpr.Is (locExpr) THEN RETURN TRUE; END;
    IF RecordExpr.Is (locExpr) THEN RETURN TRUE; END;
    IF SetExpr.Is (locExpr) THEN RETURN TRUE; END;
    RETURN FALSE;
  END IsAnonConstructor;

PROCEDURE IdToNonNilText (Id: M3ID.T): TEXT =
  VAR Result: TEXT;
  BEGIN
    Result := M3ID.ToText (Id);
    IF Result = NIL THEN Result := "NIL" END;
    RETURN Result;
  END IdToNonNilText;

(* EXPORTED: *)
PROCEDURE NameAnonConstr
  (VAR (*IN OUT*) Constr: T; unitId, constId: M3ID.T; VAR cs: Value.CheckState) =
(* If Constr is an anonymous constructor expression, change it to a named
   expression, already resolved to a constant value.  This so it can be
   referenced from a different compilation unit.  Give it a concocted,
   non-Modula3 name, for IR information only. *)

(* To use the value of an anonymous constructor from a different unit,
   we need a constant ahead of the constructor expression to
   provide mechanism for that, and a NamedExpr.T ahead of the
   constant to turn it back into an expression.  This will look
   like a named constant with a non-Modula3 name. *)

  VAR name: TEXT;
  VAR namedConst: Value.T;
  VAR newExpr: T;
  BEGIN
    IF ArrayExpr.IsAnon (Constr)
    THEN
      <* ASSERT Constr.checked *>
      name
        := "%Anon%" & IdToNonNilText (unitId) & "%" & IdToNonNilText (constId);
      (* in the unit's own scope, whichever is current *)
      namedConst := Constant.Declare (name, Constr, FALSE,
                                      Module.ExportScope (Module.Current ()));
      newExpr := NamedExpr.FromValue (namedConst);
      TypeCheck (newExpr, cs);
      Constr := newExpr;
    END;
  END NameAnonConstr;


(******************************************** Alignments ************)

(* EXPORTED: *)
PROCEDURE Alignment (t: T): Type.BitAlignT = 
(* A bit alignment that t is guaranteed to have.  Hopefully maximum, or
   nearly so.  Always a true alignment, possibly as small as 1 bit. 
   Expression alignments are more precise than type alignments in that they
   can take into account properties of an expression that the expression's
   type does not necessarily have in general.  Particularly, if a value is
   a field or element, they can depend on its containing record, object,
   or array.  For an open array expression, this is the alignment of the
   elements, not the dope.
   Compare to Type.T.info.alignment. 
*)

  BEGIN
    IF t = NIL THEN RETURN Target.Word8.align; END;
    IF t.align = Target.UnknownAlign THEN
      (* Uninitialized. Compute and cache it. *)
      t.align := t.exprAlign()
    END; 
    RETURN t.align;     
  END Alignment;

(* EXPORTED: *)
PROCEDURE IsAligned (t: T): BOOLEAN =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (TypeOf (t), info);
    RETURN info.size <= Target.Byte
        OR Alignment (t) MOD MIN (info.size, Target.Word.size) = 0;
  END IsAligned;

(* EXPORTED: *)
PROCEDURE IsMisaligned (t: T): BOOLEAN =
  VAR info: Type.Info;
  BEGIN
    IF NOT IsDesignator (t) THEN RETURN FALSE END;
    EVAL Type.CheckInfo (Type.StripPacked (TypeOf (t)), info);
    RETURN info.class # Type.Class.OpenArray AND Alignment (t) < info.alignment;
  END IsMisaligned;

(* EXPORTED: *)
PROCEDURE GCD (a, b: INTEGER): INTEGER =
  VAR c: INTEGER;
  BEGIN
    a := ABS (a);
    b := ABS (b);
    IF (b = 0) THEN RETURN a END;
    LOOP
      c := a MOD b;
      IF (c = 0) THEN RETURN b END;
      a := b; b := c;
    END;
  END GCD;

(* Multi-use overrides for exprAlign, declared in ExprRep:  *)

PROCEDURE ExprAlignDefault (e: T): Type.BitAlignT =
  (* Strips packed. *) 
  VAR type: Type.T;
  VAR info: Type.Info; 
  BEGIN
    type := Type.StripPacked (e.type);
    (* ^Assume we are not in a packing environment. *) 
    IF type # NIL THEN 
      EVAL Type.CheckInfo (type, info);
      RETURN info.alignment;
    END; 
    RETURN Target.Word8.align; 
  END ExprAlignDefault;

PROCEDURE ExprAddrAlign (<*UNUSED*> e: T): Type.BitAlignT =
  BEGIN
    RETURN Target.Address.align; 
  END ExprAddrAlign; 

PROCEDURE ExprBoolAlign (<*UNUSED*> e: T): Type.BitAlignT =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (Bool.T, info);
    RETURN info.alignment; 
  END ExprBoolAlign; 

PROCEDURE ExprIntAlign (<*UNUSED*> e: T): Type.BitAlignT =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (Int.T, info);
    RETURN info.alignment; 
  END ExprIntAlign; 

PROCEDURE ExprAlignArg0 (e: Ta): Type.BitAlignT =
  BEGIN
    RETURN Alignment(e.a); 
  END ExprAlignArg0; 

(********************************************************************)

(* EXPORTED: *)
PROCEDURE NoteWrite (t: T) =
  BEGIN
    IF (t = NIL) THEN RETURN END;
    t.note_write ();
  END NoteWrite;

(* EXPORTED: *)
PROCEDURE IsEqual (a, b: T;  x: M3.EqAssumption): BOOLEAN =
  BEGIN
    IF (a = b) THEN RETURN TRUE END;
    IF (a = NIL) OR (b = NIL) THEN RETURN FALSE END;
    RETURN a.isEqual (b, x);
  END IsEqual;

(* EXPORTED: *)
PROCEDURE GenFPLiteral (t: T;  mbuf: M3Buf.T) =
  VAR u := ConstValue (t);
  BEGIN
    IF (u = NIL) THEN
      Error.Msg ("INTERNAL ERROR: fingerprint of a non-constant expression");
    END;
    <* ASSERT u.checked *>
    u.genFPLiteral (mbuf);
  END GenFPLiteral;

(* EXPORTED: *)
PROCEDURE BadOperands (op: TEXT;  a, b: M3.Type := NIL): M3.Type =
  BEGIN
    IF (a # ErrType.T) AND (b # ErrType.T) THEN
      Error.Msg ("illegal operand(s) for " & op);
    END;
    RETURN ErrType.T;
  END BadOperands;


(******************** default methods ************************************)

PROCEDURE NoType (<*UNUSED*> t: T): Type.T =
  BEGIN
    Error.Msg ("Internal compiler error Expr.NoType");
    <* ASSERT FALSE *>
    RETURN NIL; <*NOWARN*>
  END NoType;

PROCEDURE NoCheck (<*UNUSED*> t: T;  <*UNUSED*> VAR cs: CheckState) =
  BEGIN
  END NoCheck;

PROCEDURE NoValue (<*UNUSED*> t: T): T =
  BEGIN
    RETURN NIL;
  END NoValue;

PROCEDURE NoFPLiteral (<*UNUSED*> t: T;  <*UNUSED*>mbuf: M3Buf.T) =
  BEGIN
    <*ASSERT FALSE*>
  END NoFPLiteral;

PROCEDURE Self (t: T): T =
  BEGIN
    RETURN t;
  END Self;

PROCEDURE NoBounds (t: T;  VAR min, max: Target.Int) =
  BEGIN
    EVAL Type.GetBounds (t.type, min, max);
  END NoBounds;

PROCEDURE IsNever (<*UNUSED*> t: T;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN FALSE;
  END IsNever;

PROCEDURE NotInFrame (<*UNUSED*> t: T): BOOLEAN =
  BEGIN
    RETURN FALSE;
  END NotInFrame;

PROCEDURE IsAlways (<*UNUSED*> t: T;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    RETURN TRUE;
  END IsAlways;

PROCEDURE NeverEq (<*UNUSED*> a, b: T;
                   <*UNUSED*> x: M3.EqAssumption): BOOLEAN =
  BEGIN
    RETURN FALSE;
  END NeverEq;

PROCEDURE NotAddressable (<*UNUSED*> t: T) =
  BEGIN
    <*ASSERT FALSE*>
  END NotAddressable;

PROCEDURE NotWritable (<*UNUSED*> t: T) =
  BEGIN
    (* skip *)
  END NotWritable;

PROCEDURE NoCompile (<*UNUSED*> e: T): MSIR.Value =
  BEGIN
    MSIRBuilder.Abandon ("unsupported expression");
    RETURN NIL;
  END NoCompile;

PROCEDURE NoLiteral (<*UNUSED*> e: T;  <*UNUSED*> ft: MSIR.T): MSIR.Value =
  (* Default: this expr kind has no pure static-constant MSIR form. *)
  BEGIN
    RETURN NIL;
  END NoLiteral;

PROCEDURE GenLiteral (t: T;  ft: MSIR.T): MSIR.Value =
  BEGIN
    IF (t # NIL) THEN Type.Compile (t.type) END;
    RETURN t.genLiteral (ft);
  END GenLiteral;

PROCEDURE ConstLiteral (t: T;  ft: MSIR.T): MSIR.Value =
  VAR folded := ConstValue (t);
  BEGIN
    IF folded = NIL THEN RETURN NIL END;
    RETURN folded.genLiteral (ft);
  END ConstLiteral;

PROCEDURE PackConst (t: T;  type: Type.T;  bitOff: INTEGER;
                     image: MSIRBuilder.ConstImage): BOOLEAN =
  VAR c := ConstValue (t);  s: T;
  BEGIN
    IF c = NIL THEN RETURN FALSE END;
    s := StripNamedCons (c);
    IF s = NIL THEN s := c END;
    RETURN s.packConst (type, bitOff, image);
  END PackConst;

PROCEDURE PackScalar (e: T;  t: Type.T;  bitOff: INTEGER;
                      image: MSIRBuilder.ConstImage): BOOLEAN =
(* The default packConst: the image of e's genLiteral. *)
  VAR
    mt := MSIRType.Translate (t);
    info: Type.Info;
    fv: MSIR.Value;
    f: Target.Float;
    buf: ARRAY [0 .. 15] OF TFloat.Byte;
    n: INTEGER;
  BEGIN
    EVAL Type.CheckInfo (t, info);
    fv := ConstLiteral (e, mt);
    IF fv = NIL THEN RETURN FALSE END;
    IF MSIRType.IsPointer (mt) THEN
      (* an address, or NIL: kept apart if the image keeps addresses; else
         only NIL has an image as bits *)
      RETURN MSIRBuilder.PackConstAddr (image, bitOff, info.size, mt, fv)
             OR MSIR.GetValueKind (fv) = MSIR.ValueKind.ConstNil;
    END;
    CASE MSIR.GetValueKind (fv) OF
    | MSIR.ValueKind.ConstInt =>
        IF NOT MSIR.IntValFits (fv) THEN RETURN FALSE END;
        MSIRBuilder.PackConstBits (image, bitOff, info.size, MSIR.GetIntVal (fv));
        RETURN TRUE;
    | MSIR.ValueKind.ConstNil =>
        RETURN TRUE;  (* all zero bits *)
    | MSIR.ValueKind.ConstFloat =>
        MSIR.GetFloatVal (fv, f);
        (* its representation, as an integer of the field's width: buf
           is its bytes, the least significant first *)
        n := TFloat.ToBytes (f, buf);
        FOR k := 0 TO n - 1 DO
          MSIRBuilder.PackConstByte (image, bitOff, info.size, k, buf[k]);
        END;
        RETURN TRUE;
    | MSIR.ValueKind.ConstAggArray, MSIR.ValueKind.ConstStruct =>
        (* a value already laid out as an array of integers (a wide set,
           as bytes or as words) *)
        VAR vt := MSIR.ValueType (fv);  bv: MSIR.Value;  w: INTEGER;
            tv: Target.Int;
        BEGIN
          IF MSIR.Kind (vt) # MSIR.TypeKind.FixedArray THEN RETURN FALSE END;
          w := MSIR.BitWidth (MSIR.FixedArrayElt (vt));
          IF w <= 0 OR w MOD Target.Byte # 0 OR w > 64 THEN RETURN FALSE END;
          FOR j := 0 TO MSIR.GetConstStructFieldCount (fv) - 1 DO
            bv := MSIR.GetConstStructField (fv, j);
            IF MSIR.GetValueKind (bv) # MSIR.ValueKind.ConstInt THEN
              RETURN FALSE;
            END;
            (* byte by byte (a Target.Int is its bytes, low byte first, in
               two's complement): a word of a set need not fit a host
               INTEGER.  Word j is an integer of w bits at bit j * w, or
               of the bits left of the field if fewer. *)
            tv := MSIR.GetTIntVal (bv);
            FOR k := 0 TO w DIV Target.Byte - 1 DO
              MSIRBuilder.PackConstByte (image, bitOff + j * w,
                                         MIN (w, info.size - j * w), k, tv[k]);
            END;
          END;
          RETURN TRUE;
        END;
    ELSE
        RETURN FALSE;  (* an address: a text, a procedure, a global *)
    END;
  END PackScalar;

PROCEDURE NotLValue (<*UNUSED*> e: T;
                     <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
  BEGIN
    RETURN NIL;
  END NotLValue;

PROCEDURE Compile (t: T): MSIR.Value =
  VAR v: MSIR.Value;
  BEGIN
    IF (t = NIL) THEN RETURN NIL END;
    v := t.compile ();
    (* No value means the procedure was abandoned (B17), and its unit goes
       to the C walk.  An expression with a type that yields no value
       without abandoning would otherwise vanish from the code: its
       statement is dropped as if abandoned, but the unit is kept. *)
    IF v = NIL AND TypeOf (t) # NIL
       AND MSIRBuilder.InProc () AND NOT MSIRBuilder.IsAbandoned () THEN
      MSIRBuilder.Abandon ("no MSIR value for a " & RTTypeSRC.TypeName (t));
    END;
    RETURN v;
  END Compile;

PROCEDURE CompileLValue (t: T): MSIR.Value =
  VAR container: MSIR.Value;
  BEGIN
    RETURN HeapLValue (t, container);
  END CompileLValue;

PROCEDURE HeapLValue (t: T;  VAR container: MSIR.Value): MSIR.Value =
  BEGIN
    container := NIL;
    IF (t = NIL) THEN RETURN NIL END;
    Type.Compile (t.type);
    RETURN t.compileLV (container);
  END HeapLValue;

PROCEDURE BitLoc (t: T;  VAR loc: MSIRBitLoc.T): BOOLEAN =
  BEGIN
    IF (t = NIL) THEN RETURN FALSE END;
    RETURN t.bitLoc (loc);
  END BitLoc;

PROCEDURE CheckUseFailure (t: T): BOOLEAN =
  (* Same stripping as UseCanSucceed. *)
  VAR stripped := StripNamedCons (t);
  BEGIN
    IF stripped = NIL THEN RETURN TRUE END;
    RETURN stripped.checkUseFailure ();
  END CheckUseFailure;

PROCEDURE EqCheckA (a: Ta;  e: T;  x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL  => RETURN FALSE;
    | Ta(b) => RETURN (TYPECODE (a) = TYPECODE (e)) AND IsEqual (a.a, b.a, x);
    ELSE       RETURN FALSE;
    END;
  END EqCheckA;

PROCEDURE EqCheckAB (a: Tab;  e: T;  x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL   => RETURN FALSE;
    | Tab(b) => RETURN (TYPECODE (a) = TYPECODE (b)) AND
                       IsEqual (a.a, b.a, x) AND IsEqual (a.b, b.b, x);
    ELSE        RETURN FALSE;
    END;
  END EqCheckAB;

PROCEDURE StripNamedCons (expr: T): T =
(* Look through a NamedExpr and then a ConsExpr, for an Expr.T.  NIL if not. *)

  VAR ident: M3ID.T;
  VAR val: Value.T;
  VAR unnamedExpr, resultExpr: T;
  BEGIN
    IF NamedExpr.Split (expr, ident, val) THEN
      IF Value.ClassOf (val) # Value.Class.Expr THEN RETURN NIL END;
      unnamedExpr := Value.ToExpr (val);
    ELSE unnamedExpr := expr
    END;
    ConsExpr.Seal (unnamedExpr);
    (* DO NOT allow ConsExpr to Check unnamedExpr.  That could make a (should be
       top-level) call to ArrayExpr.Check on a nested array constructor.
       But it's OK if ConsExpr previously checked unnamedExpr. *)
    resultExpr := ConsExpr.Base (unnamedExpr);
    IF resultExpr = NIL THEN resultExpr := unnamedExpr END;
    RETURN resultExpr
  END StripNamedCons;

PROCEDURE UseCanSucceed (t: T): BOOLEAN =
(* FALSE if a use of t is a statically detected runtime error (a
   constructor with an out-of-range element, say); emits nothing.
   CheckUseFailure emits the fault. *)
  VAR strippedExpr: T;
  BEGIN
    strippedExpr := StripNamedCons (t);
    IF strippedExpr = NIL THEN
      strippedExpr := t;
      RETURN TRUE;
(* FIXME ^Remove this RETURN and fix so useCanSucceed works on
          fields, formals, variables.  Currently (2020-4-24), it
          fails because Value.toExpr has no overrides for these. *)
    END;
    <* ASSERT strippedExpr.checked *>
    RETURN strippedExpr.useCanSucceed ();
  END UseCanSucceed;

(*----------------------------------------------- capture analysis scan ---*)

PROCEDURE Capture (t: T;  ca: CaptureAnalysis.T) =
  BEGIN
    IF t # NIL THEN t.capture (ca) END;
  END Capture;

PROCEDURE CaptureLV (t: T;  ca: CaptureAnalysis.T) =
  BEGIN
    IF t # NIL THEN t.captureLV (ca) END;
  END CaptureLV;

PROCEDURE ExprCaptureDefault (<*UNUSED*> e: T;  <*UNUSED*> ca: CaptureAnalysis.T) =
  BEGIN (* leaf expr: nothing to record *) END ExprCaptureDefault;

PROCEDURE ExprCaptureLVDefault (e: T;  ca: CaptureAnalysis.T) =
  BEGIN e.capture (ca) END ExprCaptureLVDefault;

PROCEDURE TaCapture (e: Ta;  ca: CaptureAnalysis.T) =
  BEGIN IF e.a # NIL THEN e.a.capture (ca) END END TaCapture;

PROCEDURE TaCaptureLV (e: Ta;  ca: CaptureAnalysis.T) =
  BEGIN IF e.a # NIL THEN e.a.capture (ca) END END TaCaptureLV;

PROCEDURE TabCapture (e: Tab;  ca: CaptureAnalysis.T) =
  BEGIN
    IF e.a # NIL THEN e.a.capture (ca) END;
    IF e.b # NIL THEN e.b.capture (ca) END;
  END TabCapture;

PROCEDURE TabCaptureLV (e: Tab;  ca: CaptureAnalysis.T) =
  BEGIN
    IF e.a # NIL THEN e.a.capture (ca) END;
    IF e.b # NIL THEN e.b.capture (ca) END;
  END TabCaptureLV;

BEGIN
END Expr.
