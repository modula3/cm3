(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: RecordExpr.m3                                         *)
(* Last modified on Tue Jun 20 15:47:54 PDT 1995 by kalsow     *)
(*      modified on Thu Jun 15 12:45:05 PDT 1995 by ericv      *)
(*      modified on Wed Nov 28 02:47:43 1990 by muller         *)

MODULE RecordExpr;
(* A record constructor. *) 

IMPORT M3, M3ID, CG, Error, Type, RecordType, Module, Target;
IMPORT Value, Field, AssignStmt, M3Buf;
IMPORT Expr, ExprRep, KeywordExpr, RangeExpr, ArrayExpr, CaptureAnalysis;
IMPORT MSIR, MSIRBuilder, MSIRType, Text, ArrayType, TFloat;

TYPE
  Info = RECORD
    field : Value.T;
    type  : Type.T;
    expr  : Expr.T;
    name  : M3ID.T;
    done  : BOOLEAN;
  END;

TYPE
  P = Expr.T OBJECT
        tipe          : Type.T;
(* TODO: Eliminate p.type/p.tipe redundancy. *)
        args          : Expr.List := NIL;
        map           : REF ARRAY OF Info := NIL;
        constExpr     : Expr.T;
        finalVal      : CG.Val := NIL;
        finalValUseCt : INTEGER := 0;
        globalOffset  : INTEGER := FIRST (INTEGER) (* Means uninitialized. *);
        RTErrorMsg    : TEXT := NIL;
        RTErrorCode   := CG.RuntimeError.Unknown;
        evalAttempted : BOOLEAN := FALSE;
        (* TRUE even if Evaluate was called unsuccessfully. *)
        is_const      : BOOLEAN := FALSE;
        (* Meaningless if NOT evalAttempted.  Otherwise, Evaluate was successful. *)
        broken        : BOOLEAN := FALSE;
        prepped       : BOOLEAN := FALSE;
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := Check;
        need_addr    := NeedsAddress;
        prep         := Prep;
        compile      := Compile;
        prepLV       := PrepLV;
        compileLV    := CompileLV;
        prepBR       := ExprRep.NotBoolean;
        compileBR    := ExprRep.NotBoolean;
        evaluate     := Evaluate;
        isEqual      := EqCheck;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := IsZeroes;
        genFPLiteral := GenFPLiteral;
        prepLiteral  := PrepLiteral;
        genLiteral   := GenLiteral;
        genLiteralMSIR := GenLiteralMSIR;
        note_write   := ExprRep.NotWritable;
        usesAssignProtocol := UsesAssignProtocol;
        checkUseFailure := CheckUseFailure;
        checkUseFailureMSIR := CheckUseFailureMSIR;
        capture  := Capture;
        compileMSIR      := CompileMSIR;
        compileLValueMSIR := CompileLValueMSIR;
      END;

(* EXPORTED: *)
PROCEDURE New (type: Type.T;  args: Expr.List): Expr.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    ExprRep.Init (p);
    p.directAssignableType := TRUE;

    p.type           := type;
    p.repType        := Type.StripPacked (type);
    p.tipe           := type;
    p.args       := args;
    p.map            := NIL;
    p.constExpr      := NIL;
    p.finalVal       := NIL;
    p.finalValUseCt  := 0;
    p.evalAttempted  := FALSE;
    p.is_const       := FALSE;
    p.prepped        := FALSE;
    p.checked        := FALSE;
    p.RTErrorCode    := CG.RuntimeError.Unknown;
    p.RTErrorMsg     := NIL;
    RETURN p;
  END New;

PROCEDURE Copy (p: P): Expr.T =
  VAR new: P;
  BEGIN
    new := NEW (P);

    (* Fields inherited from Expr.T: *)
    new.origin := p.origin;
    new.type := p.type;
    new.align := p.align;
    new.checked := p.checked;
    new.directAssignableType := p.directAssignableType;
    new.doDirectAssign := p.doDirectAssign;
    new.isNamedConst := p.isNamedConst;

    (* Fields of P: *)
    new.directAssignableType := p.directAssignableType;
    new.type := p.type;
    new.repType := p.repType;
    new.tipe := p.tipe;
    new.args := p.args;
    new.map := p.map;
    new.constExpr := p.constExpr;
    new.finalVal := p.finalVal;
    new.finalValUseCt := p.finalValUseCt;
    new.evalAttempted := p.evalAttempted;
    new.is_const := p.is_const;
    new.prepped := p.prepped;
    new.checked := p.checked;
    new.RTErrorCode := p.RTErrorCode;
    new.RTErrorMsg := p.RTErrorMsg;
    new.broken := p.broken;
    new.globalOffset := p.globalOffset;
    RETURN p;
  END Copy;

(* EXPORTED: *)
PROCEDURE Is (e: Expr.T): BOOLEAN =
(* Purely syntactic. Will not look through a ConsExpr. *)
  BEGIN
    RETURN (TYPECODE (e) = TYPECODE (P));
  END Is;

(* EXPORTED: *)
PROCEDURE Qualify (e: Expr.T;  id: M3ID.T;  VAR result: Expr.T): BOOLEAN =
  VAR
    p         : P;
    val       : Value.T;
    fieldInfo : Field.Info;
    argExpr   : Expr.T;
    argId     : M3ID.T;
    splitExpr : Expr.T;
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(x) => p := x;
    ELSE      RETURN FALSE;
    END;
    IF NOT RecordType.LookUp (p.tipe, id, val) THEN RETURN FALSE END;
    Field.Split (val, fieldInfo);
    FOR i := 0 TO LAST (p.args^) DO
      argExpr := p.args[i]; (* Don't use a folded value of field. *)
      IF (KeywordExpr.Split (argExpr, argId, splitExpr)) THEN
        IF (argId = id) THEN result := splitExpr; RETURN TRUE END;
      ELSIF (i = fieldInfo.index) THEN
        result := argExpr;
        RETURN TRUE;
      END;
    END;
    IF fieldInfo.dfault # NIL THEN
      result := Expr.ConstValue (fieldInfo.dfault);
      RETURN result # NIL;
    END;
    RETURN FALSE;
  END Qualify;

PROCEDURE MergeRTError (p: P; Code: CG.RuntimeError; Msg: TEXT) =
  BEGIN
    IF p.RTErrorMsg = NIL THEN
      p.RTErrorCode := Code;
      p.RTErrorMsg := Msg;
    END;
  END MergeRTError;

(* Externally dispatched-to: *)
PROCEDURE Check (p: P;  VAR cs: Expr.CheckState) =
  VAR
    fieldCt   : INTEGER;
    fieldNo   : INTEGER;
    splitExpr, e : Expr.T;
    dfault    : Expr.T;
    fieldList : Value.T;
    v         : Value.T;
    Id        : M3ID.T;
    fieldInfo : Field.Info;
    posOK     : BOOLEAN;
    RTErrorCode: CG.RuntimeError;
    RTErrorMsg: TEXT;
  BEGIN
    p.tipe := Type.Check (p.tipe);
    FOR i := 0 TO LAST (p.args^) DO Expr.TypeCheck (p.args[i], cs) END;
    p.type := p.tipe;
    IF NOT RecordType.Split (p.tipe, fieldList) THEN
(* CHECK: Can't we ASSERT FALSE here? *)
      Error.Msg ("Record constructor must specify a record type (2.6.8)");
      p.broken := TRUE;
      p.checked := TRUE;
      RETURN;
    END;

    (* Count the fields of the record type. *)
    v := fieldList;
    fieldCt := 0;
    WHILE (v # NIL) DO INC (fieldCt);  v := v.next END;

    (* build vectors to map field numbers (of the record type) to Info nodes.*)
    p.map := NEW (REF ARRAY OF Info, fieldCt);
    v := fieldList;
    fieldNo := 0;
    WHILE (v # NIL) DO
      Field.Split (v, fieldInfo);
      WITH z = p.map^[fieldNo] DO
        z.field := v;
        z.name  := fieldInfo.name;
        z.type  := fieldInfo.type;
        z.expr  := fieldInfo.dfault;
        z.done  := FALSE;
      END;
      v := v.next;
      INC (fieldNo);
    END;
    posOK := TRUE;
    EVAL Evaluate (p); (* Fold arguments, if p is constant. *)

    FOR i := 0 TO LAST (p.args^) DO
      e := p.args[i];
      IF RangeExpr.Split (e, splitExpr, dfault) THEN
        Error.Msg
          ("Range expressions not allowed in record constructors (2.6.8).");
        p.broken := TRUE;
      END;

      IF KeywordExpr.Split (e, Id, splitExpr) THEN
        posOK := FALSE;
        fieldNo := 0;
        e := splitExpr;
        LOOP
          IF (fieldNo >= fieldCt) THEN
            Error.ID (Id, "Unknown field name in record constructor (2.6.8).");
            fieldNo := i;
            p.broken := TRUE;
            EXIT;
          END;
          IF (p.map^[fieldNo].name = Id) THEN EXIT END;
          INC (fieldNo);
        END;
      ELSE (* positional parameter *)
        IF (NOT posOK) THEN
          Error.Msg ("Positional values must precede keyword values (2.6.8).");
        END;
        IF (i >= fieldCt) THEN
            Error.Msg ("Too many values in record constructor (2.6.8).");
            fieldNo := fieldCt - 1;
            p.broken := TRUE;
          ELSE  fieldNo := i;
        END;
      END;

      IF (0 <= fieldNo) AND (fieldNo < fieldCt) THEN
        WITH z = p.map^[fieldNo] DO
          IF (z.done) THEN
            Error.ID
              (z.name, "Record constructor field previously specified (2.6.8).");
          END;
          z.done := TRUE;
          IF NOT Type.IsAssignable (z.type, Expr.TypeOf (e)) THEN
            Error.ID
              (z.name,
               "Expression is not assignable to record constructor field  (2.6.8).");
          ELSE
            ArrayExpr.NoteUseTargetVar (e);

            AssignStmt.CheckStaticRTErrExec
              (z.type, e, cs,
               (*VAR*)Code := RTErrorCode, (*VAR*)Msg := RTErrorMsg
              );
            MergeRTError (p, RTErrorCode, RTErrorMsg);
            z.expr := e;
          END;
        END;
      ELSE
        (* some other error, so don't even try *)
      END;
    END (*FOR args*);

    FOR fieldNo := 0 TO fieldCt - 1 DO
      WITH z = p.map^[fieldNo] DO
        IF (NOT z.done) AND (z.expr = NIL) THEN
          Error.ID
            (z.name, "No value specified for record constructor field (2.6.8).");
        END;
      END;
    END;
    p.checked := TRUE;
  END Check;

(* Externally dispatched-to: *)
PROCEDURE EqCheck (a: P;  e: Expr.T;  x: M3.EqAssumption): BOOLEAN =
(* TODO: This requires exact keyword/isPositional/positionalOrder/default match
         to return TRUE.  This is probably too picky. *)
  VAR b: P;
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(p) => b := p;
    ELSE      RETURN FALSE;
    END;
    IF (NOT Type.IsEqual (a.tipe, b.tipe, x))
      OR ((a.args = NIL) # (b.args = NIL))
      OR ((a.args # NIL) AND (NUMBER (a.args^) # NUMBER (b.args^)))
    THEN
      RETURN FALSE;
    END;
    FOR i := 0 TO LAST (a.args^) DO
      IF NOT Expr.IsEqual (a.args[i], b.args[i], x)
      THEN RETURN FALSE
      END;
    END;
    RETURN TRUE;
  END EqCheck;

(* Externally dispatched-to: *)
PROCEDURE NeedsAddress (<*UNUSED*> p: P) =
  BEGIN
    (* yep, we already know all records get memory addresses *)
  END NeedsAddress;

(* Externally dispatched-to: *)
PROCEDURE UsesAssignProtocol (p: P): BOOLEAN =
(* PRE: p has been checked but not Prepped. *)
  BEGIN
    <*ASSERT p.checked*>
    EVAL Evaluate (p);
    IF p.is_const THEN RETURN FALSE END;
    RETURN p.doDirectAssign
  END UsesAssignProtocol;

(* EXPORTED: *)
(* Externally dispatched-to: *)
PROCEDURE Prep (p: P) =
  BEGIN
    PrepLV (p, traced := FALSE);
  END Prep;

(* Externally dispatched-to: *)
PROCEDURE PrepLV (p: P;  traced: BOOLEAN) =
  BEGIN
    IF NOT UsesAssignProtocol (p)
    THEN InnerPrepLV (p, traced, usesAssignProtocol := FALSE)
 (* ELSE postpone InnerPrepLV until Compile, when LHS will have been pushed. *)
    END;
  END PrepLV;

PROCEDURE InnerPrepLV (p: P;  traced: BOOLEAN; usesAssignProtocol: BOOLEAN) =
  (* PRE: IF usesAssignProtocol (p), LHS address is compiled and on top of the
          CG stack, for us to use. *)
  VAR
    info: Type.Info;
    field: Field.Info;
    resultVar: CG.Var;
  BEGIN
    INC (p.finalValUseCt);
    IF (p.finalVal # NIL) AND (p.finalValUseCt > 1)
    THEN (* We already did this before. *)
      <* ASSERT NOT usesAssignProtocol *>
      p.prepped := TRUE;
      RETURN
    END;
    EVAL Type.CheckInfo (p.type, info);

    IF p.is_const THEN
      p.prepped := TRUE;
      RETURN
    END;
    IF usesAssignProtocol THEN (* lhs addr is on tos. *)
      <* ASSERT NOT traced *>             (* CHECKME? *)
      p.finalVal := CG.Pop ();
    ELSE
      resultVar := CG.Declare_temp (info.size, info.alignment,
                             CG.Type.Struct, in_memory := TRUE);
    END;

    FOR i := 0 TO LAST (p.map^) DO
      WITH z = p.map^[i] DO
        Field.Split (z.field, field);
        AssignStmt.PrepForEmit (field.type, z.expr, initializing := TRUE);
        IF usesAssignProtocol THEN
          CG.Push (p.finalVal);
          IF (field.offset # 0) THEN  CG.Add_offset (field.offset);  END;
        ELSE
          CG.Load_addr_of (resultVar, field.offset, info.alignment);
        END;
        AssignStmt.DoEmit (field.type, z.expr, initializing := TRUE);
      END;
    END;

    IF usesAssignProtocol THEN
      (* result is already in p.finalVal *)
    ELSE
      CG.Load_addr_of_temp (resultVar, 0, info.alignment);
      p.finalVal := CG.Pop ();
    END;
    p.prepped := TRUE;
  END InnerPrepLV;

(* Externally dispatched-to: *)
PROCEDURE Compile (p: P; StaticOnly: BOOLEAN) =
  BEGIN
    CompileLV (p, traced := FALSE, StaticOnly := StaticOnly);
  END Compile;

(* Externally dispatched-to: *)
PROCEDURE CompileLV (p: P; traced: BOOLEAN; StaticOnly: BOOLEAN) =
  VAR info: Type.Info;
  BEGIN
    <* ASSERT NOT StaticOnly *>
(* NOTE^ If ever duplicate static records are removed as for arrays, this
    will need to change. *)
    IF UsesAssignProtocol (p)
    THEN (* InnerPrep was postponed until now. *)
      InnerPrepLV (p, traced, usesAssignProtocol := TRUE)
    END;
    IF (p.is_const) THEN
      EVAL Type.CheckInfo (p.type, info);
      p.globalOffset
        := Module.Allocate
             (info.size, info.alignment, TRUE, "*recordConstructor*");
      PrepLiteral (p, p.tipe, TRUE);
      GenLiteral (p, p.globalOffset, p.tipe, TRUE);
      CG.Load_addr_of
        (Module.GlobalData (TRUE), p.globalOffset, info.alignment);
    ELSE
      CG.Push (p.finalVal);
      DEC (p.finalValUseCt);
      IF (p.finalValUseCt <= 0) THEN
        CG.Free (p.finalVal);
        p.finalVal := NIL;
      END;
    END;
  END CompileLV;

(* Externally dispatched-to: *)
PROCEDURE Evaluate (p: P): Expr.T =
(* Return a constant expr if p is constant, otherwise NIL. *)

  VAR new: P;
  VAR constArgs: Expr.List := NIL;
  VAR anArgFolded: BOOLEAN;
  BEGIN
    IF p.evalAttempted
    THEN RETURN p.constExpr;
    ELSE
      p.evalAttempted   := TRUE;
      constArgs := NEW(Expr.List, NUMBER(p.args^));
      p.is_const := TRUE;
      anArgFolded := FALSE;
      FOR i := 0 TO LAST (p.args^) DO
        WITH origArgi = p.args^[i], constArgi = constArgs^[i]
        DO
          constArgi := Expr.ConstValue (origArgi);
          IF constArgi = NIL
          THEN
            p.constExpr := NIL;
            p.is_const := FALSE;
            RETURN NIL;
          ELSIF constArgi # origArgi
          THEN anArgFolded := TRUE;
          END;
        END (*WITH*);
      END;
      IF anArgFolded THEN
        new := Copy (p);
        new.args := constArgs;
        p.constExpr := new;
        RETURN new;
      ELSE
        p.constExpr := p;
        RETURN p;
      END;
    END;
  END Evaluate;

(* Externally dispatched-to: *)
PROCEDURE IsZeroes (p: P;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN =
  BEGIN
    <* ASSERT p.map # NIL *> (* must already be checked *)
    FOR i := 0 TO LAST (p.map^) DO
      IF NOT Expr.IsZeroes (p.map^[i].expr) THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END IsZeroes;

(* Externally dispatched-to: *)
PROCEDURE GenFPLiteral (p: P;  buf: M3Buf.T) =
  BEGIN
    M3Buf.PutText (buf, "RECORD<");
    FOR i := 0 TO LAST (p.map^) DO
      IF (i > 0) THEN M3Buf.PutChar (buf, ',') END;
      Expr.GenFPLiteral (p.map^[i].expr, buf);
    END;
    M3Buf.PutChar (buf, '>');
  END GenFPLiteral;

(* Externally dispatched-to: *)
PROCEDURE PrepLiteral (p: P;   <*UNUSED*> type: Type.T;  is_const: BOOLEAN) =
  VAR e: Expr.T;  fieldInfo: Field.Info;
  BEGIN
    <* ASSERT p.map # NIL *> (* must already be checked *)
    FOR i := 0 TO LAST (p.map^) DO
      WITH z = p.map^[i] DO
        e := Expr.ConstValue (z.expr);  <* ASSERT e # NIL *>
        IF NOT Expr.IsZeroes (e) THEN
          Field.Split (z.field, fieldInfo);
          ArrayExpr.NoteTargetType (e, fieldInfo.type);
          Expr.PrepLiteral (e, fieldInfo.type, is_const);
        END;
      END;
    END;
  END PrepLiteral;

(* Externally dispatched-to: *)
PROCEDURE GenLiteral (p: P;  offset: INTEGER;  <*UNUSED*> type: Type.T;
                      is_const: BOOLEAN) =
  VAR e: Expr.T;  fieldInfo: Field.Info;
  BEGIN
    <* ASSERT p.map # NIL *> (* must already be checked *)
    FOR i := 0 TO LAST (p.map^) DO
      WITH z = p.map^[i] DO
        e := Expr.ConstValue (z.expr);  <* ASSERT e # NIL *>
        IF NOT Expr.IsZeroes (e) THEN
          Field.Split (z.field, fieldInfo);
          Expr.GenLiteral
            (e, offset + fieldInfo.offset, fieldInfo.type, is_const);
        END;
      END;
    END;
  END GenLiteral;

PROCEDURE RecConstrExpr (expr: Expr.T): P =
(* Look through a NamedExpr and then a ConsExpr, for a RecordExpr.T.
   NIL if no RecordExpr.T. *)

  VAR strippedExpr: Expr.T;
  BEGIN
    strippedExpr := Expr.StripNamedCons (expr);
    TYPECASE strippedExpr OF
    | NULL => RETURN NIL;
    | P (recordExpr) => RETURN recordExpr;
    ELSE RETURN NIL;
    END;
  END RecConstrExpr;

(*EXPORTED:*)
PROCEDURE CheckStaticRTErrEval
  (expr: Expr.T; VAR(*OUT*) Code: CG.RuntimeError; VAR(*OUT*) Msg: TEXT) =
(* Set Code and Msg if they are not set and expr is known to produce a
   statically unconditional runtime error when evaluated. *)
(* Return the first-discovered error found and stored during Check. *)
  VAR constrExpr: P;
  BEGIN
    IF Code # CG.RuntimeError.Unknown THEN RETURN END;
    constrExpr := RecConstrExpr (expr);
    TYPECASE constrExpr OF
    | NULL =>
    | P(p) =>
      <* ASSERT p.checked *>
      IF p.RTErrorCode # CG.RuntimeError.Unknown THEN
        Code := p.RTErrorCode;
        Msg := p.RTErrorMsg;
      END;
    END;
  END CheckStaticRTErrEval;

(* Externally dispatched-to: *)
PROCEDURE CheckUseFailure (p: P): BOOLEAN =
  BEGIN
    <* ASSERT p.checked *>
    IF AssignStmt.DoGenRTAbort (p.RTErrorCode) AND Evaluate (p) # NIL THEN
      CG.Comment
        (p.globalOffset, TRUE,
         "Use of record constructor with statically detected runtime error: ",
         p.RTErrorMsg);
      CG.Abort (p.RTErrorCode);
      RETURN FALSE;
    ELSE RETURN TRUE;
    END;
  END CheckUseFailure;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    IF p.args # NIL THEN
      FOR i := 0 TO LAST (p.args^) DO
        Expr.Capture (p.args[i], ca);
      END;
    END;
  END Capture;

PROCEDURE CompileLValueMSIR (p: P;  <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
  VAR
    msirT    : MSIR.T;
    slot     : MSIR.Value;
    b        : MSIR.Block;
    fieldInfo: Field.Info;
    fti      : Type.Info;
    ft       : MSIR.T;
    fieldPtr : MSIR.Value;
    fieldVal : MSIR.Value;
    byteOff  : INTEGER;
    dstBits  : INTEGER;
    srcBits  : INTEGER;
  BEGIN
    (* A record constructor with a statically out-of-range field value is a
       checked runtime error (CT-warned), raised by the CG path via
       CheckUseFailure -> CG.Abort.  Emit the MSIR analogue (unconditional
       ReportFault); fall through to build the now-unreachable record so the
       expression still yields a type-correct value.  Mirrors SetExpr. *)
    EVAL CheckUseFailureMSIR (p);
    msirT := MSIRType.Translate (p.tipe);
    IF msirT = NIL THEN
      MSIRBuilder.Abandon ("record expr: type not translatable in MSIR");
      RETURN NIL;
    END;
    b := MSIRBuilder.CurrentBlock ();
    slot := MSIR.BuildAlloca (b, "", msirT);

    IF MSIR.Kind (msirT) = MSIR.TypeKind.FixedArray
       AND MSIR.Kind (MSIR.FixedArrayElt (msirT)) = MSIR.TypeKind.I8 THEN
      (* Packed record represented as [N x i8] (ByteArrayFallback).
         Zero-fill then insert each field using byte-level or sub-byte ops. *)
      VAR nBytes := VAL (MSIR.FixedArrayLen (msirT), INTEGER);
      BEGIN
        FOR i := 0 TO nBytes - 1 DO
          MSIR.BuildStore (b, MSIR.ConstInt (MSIR.TI (8), 0),
                           MSIRBuilder.BuildPtrByteOff (b, "", slot, i));
        END;
        FOR i := 0 TO LAST (p.map^) DO
          WITH info = p.map^[i] DO
            IF info.expr # NIL THEN
              Field.Split (info.field, fieldInfo);
              EVAL Type.CheckInfo (fieldInfo.type, fti);
              ft := MSIRType.Translate (fieldInfo.type);
              b := MSIRBuilder.CurrentBlock ();
              IF ft # NIL
                 AND MSIR.Kind (ft) = MSIR.TypeKind.FixedArray
                 AND MSIR.Kind (MSIR.FixedArrayElt (ft)) = MSIR.TypeKind.I8 THEN
                (* Field is itself a [N x i8] aggregate (nested packed record or
                   packed array).  Copy its bytes into the outer byte array. *)
                VAR srcPtr  := Expr.LValueMSIR (info.expr);
                    srcBytes := (fti.size + 7) DIV 8;
                BEGIN
                  IF srcPtr = NIL THEN RETURN NIL END;
                  FOR j := 0 TO srcBytes - 1 DO
                    b := MSIRBuilder.CurrentBlock ();
                    VAR
                      srcByte := MSIR.BuildLoad (b, "", MSIR.TI (8),
                                     MSIRBuilder.BuildPtrByteOff (b, "", srcPtr, j));
                      bitsNow := fti.size - j * Target.Byte;
                    BEGIN
                      IF bitsNow > 8 THEN bitsNow := 8 END;
                      MSIRBuilder.InsertBitField (slot,
                          fieldInfo.offset + j * Target.Byte, bitsNow,
                          MSIR.BuildZExt (b, "", srcByte, MSIR.TI (Target.Integer.size)));
                    END;
                  END;
                END;
              ELSE
                (* Scalar field: compile and insert directly, checked as an
                   assignment to the field is (AssignStmt.DoEmit in
                   Compile). *)
                fieldVal := Expr.CompileMSIR (info.expr);
                IF fieldVal = NIL THEN RETURN NIL END;
                IF NOT (p.checked AND AssignStmt.DoGenRTAbort (p.RTErrorCode)) THEN
                  fieldVal := AssignStmt.EmitRTCheckMSIR (fieldInfo.type,
                                                          info.expr, fieldVal);
                  IF fieldVal = NIL THEN RETURN NIL END;
                END;
                b := MSIRBuilder.CurrentBlock ();
                IF fti.size MOD Target.Byte # 0
                   OR fieldInfo.offset MOD Target.Byte # 0 THEN
                  (* Sub-byte: read-modify-write into the byte array *)
                  MSIRBuilder.InsertBitField (slot, fieldInfo.offset, fti.size, fieldVal);
                ELSE
                  (* Byte-aligned scalar: store directly *)
                  byteOff := fieldInfo.offset DIV Target.Byte;
                  IF ft = NIL THEN ft := MSIR.TI (fti.size) END;
                  IF fti.size > 0 AND MSIR.BitWidth (ft) > 0
                                 AND fti.size # MSIR.BitWidth (ft) THEN
                    ft := MSIR.TI (fti.size);
                  END;
                  fieldPtr := MSIRBuilder.BuildPtrByteOff (b, "", slot, byteOff);
                  fieldPtr := MSIR.RetypeValue (fieldPtr, MSIR.TPtr (ft));
                  dstBits := MSIR.BitWidth (ft);
                  srcBits := MSIR.BitWidth (MSIR.ValueType (fieldVal));
                  IF dstBits > 0 AND srcBits > 0
                     AND NOT MSIR.Equal (ft, MSIR.ValueType (fieldVal)) THEN
                    IF dstBits > srcBits THEN
                      fieldVal := MSIR.BuildZExt (b, "", fieldVal, ft);
                    ELSIF dstBits < srcBits THEN
                      fieldVal := MSIR.BuildINarrow (b, "", fieldVal, ft);
                    END;
                  END;
                  MSIR.BuildStore (b, fieldVal, fieldPtr);
                END;
              END;
            END;
          END;
        END;
      END;
      RETURN slot;
    END;

    IF MSIR.Kind (msirT) # MSIR.TypeKind.Struct THEN
      MSIRBuilder.Abandon ("record expr: expected struct type in MSIR");
      RETURN NIL;
    END;
    FOR i := 0 TO LAST (p.map^) DO
      WITH info = p.map^[i] DO
        IF info.expr # NIL THEN
          Field.Split (info.field, fieldInfo);
          IF fieldInfo.offset MOD Target.Byte # 0 THEN
            MSIRBuilder.Abandon
              ("record expr: sub-byte field offset not supported in MSIR");
            RETURN NIL;
          END;
          EVAL Type.CheckInfo (fieldInfo.type, fti);
          byteOff := fieldInfo.offset DIV Target.Byte;
          ft := MSIRType.Translate (fieldInfo.type);
          IF ft = NIL THEN
            MSIRBuilder.Abandon
              ("record expr: field type not translatable in MSIR");
            RETURN NIL;
          END;
          IF fti.size > 0 AND MSIR.BitWidth (ft) > 0
                          AND fti.size # MSIR.BitWidth (ft) THEN
            ft := MSIR.TI (fti.size);
          END;
          fieldVal := Expr.CompileMSIR (info.expr);
          IF fieldVal = NIL THEN RETURN NIL END;
          (* checked as an assignment to the field is (AssignStmt.DoEmit in
             Compile): range, NARROW, nested procedure *)
          IF NOT (p.checked AND AssignStmt.DoGenRTAbort (p.RTErrorCode)) THEN
            (* (a statically detected error has faulted already:
               CheckUseFailureMSIR) *)
            fieldVal := AssignStmt.EmitRTCheckMSIR (fieldInfo.type, info.expr,
                                                    fieldVal);
            IF fieldVal = NIL THEN RETURN NIL END;
          END;
          IF ArrayType.Is (Type.Base (fieldInfo.type)) THEN
            (* an open array for a fixed array field: its shape, then its
               elements *)
            fieldVal := AssignStmt.FixedArrayValueMSIR (fieldInfo.type,
                                                        info.expr, fieldVal);
            IF fieldVal = NIL THEN RETURN NIL END;
          END;
          b := MSIRBuilder.CurrentBlock ();
          fieldPtr := MSIRBuilder.BuildPtrByteOff (b, "", slot, byteOff);
          fieldPtr := MSIR.RetypeValue (fieldPtr, MSIR.TPtr (ft));
          (* Packed-aggregate field narrower than its declared storage: a
             BITS-n-FOR array constructor builds a dense [M x i8] value (CG's
             top.totalSize bits) while the field's declared type is a padded
             [N x i8], M < N (p277: ARRAY[0..3] OF BITS 5 = 3 dense bytes in a
             4-byte field).  Mirror CG, which copies exactly totalSize bits into
             the field (CG.Copy is untyped): retype the dest to the VALUE's type
             and store its M bytes into the field's prefix, leaving the padding
             bytes untouched — the same bytes CG leaves unwritten. *)
          VAR fvT := MSIR.ValueType (fieldVal);
          BEGIN
            IF MSIR.Kind (ft) = MSIR.TypeKind.FixedArray
               AND MSIR.Kind (fvT) = MSIR.TypeKind.FixedArray
               AND MSIR.Kind (MSIR.FixedArrayElt (ft)) = MSIR.TypeKind.I8
               AND MSIR.Kind (MSIR.FixedArrayElt (fvT)) = MSIR.TypeKind.I8
               AND MSIR.FixedArrayLen (fvT) < MSIR.FixedArrayLen (ft) THEN
              fieldPtr := MSIR.RetypeValue (fieldPtr, MSIR.TPtr (fvT));
            END;
          END;
          IF NOT MSIRBuilder.OpenArrayToFixedStore (fieldPtr, fieldVal,
                                                    fieldInfo.type) THEN
            dstBits := MSIR.BitWidth (ft);
            srcBits := MSIR.BitWidth (MSIR.ValueType (fieldVal));
            IF dstBits > 0 AND srcBits > 0
               AND NOT MSIR.Equal (ft, MSIR.ValueType (fieldVal)) THEN
              IF dstBits > srcBits THEN
                fieldVal := MSIR.BuildZExt (b, "", fieldVal, ft);
              ELSIF dstBits < srcBits THEN
                fieldVal := MSIR.BuildINarrow (b, "", fieldVal, ft);
              END;
            END;
            MSIR.BuildStore (b, fieldVal, fieldPtr);
          END;
        END;
      END;
    END;
    RETURN slot;
  END CompileLValueMSIR;

PROCEDURE CompileMSIR (p: P): MSIR.Value =
  VAR
    slot  : MSIR.Value;
    msirT : MSIR.T;
  BEGIN
    slot := Expr.LValueMSIR (p);
    IF slot = NIL THEN RETURN NIL END;
    msirT := MSIRType.Translate (p.tipe);
    IF msirT = NIL THEN RETURN NIL END;
    RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "", msirT, slot);
  END CompileMSIR;

PROCEDURE CheckUseFailureMSIR (p: P): BOOLEAN =
(* MSIR analogue of CheckUseFailure: a use of a record constructor with a
   statically detected runtime error (DoGenRTAbort, e.g. an out-of-range
   field) faults unconditionally.  Called from CompileLValueMSIR and from
   fold sites that bypass it (QualifyExpr's Rec{...}.X, p268). *)
  BEGIN
    IF p.checked AND AssignStmt.DoGenRTAbort (p.RTErrorCode) THEN
      MSIRBuilder.EmitFault (ORD (p.RTErrorCode));
      RETURN FALSE;
    END;
    RETURN TRUE;
  END CheckUseFailureMSIR;

PROCEDURE GenLiteralMSIR (p: P;  ft: MSIR.T): MSIR.Value =
(* Static/global-initializer constant: build a ConstStruct for a record field. *)
  VAR cv: MSIR.Value;
  BEGIN
    (* Accept a Struct field OR a packed record lowered to a [N x i8] byte blob
       (ByteArrayFallback); TryCompileConstMSIR routes the latter to the
       bit-packing path (p279 record half, p277). *)
    IF ft # NIL
       AND (MSIR.Kind (ft) = MSIR.TypeKind.Struct
            OR (MSIR.Kind (ft) = MSIR.TypeKind.FixedArray
                AND MSIR.Kind (MSIR.FixedArrayElt (ft)) = MSIR.TypeKind.I8)) THEN
      IF TryCompileConstMSIR (p, cv) AND cv # NIL THEN RETURN cv END;
    END;
    RETURN NIL;
  END GenLiteralMSIR;

PROCEDURE TryCompileConstMSIR(e: Expr.T; VAR v: MSIR.Value): BOOLEAN =
  VAR
    p     : P;
    msirT : MSIR.T;
    nf    : INTEGER;
    fields: REF ARRAY OF MSIR.Value;
    fv    : MSIR.Value;
    ft    : MSIR.T;
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(x) => p := x;
    ELSE      RETURN FALSE;
    END;
    IF NOT p.is_const THEN RETURN FALSE END;
    IF p.map = NIL    THEN RETURN FALSE END;
    msirT := MSIRType.Translate(p.tipe);
    IF msirT = NIL THEN RETURN FALSE END;
    (* Packed record represented as [N x i8] (ByteArrayFallback): bit-pack each
       field's folded value into the byte array, mirroring CompileLValueMSIR's
       runtime InsertBitField path (p279 record half; p277 packed records). *)
    IF MSIR.Kind(msirT) = MSIR.TypeKind.FixedArray
       AND MSIR.Kind(MSIR.FixedArrayElt(msirT)) = MSIR.TypeKind.I8 THEN
      RETURN TryPackedRecordConstMSIR(p, msirT, v);
    END;
    IF MSIR.Kind(msirT) # MSIR.TypeKind.Struct THEN RETURN FALSE END;
    nf := MSIR.StructFieldCount(msirT);
    fields := NEW(REF ARRAY OF MSIR.Value, nf);
    VAR k := 0;  (* the record's field for struct field i *)
    BEGIN
    FOR i := 0 TO nf - 1 DO
      ft := MSIR.StructField(msirT, i).type;
      IF Text.Empty(MSIR.StructField(msirT, i).name) THEN
        (* Padding (MSIRType.TranslateRecord). *)
        fields[i] := MSIR.ConstZero(ft);
      ELSIF k >= NUMBER(p.map^) THEN
        RETURN FALSE;
      ELSIF p.map^[k].expr = NIL THEN
        fields[i] := MSIR.ConstZero(ft);  INC(k);
      ELSE
        fv := Expr.ConstLiteralMSIR(p.map^[k].expr, ft);  INC(k);
        IF fv = NIL THEN
          (* A pointer/reference field whose constant value we cannot otherwise
             represent (e.g. an ADDRESS field defaulting to NIL, like InfoMap.map)
             is a null pointer — safe to zero-initialize. *)
          IF (MSIR.Kind(ft) = MSIR.TypeKind.Ptr
              OR MSIR.Kind(ft) = MSIR.TypeKind.GcRef
              OR MSIR.Kind(ft) = MSIR.TypeKind.GcSlot)
             AND Expr.IsZeroes (p.map^[k - 1].expr) THEN
            (* only a value that is NIL: any other with no image leaves the
               record with none, rather than a NIL that is not its value *)
            fields[i] := MSIR.ConstZero(ft);
          ELSE
            RETURN FALSE;
          END;
        ELSE
          fields[i] := fv;
        END;
      END;
    END;
    IF k # NUMBER(p.map^) THEN RETURN FALSE END;
    END;
    v := MSIR.ConstStruct(msirT, fields^);
    RETURN TRUE;
  END TryCompileConstMSIR;

(* A record laid out as bits (it has BITS fields) is a byte array in MSIR,
   and a byte cannot hold an address that the linker fills in: a text, a
   procedure, a global.  While TryPackedRecordConstMSIR builds a constant's
   image, PackConstMSIR notes each field or element of a pointer type here:
   its place, its MSIR type and its value (NIL included, so that every
   constant of one type has the same slots).  The image is then a struct of
   the bytes between the slots and the slots. *)
TYPE
  Slot = RECORD byteOff: INTEGER;  type: MSIR.T;  val: MSIR.Value END;
VAR
  slots    : REF ARRAY OF Slot := NIL;
  nSlots   : INTEGER := 0;
  slotting : BOOLEAN := FALSE;

PROCEDURE IsPtrMSIR (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND (MSIR.Kind (t) = MSIR.TypeKind.Ptr
                        OR MSIR.Kind (t) = MSIR.TypeKind.GcRef
                        OR MSIR.Kind (t) = MSIR.TypeKind.GcSlot);
  END IsPtrMSIR;

PROCEDURE NoteSlot (bitOff, size: INTEGER;  type: MSIR.T;
                    val: MSIR.Value): BOOLEAN =
(* FALSE if no slots are being noted, or this one is not a whole pointer
   where a pointer is aligned (the struct of byte runs and slots lays its
   members out by their own alignment). *)
  BEGIN
    IF NOT slotting OR bitOff MOD Target.Address.align # 0
       OR size # Target.Address.size THEN
      RETURN FALSE;
    END;
    IF slots = NIL THEN
      slots := NEW (REF ARRAY OF Slot, 8);
    ELSIF nSlots = NUMBER (slots^) THEN
      VAR bigger := NEW (REF ARRAY OF Slot, 2 * nSlots);
      BEGIN
        SUBARRAY (bigger^, 0, nSlots) := slots^;
        slots := bigger;
      END;
    END;
    IF val = NIL THEN val := MSIR.ConstNil (type) END;
    slots[nSlots] := Slot {bitOff DIV Target.Byte, type, val};
    INC (nSlots);
    RETURN TRUE;
  END NoteSlot;

(* EXPORTED: *)
PROCEDURE PackConstMSIR (e: Expr.T;  t: Type.T;  bitOff: INTEGER;
                         bytes: REF ARRAY OF INTEGER): BOOLEAN =
  VAR
    c := Expr.ConstValue (e);
    s: Expr.T;
    info: Type.Info;
    fieldInfo: Field.Info;
    fv: MSIR.Value;
    f: Target.Float;
    buf: ARRAY [0 .. 15] OF TFloat.Byte;
    n: INTEGER;
  BEGIN
    IF c = NIL THEN RETURN FALSE END;
    s := Expr.StripNamedCons (c);
    IF s = NIL THEN s := c END;
    TYPECASE s OF
    | P (rp) =>
        (* a record: each field at its offset *)
        IF rp.map = NIL THEN RETURN FALSE END;
        FOR i := 0 TO LAST (rp.map^) DO
          WITH m = rp.map^[i] DO
            Field.Split (m.field, fieldInfo);
            IF m.expr # NIL THEN
              IF NOT PackConstMSIR (m.expr, fieldInfo.type,
                                    bitOff + fieldInfo.offset, bytes) THEN
                RETURN FALSE;
              END;
            ELSIF slotting THEN
              (* no value: zero; a pointer still has its slot *)
              VAR ft := MSIRType.Translate (fieldInfo.type);
              BEGIN
                EVAL Type.CheckInfo (fieldInfo.type, info);
                IF IsPtrMSIR (ft) THEN
                  EVAL NoteSlot (bitOff + fieldInfo.offset, info.size, ft, NIL);
                END;
              END;
            END;
          END;
        END;
        RETURN TRUE;
    ELSE (* not a record *)
    END;
    IF ArrayExpr.Is (s) THEN
      RETURN ArrayExpr.PackConstMSIR (s, t, bitOff, bytes);
    END;
    EVAL Type.CheckInfo (t, info);
    fv := Expr.ConstLiteralMSIR (c, MSIRType.Translate (t));
    IF fv = NIL THEN RETURN FALSE END;
    IF IsPtrMSIR (MSIRType.Translate (t)) THEN
      (* an address, or NIL: a slot of its own where slots are noted; else
         only NIL has an image as bits *)
      IF NoteSlot (bitOff, info.size, MSIRType.Translate (t), fv) THEN
        RETURN TRUE;
      END;
      RETURN MSIR.GetValueKind (fv) = MSIR.ValueKind.ConstNil;
    END;
    CASE MSIR.GetValueKind (fv) OF
    | MSIR.ValueKind.ConstInt =>
        IF NOT MSIR.IntValFits (fv) THEN RETURN FALSE END;
        MSIRBuilder.PackConstBits (bytes, bitOff, info.size, MSIR.GetIntVal (fv));
        RETURN TRUE;
    | MSIR.ValueKind.ConstNil =>
        RETURN TRUE;  (* all zero bits *)
    | MSIR.ValueKind.ConstFloat =>
        MSIR.GetFloatVal (fv, f);
        n := TFloat.ToBytes (f, buf);
        FOR k := 0 TO n - 1 DO
          MSIRBuilder.PackConstBits (bytes, bitOff + k * Target.Byte,
                                     Target.Byte, buf[k]);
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
               INTEGER *)
            tv := MSIR.GetTIntVal (bv);
            FOR k := 0 TO w DIV Target.Byte - 1 DO
              VAR at := j * w + k * Target.Byte;
              BEGIN
                IF at < info.size THEN
                  MSIRBuilder.PackConstBits (
                    bytes, bitOff + at, MIN (Target.Byte, info.size - at),
                    tv[k]);
                END;
              END;
            END;
          END;
          RETURN TRUE;
        END;
    ELSE
        RETURN FALSE;  (* an address: a text, a procedure, a global *)
    END;
  END PackConstMSIR;

PROCEDURE TryPackedRecordConstMSIR(p: P;  msirT: MSIR.T;
                                   VAR v: MSIR.Value): BOOLEAN =
  (* Build a constant for a const record that is laid out as bytes because
     some field is bit-packed (BITS n FOR ...).  Each field's image goes in
     at its bit offset (PackConstMSIR), nested records and arrays to any
     depth, matching the runtime constructor (InsertBitField) and the
     readers (ExtractBitField).  With no field of a pointer type the
     constant is the [N x i8] itself.  With some, it is a struct of the
     same size and layout: the bytes up to a pointer, the pointer, and so
     on (see Slot).  Returns FALSE (caller leaves the global unhandled) for
     a field with no image. *)
  VAR
    nBytes   := VAL(MSIR.FixedArrayLen(msirT), INTEGER);
    byteVals := NEW(REF ARRAY OF INTEGER, MAX (nBytes, 1));
    fieldInfo: Field.Info;
    info     : Type.Info;
    ok       := TRUE;
    (* a record within a record is packed by PackConstMSIR, not by a nested
       call here; but keep an outer image's slots safe all the same *)
    saveSlots := slots;  saveN := nSlots;  saveOn := slotting;
  BEGIN
    FOR j := 0 TO LAST(byteVals^) DO byteVals[j] := 0 END;
    slots := NIL;  nSlots := 0;  slotting := TRUE;
    FOR i := 0 TO LAST(p.map^) DO
      WITH m = p.map^[i] DO
        Field.Split(m.field, fieldInfo);
        IF m.expr # NIL THEN
          IF NOT PackConstMSIR (m.expr, fieldInfo.type, fieldInfo.offset,
                                byteVals) THEN
            ok := FALSE;  EXIT;
          END;
        ELSE
          VAR ft := MSIRType.Translate (fieldInfo.type);
          BEGIN
            EVAL Type.CheckInfo (fieldInfo.type, info);
            IF IsPtrMSIR (ft) THEN
              EVAL NoteSlot (fieldInfo.offset, info.size, ft, NIL);
            END;
          END;
        END;
      END;
    END;
    IF ok THEN v := PackedImage (msirT, nBytes, byteVals) END;
    slots := saveSlots;  nSlots := saveN;  slotting := saveOn;
    RETURN ok AND v # NIL;
  END TryPackedRecordConstMSIR;

PROCEDURE ByteRun (byteVals: REF ARRAY OF INTEGER;  from, n: INTEGER): MSIR.Value =
  VAR elts := NEW (REF ARRAY OF MSIR.Value, n);
  BEGIN
    FOR j := 0 TO n - 1 DO
      elts[j] := MSIR.ConstInt (MSIR.TI (Target.Byte), byteVals[from + j]);
    END;
    RETURN MSIR.ConstAggArray (MSIRBuilder.TFixedArrayI (n, MSIR.TI (Target.Byte)),
                               elts^);
  END ByteRun;

PROCEDURE PackedImage (msirT: MSIR.T;  nBytes: INTEGER;
                       byteVals: REF ARRAY OF INTEGER): MSIR.Value =
(* The constant: byteVals as msirT, or, with slots noted, the struct of
   byte runs and slots.  NIL if two slots overlap or one lies outside. *)
  VAR
    ptrB   := Target.Address.size DIV Target.Byte;
    fields : REF ARRAY OF MSIR.Field;
    vals   : REF ARRAY OF MSIR.Value;
    n, at  : INTEGER := 0;
    tmp    : Slot;
  BEGIN
    IF nSlots = 0 THEN RETURN ByteRunAs (msirT, nBytes, byteVals) END;
    (* by offset (few slots: insertion sort) *)
    FOR i := 1 TO nSlots - 1 DO
      tmp := slots[i];  n := i;
      WHILE n > 0 AND slots[n - 1].byteOff > tmp.byteOff DO
        slots[n] := slots[n - 1];  DEC (n);
      END;
      slots[n] := tmp;
    END;
    fields := NEW (REF ARRAY OF MSIR.Field, 2 * nSlots + 1);
    vals   := NEW (REF ARRAY OF MSIR.Value, 2 * nSlots + 1);
    n := 0;
    FOR i := 0 TO nSlots - 1 DO
      WITH s = slots[i] DO
        IF s.byteOff < at OR s.byteOff + ptrB > nBytes THEN RETURN NIL END;
        IF s.byteOff > at THEN
          vals[n] := ByteRun (byteVals, at, s.byteOff - at);
          fields[n] := MSIR.Field {"", MSIR.ValueType (vals[n])};
          INC (n);
        END;
        vals[n] := s.val;
        fields[n] := MSIR.Field {"", s.type};
        INC (n);
        at := s.byteOff + ptrB;
      END;
    END;
    IF at < nBytes THEN
      vals[n] := ByteRun (byteVals, at, nBytes - at);
      fields[n] := MSIR.Field {"", MSIR.ValueType (vals[n])};
      INC (n);
    END;
    RETURN MSIR.ConstStruct (MSIR.TStruct ("", SUBARRAY (fields^, 0, n)),
                             SUBARRAY (vals^, 0, n));
  END PackedImage;

PROCEDURE ByteRunAs (msirT: MSIR.T;  nBytes: INTEGER;
                     byteVals: REF ARRAY OF INTEGER): MSIR.Value =
  VAR belts := NEW(REF ARRAY OF MSIR.Value, nBytes);
  BEGIN
    FOR j := 0 TO nBytes - 1 DO
      belts[j] := MSIR.ConstInt(MSIR.TI(Target.Byte), byteVals[j]);
    END;
    RETURN MSIR.ConstAggArray(msirT, belts^);
  END ByteRunAs;

BEGIN
END RecordExpr.
