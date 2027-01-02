(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Constant.m3                                           *)
(* Last Modified On Tue Feb 28 16:58:43 PST 1995 By kalsow     *)

MODULE Constant;

IMPORT M3, M3ID, Value, ValueRep, Type, Expr, Scope, Error;
IMPORT Token, AssignStmt, Scanner, UserProc, M3Buf;
IMPORT Decl, ProcType, Procedure, OpenArrayType, RecordType, Module, ErrType;
IMPORT ArrayExpr, ExprRep, MSIR, MSIRBuilder, MSIREmit, MSIRType;
IMPORT WebInfo;
FROM Scanner IMPORT GetToken, Match, MatchID, cur;

REVEAL
  T = Value.T BRANDED "Constant.T" OBJECT
        tipe       : Type.T;
        repType    : Type.T;
        valExpr    : Expr.T;
        qualName   : TEXT;
        structured : BOOLEAN;
        (* A structured constant has no slot in the module's global data.
           Each unit that uses an array or a record has a copy of it, its
           image; a use of a set materializes its value. *)
        image      : MSIR.Value := NIL;  (* in the unit imagesOf: see Image *)
        next_image : T := NIL;
      OVERRIDES
        typeCheck   := Check;
        load        := Load;
        declare     := Declarer;
        need_init   := ValueRep.Never;
        toExpr      := ToExpr;
        toType      := ValueRep.NoType;
        typeOf      := TypeOf;
        repTypeOf   := RepTypeOf;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := TypeOf;
      END;

(* EXPORTED: *)
PROCEDURE ParseDecl (READONLY att: Decl.Attributes) =
  TYPE TK = Token.T;
  VAR t: T; id: M3ID.T;
  BEGIN
    Match (TK.tCONST);
    WHILE (cur.token = TK.tIDENT) DO
      id := MatchID ();
      t := Create (id);
      t.unused := att.isUnused;
      t.obsolete := att.isObsolete;
      IF (cur.token = TK.tCOLON) THEN
        GetToken (); (* : *)
        t.tipe := Type.Parse ();
      END;
      Match (TK.tEQUAL);
      t.valExpr := Expr.Parse ();
      Scope.Insert (t);
      Match (TK.tSEMI);
    END;
  END ParseDecl;

PROCEDURE Create (name: M3ID.T): T =
  VAR t: T;
  BEGIN
    t := NEW (T);
    ValueRep.Init (t, name, Value.Class.Expr);
    t.readonly   := TRUE;
    t.tipe       := NIL;
    t.valExpr    := NIL;
    t.structured := FALSE;
    RETURN t;
  END Create;

(* EXPORTED: *)
PROCEDURE
  Declare (name: TEXT;  valExpr: Expr.T;  reserved: BOOLEAN): T =
(* Declare in the current scope. *)
  VAR t: T;
  BEGIN
    t := Create (M3ID.Add (name));
    t.tipe := Expr.TypeOf (valExpr);
    t.valExpr := valExpr;
    Scope.Insert (t);
    IF (reserved) THEN Scanner.NoteReserved (t.name, t) END;
    RETURN t;
  END Declare;

(* EXPORTED: *)
PROCEDURE DeclareGlobal
  (name: TEXT;  valExpr: Expr.T;  reserved := FALSE): T =
(* Declare in the global scope. *)
  VAR t: T;
  BEGIN
    t := Create (M3ID.Add (name));
    t.tipe := Expr.TypeOf (valExpr);
    t.valExpr := valExpr;
    Scope.InsertScope (t, Module.ExportScope (Module.Current ()));
    IF (reserved) THEN Scanner.NoteReserved (t.name, t) END;
    RETURN t;
  END DeclareGlobal;

(* Externally dispatched-to: *)
PROCEDURE TypeOf
 (t: T): Type.T =
  BEGIN
    IF (t.tipe = NIL) THEN t.tipe := Expr.TypeOf (t.valExpr) END;
    RETURN t.tipe;
  END TypeOf;

(* Externally dispatched-to: *)
PROCEDURE RepTypeOf
 (t: T): Type.T =
  BEGIN
    IF t.repType = NIL THEN t.repType := Expr.RepTypeOf (t.valExpr) END;
    RETURN t.repType;
  END RepTypeOf;

(* Externally dispatched-to: *)
PROCEDURE Check (t: T;  VAR cs: Value.CheckState) =
  VAR e: Expr.T;  proc: Value.T;  n_errs0, n_errs1, n_warns: INTEGER;
  BEGIN
    Error.Count (n_errs0, n_warns);
    Expr.TypeCheck (t.valExpr, cs);
    IF t.tipe = NIL THEN t.tipe := Expr.TypeOf (t.valExpr) END;
    t.tipe := Type.Check (t.tipe);
    Error.Count (n_errs1, n_warns);

    IF ProcType.Is (t.tipe)
      AND UserProc.IsProcedureLiteral (t.valExpr, proc)
      AND Procedure.IsNested (proc) THEN
      Error.Msg ("Nested procedures are not constant (2.6.15).");
    END;

    IF (t.tipe = ErrType.T) THEN
      (* there's no way that we can evaluate the constant *)
      t.structured := FALSE;
      IF (n_errs1 <= n_errs0) THEN
        (* no error was generated, but we don't have a type! *)
        Error.Msg ("Value is not a constant expression (2.4.2).");
      END;
    ELSIF t.valExpr # NIL THEN
      t.valExpr.isNamedConst := TRUE;
      AssignStmt.Check (t.tipe, t.valExpr, cs);
      e := Expr.ConstValue (t.valExpr);
      (* N.B. ^This will strip away both a NamedExpr.T and a ConsExpr.T from
               above a constant expression, importantly, an ArrayExpr.T. *)
      IF e = NIL
      THEN Error.Msg ("Value of CONST is not constant (2.4.2, 2.6.15).");
      ELSE
        e.isNamedConst := TRUE;
        ArrayExpr.NoteTargetType (e, t.tipe);
        t.valExpr := e;
      END;
      t.structured := Type.IsStructured (t.tipe);
    END;
    t.qualName := Value.GlobalName(t);
  END Check;

(* Externally dispatched-to: what declaring t records -- its type's link
   notes and, for a structured constant, its indirect type for WebInfo;
   TRUE: its uses need a version stamp *)
PROCEDURE Declarer (t: T): BOOLEAN =
  BEGIN
    IF (t.exported) THEN Type.Compile (t.tipe) END;
    IF (NOT t.structured) THEN RETURN TRUE END;
    Type.Compile (t.tipe);
    IF (t.imported) THEN
      EVAL Scope.ToUnit (t); (* force the module to be imported *)
    ELSE
      EVAL WebInfo.Indirect (Type.GlobalUID (t.tipe));
      Module.DeferDeclaration (NEW (ImageDecl, const := t));
    END;
    RETURN TRUE;
  END Declarer;

(* The constants that have an image in the unit imagesOf. *)
VAR
  imagesOf : MSIR.Module := NIL;
  images   : T := NIL;

PROCEDURE HasImage (t: T): BOOLEAN =
  VAR fields: Value.T;
  BEGIN
    RETURN ArrayExpr.ArrayConstrExpr (t.valExpr) # NIL
        OR RecordType.Split (t.tipe, fields);
  END HasImage;

(* The address of t, an array or a record, in the constant data of the
   current unit, which has one copy of it however often it is used, and
   whether it is this unit's or imported.  NIL for a record with a value that
   the linker or the front end cannot lay out, and, after Abandon, for such an
   array. *)
PROCEDURE Image (t: T): MSIR.Value =
  VAR m := MSIREmit.CurrentModule ();  mt: MSIR.T;  v: MSIR.Value := NIL;
  BEGIN
    IF m = NIL THEN RETURN NIL END;
    IF m # imagesOf THEN
      WHILE images # NIL DO images.image := NIL;  images := images.next_image END;
      imagesOf := m;
    END;
    IF t.image # NIL THEN RETURN t.image END;
    IF ArrayExpr.ArrayConstrExpr (t.valExpr) # NIL THEN
      v := ArrayExpr.ConstArray (t.valExpr);
    ELSE
      mt := MSIRType.Translate (t.tipe);
      IF mt # NIL THEN v := Expr.ConstLiteral (t.valExpr, mt) END;
      IF v # NIL THEN
        (* a record laid out as bits can have an image of another type
           (RecordExpr.TryPackedRecordConst) *)
        v := MSIR.RetypeValue (
               MSIRBuilder.ConstArrayGlobal (MSIR.ValueType (v),
                                             ARRAY OF MSIR.Value {v}),
               MSIR.TPtr (mt));
      END;
    END;
    IF v # NIL THEN t.image := v;  t.next_image := images;  images := t END;
    RETURN v;
  END Image;

(* Image, for a use of t in a procedure: a constant with a statically
   out-of-range element or field has been warned of, and is a runtime error
   where it is used (p270). *)
PROCEDURE UseImage (t: T): MSIR.Value =
  VAR v: MSIR.Value;
  BEGIN
    IF NOT HasImage (t) THEN RETURN NIL END;
    Type.Compile (TypeOf (t));  (* as Expr.CompileLValue *)
    v := Image (t);
    IF v # NIL THEN EVAL Expr.CheckUseFailure (t.valExpr) END;
    RETURN v;
  END UseImage;

(* Externally dispatched-to: t's value, that of its image if it has one.
   Any other constant is compiled where it is used. *)
PROCEDURE Load (t: T): MSIR.Value =
  VAR image := UseImage (t);
  BEGIN
    IF image # NIL THEN
      RETURN MSIR.BuildLoad (MSIRBuilder.CurrentBlock (), "",
                             MSIR.EltType (MSIR.ValueType (image)), image);
    END;
    IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
    RETURN Expr.Compile (t.valExpr);
  END Load;

(* EXPORTED *)
PROCEDURE LoadLValue (v: Value.T): MSIR.Value =
  VAR t: T := v;  (* not an EnumElt: none is named unqualified *)
      lv, val: MSIR.Value;
  BEGIN
    t.used := TRUE;
    lv := UseImage (t);
    IF lv # NIL THEN RETURN lv END;
    IF MSIRBuilder.IsAbandoned () THEN RETURN NIL END;
    (* A set or a scalar, or a record without an image: the constructor's own
       address if it has one, otherwise a temporary that holds the value. *)
    lv := Expr.CompileLValue (t.valExpr);
    IF lv # NIL THEN RETURN lv END;
    val := Expr.Compile (t.valExpr);
    IF val = NIL THEN
      MSIRBuilder.Abandon ("named constant has no address");
      RETURN NIL;
    END;
    lv := MSIR.BuildAlloca (MSIRBuilder.CurrentBlock (), "", MSIR.ValueType (val));
    MSIR.BuildStore (MSIRBuilder.CurrentBlock (), val, lv);
    RETURN lv;
  END LoadLValue;

(* MSIR: what Declarer emits for a structured constant this unit declares:
   its image, which its uses share (Image).
   The MSIR module is marked incomplete if the constant has none. *)
TYPE
  ImageDecl = Module.Declaration OBJECT const: T OVERRIDES emit := EmitImage END;

PROCEDURE EmitImage (d: ImageDecl) =
  VAR save := Scanner.offset;
  BEGIN
    Scanner.offset := d.const.origin;  (* for its errors *)
    DeclareImage (d.const);
    Scanner.offset := save;
  END EmitImage;

PROCEDURE DeclareImage (t: T) =
  VAR m := MSIREmit.CurrentModule ();  image: MSIR.Value := NIL;  mt: MSIR.T;
  BEGIN
    IF m = NIL OR NOT t.structured OR t.imported THEN RETURN END;
    IF OpenArrayType.OpenDepth (t.tipe) > 0 THEN
      image := ArrayExpr.ConstDope (t.valExpr, Image (t));
    ELSIF ArrayExpr.ArrayConstrExpr (t.valExpr) # NIL THEN
      image := Image (t);
    ELSE
      (* This unit need not have a copy of a record it does not use: only
         check that the value can be laid out. *)
      mt := MSIRType.Translate (t.tipe);
      IF mt # NIL THEN image := Expr.ConstLiteral (t.valExpr, mt) END;
    END;
    IF image = NIL THEN
      MSIR.ModuleSetIncomplete (m, "no MSIR image of constant " & t.qualName);
    END;
  END DeclareImage;

(* Externally dispatched-to: *)
PROCEDURE ToExpr (t: T): Expr.T =
  BEGIN
    RETURN t.valExpr;
  END ToExpr;

(* Externally dispatched-to: *)
PROCEDURE AddFPTag (t: T;  VAR x: M3.FPInfo): CARDINAL =
  BEGIN
    (* no offset: the constant has no slot in the module's global data *)
    ValueRep.FPStart (t, x, "CONST ", 0, global := TRUE);
    M3Buf.PutText (x.buf, " = ");
    Expr.GenFPLiteral (t.valExpr, x.buf);
    RETURN 1;
  END AddFPTag;

BEGIN
END Constant.
