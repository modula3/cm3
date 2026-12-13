(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Exceptionz.m3                                         *)
(* Last Modified On Tue May 23 15:38:44 PDT 1995 by kalsow     *)
(*      Modified On Thu Dec  5 17:20:35 PST 1991 by muller     *)

MODULE Exceptionz;

IMPORT M3, M3ID, M3FP, Value, ValueRep, Type, Scope;
IMPORT Error, Token, Decl, Scanner;
IMPORT Target, RefType, M3Buf;
IMPORT WebInfo, Module, MSIR, MSIRBuilder, MSIREmit, MSIRType;
FROM Scanner IMPORT GetToken, Match, MatchID, cur;

TYPE
  T = Value.T BRANDED "Exceptionz.T" OBJECT
        tipe    : Type.T;
        refTipe : Type.T;
        uid     : INTEGER;
        implicit: BOOLEAN;
        next    : T;
      OVERRIDES
        typeCheck   := Check;
        set_globals := SetGlobals;
        (* load: NoLoader.  No MSIR path loads an exception by name (master's
           Load is not restored until one does). *)
        declare     := Declarer;
        const_init  := ValueRep.NoInit;
        need_init   := ValueRep.Never;
        toExpr      := ValueRep.NoExpr;
        toType      := ValueRep.NoType;
        typeOf      := ValueRep.TypeVoid;
        repTypeOf   := ValueRep.TypeVoid;
        base        := ValueRep.Self;
        add_fp_tag  := AddFPTag;
        fp_type     := FPType;
      END;

(* EXPORTED: *)
PROCEDURE ParseDecl (READONLY att: Decl.Attributes) =
  TYPE TK = Token.T;
  VAR t: T; id: M3ID.T;
  BEGIN
    Match (TK.tEXCEPTION);
    WHILE (cur.token = TK.tIDENT) DO
      id := MatchID ();
      t := NEW (T);
      ValueRep.Init (t, id, Value.Class.Exception);
      t.readonly := TRUE;
      t.unused   := att.isUnused;
      t.obsolete := att.isObsolete;
      t.tipe     := NIL;
      t.refTipe  := NIL;
      t.uid      := 0;
      t.implicit := att.isImplicit;
      IF (cur.token = TK.tLPAREN) THEN
        GetToken (); (* ( *)
        t.tipe := Type.Parse ();
        Match (TK.tRPAREN);
      END;
      Scope.Insert (t);
      Match (TK.tSEMI);
    END;
  END ParseDecl;

(* EXPORTED: *)
PROCEDURE ArgByReference (type: Type.T): BOOLEAN =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (type, info);
    RETURN (info.size > Target.Address.size) OR Type.IsStructured (type);
  END ArgByReference;

(* Externally dispatched-to: *)
PROCEDURE Check (t: T;  <*UNUSED*> VAR cs: Value.CheckState) =
  VAR info: Type.Info;
  BEGIN
    IF (t.tipe # NIL) THEN
      t.tipe := Type.CheckInfo (t.tipe, info);
      IF (info.size < 0) THEN
        Error.ID (t.name, "argument type must have fixed length");
      END;
      IF ArgByReference (t.tipe) THEN
        t.refTipe := RefType.New (Type.StripPacked (t.tipe), TRUE, NIL);
(* FIXME: Most uses of t.tipe need to be StripPacked. *)
        t.refTipe := Type.Check (t.refTipe);
      END;
    END;
  END Check;

(* EXPORTED: *)
PROCEDURE ArgType (v: Value.T): Type.T =
  BEGIN
    TYPECASE Value.Base (v) OF
    | NULL => RETURN NIL;
    | T(t) => RETURN t.tipe;
    ELSE      RETURN NIL;
    END;
  END ArgType;

(* EXPORTED: *)
PROCEDURE UID (v: Value.T): INTEGER =
  BEGIN
    TYPECASE Value.Base (v) OF
    | NULL => RETURN 0;
    | T(t) => <*ASSERT t.uid # 0*> RETURN t.uid;
    ELSE      RETURN 0;
    END;
  END UID;

(* EXPORTED: *)
PROCEDURE IsImplicit (v: Value.T): BOOLEAN =
  BEGIN
    TYPECASE Value.Base (v) OF
    | NULL => RETURN FALSE;
    | T(t) => RETURN t.implicit;
    ELSE      RETURN FALSE;
    END;
  END IsImplicit;

(* Externally dispatched-to: *)
PROCEDURE SetGlobals (t: T) =
  (* The exception's descriptor is DescMSIR's, laid out by
     MSIRToM3CG or MSIRToLLVM, so it has no slot in the module's global
     data; only its uid is set here. *)
  BEGIN
    (* Type.SetGlobals (t.tipe); *)
    (* Type.SetGlobals (t.refTipe); *)
    IF (t.uid # 0) OR (t.external) THEN RETURN END;
    t.uid := M3FP.ToInt (M3FP.FromText (Value.GlobalName (t)));
  END SetGlobals;

(* Externally dispatched-to: what declaring t records -- its types' link
   notes and, for a local exception, its uid and its argument's
   indirect type for WebInfo; TRUE: its uses need a version stamp *)
PROCEDURE Declarer (t: T): BOOLEAN =
  BEGIN
    Type.Compile (t.tipe);
    Type.Compile (t.refTipe);
    IF NOT (t.external OR t.imported) THEN
      SetGlobals (t);
      IF (t.refTipe # NIL) THEN
        EVAL WebInfo.Indirect (Type.GlobalUID (t.tipe));
      END;
      Module.DeferDeclaration (NEW (DescDecl, exc := t));
    END;
    RETURN TRUE;
  END Declarer;

(* MSIR: what Declarer emits for a local exception: its descriptor *)
TYPE DescDecl = Module.Declaration OBJECT exc: T OVERRIDES emit := EmitDesc END;

PROCEDURE EmitDesc (d: DescDecl) =
  BEGIN
    EVAL DescMSIR (d.exc);
  END EmitDesc;

(* EXPORTED: *)
PROCEDURE DescMSIR (t: Value.T): MSIR.ExcDesc =
  VAR
    name  := Value.GlobalName (t, dots := FALSE, with_module := TRUE) & "_excptr";
    uid   := M3FP.ToInt (M3FP.FromText (Value.GlobalName (t)));
    argT  := ArgType (t);
    mt    : MSIR.T := NIL;
    byRef := FALSE;
  BEGIN
    IF MSIREmit.CurrentModule () = NIL THEN RETURN NIL END;
    IF argT # NIL THEN
      mt := MSIRType.Translate (argT);
      byRef := ArgByReference (argT);
    END;
    RETURN MSIRBuilder.ExcDesc (name, uid,
             Value.GlobalName (t, dots := TRUE, with_module := TRUE),
             mt, byRef, IsImplicit (t));
  END DescMSIR;

(* EXPORTED: *)
PROCEDURE AddFPSetTag (tt: Value.T;  VAR x: M3.FPInfo): CARDINAL =
  (* called for RAISES sets *)
  VAR t: T := Value.Base (tt);
  BEGIN
    M3Buf.PutChar (x.buf, '<');
    ValueRep.FPStart (t, x, "EXCEPT ", 0, global := TRUE);
    M3Buf.PutChar (x.buf, '>');
    RETURN ORD (t.tipe # NIL);
  END AddFPSetTag;

(* Externally dispatched-to: *)
PROCEDURE AddFPTag (t: T;  VAR x: M3.FPInfo): CARDINAL =
  BEGIN
    (* no offset: the exception has no slot in the module's global data *)
    ValueRep.FPStart (t, x, "EXCEPT ", 0, global := TRUE);
    RETURN ORD (t.tipe # NIL);
  END AddFPTag;

PROCEDURE FPType (t: T): Type.T =
  BEGIN
    RETURN t.tipe;
  END FPType;

BEGIN
END Exceptionz.
