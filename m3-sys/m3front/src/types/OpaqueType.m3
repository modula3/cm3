(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: OpaqueType.m3                                         *)
(* Last modified on Tue May 23 15:25:09 PDT 1995 by kalsow     *)
(*      modified on Sun Feb 24 05:41:53 1991 by muller         *)

MODULE OpaqueType;

IMPORT M3, M3ID, M3CG, Type, TypeRep, Target, Reff, Error, Mutex;
IMPORT Revelation, Scope, M3Buf, Textt, Value, Host, MSIR, MSIREmit, MSIRType;
IMPORT WebInfo;

TYPE
  P = Type.T OBJECT
        declared   : Value.T;
        super      : Type.T (*RHS of <: *);
        id         : M3ID.T;
        isTraced   : BOOLEAN;
      OVERRIDES
        check      := Check;
        no_straddle:= TypeRep.AddrNoStraddle;
        isEqual    := EqualChk;
        isSubtype  := Subtyper;
        compile    := Compiler;
        initCost   := InitCoster;
        describeMSIR := DescribeMSIR;
        mapper     := TypeRep.GenRefMap;
        gen_desc   := TypeRep.GenRefDesc;
        fprint     := FPrinter;
      END;

PROCEDURE New (super: Type.T;  decl: Value.T): Type.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    TypeRep.Init (p, Type.Class.Opaque);
    p.super    := super;
    p.declared := decl;
    p.id       := M3ID.NoID;
    RETURN p;
  END New;

PROCEDURE Reduce (t: Type.T): P =
  BEGIN
    t := Type.Strip (t); (* StripPacked? *)
    IF (t = NIL) OR (t.info.class # Type.Class.Opaque) THEN RETURN NIL END;
    RETURN t;
  END Reduce;

PROCEDURE Is (t: Type.T): BOOLEAN =
  (* RHS of <: *)
  BEGIN
    RETURN (Reduce (t) # NIL);
  END Is;

PROCEDURE Super (t: Type.T): Type.T =
  VAR p := Reduce (t);
  BEGIN
    IF (p # NIL)
      THEN RETURN p.super;
      ELSE RETURN t;
    END;
  END Super;

PROCEDURE UID (t: Type.T): INTEGER =
  VAR p := Reduce (t);
  BEGIN
    IF (p = NIL) THEN RETURN M3ID.NoID END;
    IF (p.id = M3ID.NoID) THEN
      p.id := M3ID.Add (Value.GlobalName (p.declared));
    END;
    RETURN p.id;
  END UID;

PROCEDURE Check (p: P) =
  VAR info: Type.Info;
  BEGIN
    p.super := Type.CheckInfo (p.super, info);
    p.isTraced := info.isTraced;

    IF    (info.class # Type.Class.Opaque)
      AND (info.class # Type.Class.Ref)
      AND (info.class # Type.Class.Object) THEN
      IF (info.class # Type.Class.Error) THEN
        Error.Msg ("opaque super type must be a reference type");
      END;
      p.super := Reff.T;
    END;

    p.info.size      := Target.Address.size;
    p.info.min_size  := Target.Address.size;
    p.info.alignment := Target.Address.align;
    p.info.addr_align:= Target.Address.align;
      (* ^The revelations are not generally available in this compilation.
         One of them could require MaxAlign, which would exceed Address.align
         on a 32-bit target, but we can't assume that.*)
    p.info.mem_type  := M3CG.Type.Addr;
    p.info.stk_type  := M3CG.Type.Addr;
    p.info.class     := Type.Class.Opaque;
    p.info.isTraced  := info.isTraced;
    p.info.isEmpty   := FALSE;
    p.info.isSolid   := TRUE;
    p.info.hash      := -p.id; (* all opaque types are unique *)
  END Check;

PROCEDURE Compiler (p: P) =
  VAR self := Type.GlobalUID (p);  super := Type.GlobalUID (p.super);
  VAR typeId: M3ID.T; 
  BEGIN
    WebInfo.Declare_opaque (self, super);
    IF MSIREmit.IsEnabled () AND MSIREmit.CurrentModule () # NIL THEN
      MSIR.ModuleAddOpaque (MSIREmit.CurrentModule (), self, super);
    END;
    typeId := UID(p);  
    Host.env.note_opaque (self, super, typeId);
  END Compiler;

(* The opaque type in m's type table (O24): the MSIR object type its code
   uses where its revelation is visible here, or else an object type of
   its name alone, with no supertype and an unknown data offset. *)
PROCEDURE DescribeMSIR (p: P;  m: MSIR.Module) =
  VAR uid := Type.GlobalUID (p);  t := MSIRType.Translate (p);  name := "";
  BEGIN
    IF t # NIL AND MSIR.Kind (t) IN SET OF MSIR.TypeKind {MSIR.TypeKind.GcRef,
                                                          MSIR.TypeKind.Ptr} THEN
      t := MSIR.EltType (t);
    END;
    IF t = NIL OR MSIR.Kind (t) # MSIR.TypeKind.Object
       OR MSIR.TypeUID (t) # uid THEN
      IF p.declared # NIL THEN name := Value.GlobalName (p.declared) END;
      t := MSIRType.OpaqueObject (p, name);
    END;
    MSIR.ModuleAddType (m, t);
  END DescribeMSIR;

PROCEDURE EqualChk (<*UNUSED*> a: P;  <*UNUSED*> b: Type.T;
                    <*UNUSED*> x: Type.Assumption): BOOLEAN =
  BEGIN
    RETURN FALSE;
  END EqualChk;

PROCEDURE IsSubtype (a, b: Type.T): BOOLEAN =
  (* called if the normal subtype methods didn't prove a <: b. *)
  VAR p := Reduce (b);  t: Type.T;
  BEGIN
    IF (p = NIL) THEN RETURN FALSE END;
    t := Revelation.LookUp (p);
    IF (t = NIL) THEN RETURN FALSE END;
    t := Type.Check (t);
    RETURN Type.IsSubtype (a, t);
  END IsSubtype;

VAR Depth: CARDINAL := 0;
VAR StopDepth: INTEGER := LAST (INTEGER);
VAR bkpt: INTEGER := 0;
(*
VAR is: BOOLEAN;
*)

PROCEDURE Subtyper (a: P;  b: Type.T): BOOLEAN =
  VAR t: Type.T;  x: Revelation.TypeSet;
  BEGIN

INC(Depth);
IF Depth > StopDepth THEN
  bkpt := 9;
END;

    (* try a's declared super type *)
    IF Type.IsSubtype (a.super, b) THEN
      DEC (Depth);
      RETURN TRUE
    END;

    (***********************************************
    (* try for a full revelation *)
    t := Revelation.LookUp (a);
    IF (t # NIL) THEN
      t := Type.Check (t);
      is := Type.IsSubtype (t, b);
      DEC (Depth);
      RETURN is;
    END;
    *************************************************)

    (* finally, try all the visible revelations *)
    Revelation.LookUpAll (a, x);
    FOR i := 0 TO x.cnt-1 DO
      t := Type.Check (x.types[i]);
      IF Type.IsSubtype (t, b) THEN
        DEC (Depth);
        RETURN TRUE
      END;
    END;
    WHILE (x.others # NIL) DO
      t := Type.Check (x.others.type);
      IF Type.IsSubtype (t, b) THEN
        DEC (Depth);
        RETURN TRUE
      END;
      x.others := x.others.next;
    END;

  DEC (Depth);
  RETURN FALSE;
  END Subtyper;

PROCEDURE InitCoster (p: P; zeroed: BOOLEAN): INTEGER =
  BEGIN
    IF (p.isTraced) AND (NOT zeroed) THEN RETURN 1 ELSE RETURN 0 END;
  END InitCoster;

PROCEDURE FPrinter (p: P;  VAR x: M3.FPInfo) =
  VAR s: Scope.IDStack;
  BEGIN
    IF Type.IsEqual (p, Textt.T, NIL) THEN
      x.tag := "$text";
      x.n_nodes := 0;
    ELSIF Type.IsEqual (p, Mutex.T, NIL) THEN
      x.tag := "$mutex";
      x.n_nodes := 0;
    ELSE
      M3Buf.PutText (x.buf, "OPAQUE ");
      s.top := 0;
      Scope.NameToPrefix (p.declared, s, FALSE, TRUE);
      Scope.PutStack (x.buf, s);
      x.n_nodes := 1;
      x.nodes[0] := p.super;
    END;
  END FPrinter;

BEGIN
  Depth := 0;
  StopDepth := 20;
END OpaqueType.

