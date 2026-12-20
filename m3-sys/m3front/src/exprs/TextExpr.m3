(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TextExpr.m3                                           *)
(* Last modified on Fri Feb 24 16:47:35 PST 1995 by kalsow     *)
(*      modified on Sun Feb 24 04:07:17 1991 by muller         *)

MODULE TextExpr;

IMPORT M3, M3CG, Expr, ExprRep, M3String, Textt, M3Buf, Text;
IMPORT Target, M3WString, Word;
IMPORT MSIR, MSIRBuilder, MSIREmit;

TYPE
  P = Expr.T OBJECT
        value8    : M3String.T;
        value32   : M3WString.T;
        cgOffset  : INTEGER := 0;  (* Module.Allocate offset; 0 = not yet allocated *)
      OVERRIDES
        typeOf       := ExprRep.NoType;
        repTypeOf    := ExprRep.NoType;
        check        := ExprRep.NoCheck;
        need_addr    := ExprRep.NotAddressable;
        evaluate     := ExprRep.Self;
        isEqual      := EqCheck;
        getBounds    := ExprRep.NoBounds;
        isWritable   := ExprRep.IsNever;
        isDesignator := ExprRep.IsNever;
        isZeroes     := IsZeroes;
        genFPLiteral := GenFPLiteral;
        genLiteral := GenLiteral;
        note_write   := ExprRep.NotWritable;
        exprAlign    := ExprRep.ExprAddrAlign;
        compile          := Compile;
        compileLV := CompileLV;
      END;

(* NOTE! These UIDs have nothing to do with the UIDs that are hashes
         and used many places. *)

VAR nextUID  : INTEGER := 0;
TYPE LiteralTable = REF ARRAY OF P;
      (* literals[uid] is the representative TextExpr.T for the uid-th literal.
         The CG allocate offset is in literals[uid](P).cgOffset.
         Use Split8/Split32 on it to extract string content for MSIR. *)

VAR globalConstsCGVar : M3CG.Var  := NIL;
VAR literals : LiteralTable := NIL;
VAR methodListOffset : INTEGER := -1;
    (* ^Offset w/in global constant area of a list of addresses of
       TextLiteral.T's overrides of Text.T methods. *)

PROCEDURE Reset () =
  BEGIN
    nextUID := 0;
    globalConstsCGVar := NIL;
    methodListOffset := -1;
    (* literals := NIL; *)
    IF literals # NIL THEN
       FOR i := FIRST(literals^) TO LAST(literals^) DO literals[i] := NIL; END;
    END;
  END Reset;

PROCEDURE New8 (value: M3String.T): Expr.T =
  VAR p := NEW (P);
  BEGIN
    ExprRep.Init (p);
    p.value8  := value;
    p.value32 := NIL;
    p.type    := Textt.T;
    p.repType := Textt.T;
    p.checked := TRUE;
    RETURN p;
  END New8;

PROCEDURE New32 (value: M3WString.T): Expr.T =
  VAR p := NEW (P);
  BEGIN
    ExprRep.Init (p);
    p.value8  := NIL;
    p.value32 := value;
    p.type    := Textt.T;
    p.repType := Textt.T;
    p.checked := TRUE;
    RETURN p;
  END New32;

PROCEDURE EqCheck (a: P;  e: Expr.T;  <*UNUSED*> x: M3.EqAssumption): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(b) => RETURN (a.value8 = b.value8) AND (a.value32 = b.value32);
    ELSE      RETURN FALSE;
    END;
  END EqCheck;

PROCEDURE Split8 (e: Expr.T;  VAR value: M3String.T): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(p) => value := p.value8;  RETURN (p.value8 # NIL);
    ELSE      RETURN FALSE;
    END;
  END Split8;

PROCEDURE Split32 (e: Expr.T;  VAR value: M3WString.T): BOOLEAN =
  BEGIN
    TYPECASE e OF
    | NULL => RETURN FALSE;
    | P(p) => value := p.value32;  RETURN (p.value32 # NIL);
    ELSE      RETURN FALSE;
    END;
  END Split32;

PROCEDURE Cat (a, b: Expr.T;  VAR c: Expr.T): BOOLEAN =
  VAR sa, sb: M3String.T;  wa, wb: M3WString.T;
  BEGIN
    TYPECASE a OF
    | NULL => RETURN FALSE;
    | P(p) => sa := p.value8;  wa := p.value32;
    ELSE      RETURN FALSE;
    END;
    TYPECASE b OF
    | NULL => RETURN FALSE;
    | P(p) => sb := p.value8;  wb := p.value32;
    ELSE      RETURN FALSE;
    END;
    IF (sa # NIL) AND (sb # NIL) THEN
      c := New8 (M3String.Concat (sa, sb));
    ELSIF (wa # NIL) AND (wb # NIL) THEN
      c := New32 (M3WString.Concat (wa, wb));
    ELSIF (sa # NIL) THEN  (* wb # NIL *)
      c := New32 (M3WString.Concat (M3WString.Add (M3String.ToText (sa)), wb));
    ELSE (*wa # NIL  AND  sb # NIL*)
      c := New32 (M3WString.Concat (wa, M3WString.Add (M3String.ToText (sb))));
    END;
    RETURN TRUE;
  END Cat;

PROCEDURE IsZeroes (<*UNUSED*>p: P;  <*UNUSED*> lhs: BOOLEAN): BOOLEAN = 
  BEGIN
    RETURN FALSE;
  END IsZeroes;

PROCEDURE GenFPLiteral (p: P;  buf: M3Buf.T) =
  BEGIN
    IF (p.value8 # NIL) THEN
      M3Buf.PutText (buf, "TEXT8<");
      M3Buf.PutInt  (buf, M3String.Length (p.value8));
      M3Buf.PutChar (buf, ',');
      M3String.Put  (buf, p.value8);
      M3Buf.PutChar (buf, '>');
    ELSE
      M3Buf.PutText (buf, "TEXT16<");
      (* ^Even though the characters of a literal now could occupy 32 bits, 
         let's keep this string "TEXT16<", to avoid altering fingerprints and 
         undermining pickles written earlier. *) 
      M3Buf.PutInt  (buf, M3WString.Length (p.value32));
      M3Buf.PutChar (buf, ',');
      M3WString.PutLiteral (buf, p.value32);
      M3Buf.PutChar (buf, '>');
    END;
  END GenFPLiteral;

PROCEDURE GenLiteral (p: P;  <*UNUSED*> ft: MSIR.T): MSIR.Value =
(* Static/global-initializer constant.  This expr's Compile returns a pure
   ConstTextLit (no IR); use it, else NIL. *)
  VAR cv := Compile (p);
  BEGIN
    IF cv # NIL AND MSIR.GetValueKind (cv) = MSIR.ValueKind.ConstTextLit THEN RETURN cv END;
    RETURN NIL;
  END GenLiteral;

PROCEDURE Compile (p: P): MSIR.Value =
  VAR uid: INTEGER;  chars: TEXT;  cnt: INTEGER;
  BEGIN
    IF NOT MSIREmit.IsEnabled () THEN
      RETURN MSIR.ConstNil (MSIR.TGcRef (MSIR.TVoid ()));
    END;
    (* A text literal is a pure compile-time constant (it emits no
       instructions), so build it even outside a proc — const record
       initializers of module globals are captured when the unit's
       declarations are emitted (Variable.EmitGlobal), where InProc is
       FALSE.  It is registered in the MSIR module, which names its global
       @textlit_<uid>. *)
    IF MSIREmit.CurrentModule () = NIL THEN
      MSIRBuilder.Abandon ("text literal outside a unit");
      RETURN NIL;
    END;
    IF p.value8 # NIL THEN
      chars := M3String.ToText (p.value8);
      cnt   := M3String.Length (p.value8);
      uid   := MSIR.ModuleAddTextLit (MSIREmit.CurrentModule (), chars, cnt);
    ELSE
      cnt   := - M3WString.Length (p.value32);
      uid   := MSIR.ModuleAddTextLit (MSIREmit.CurrentModule (),
                                      WideBytes (p.value32), cnt);
      chars := M3WString.ToLiteral (p.value32);  (* for the printer *)
    END;
    RETURN MSIR.ConstTextLit (uid, chars, cnt);
  END Compile;

PROCEDURE WideBytes (s: M3WString.T): TEXT =
  (* each WIDECHAR of s as its bytes in the target's byte order, as the
     MSIR module's text literal table holds a wide literal (and as Brand's
     Image lays out a wide brand) *)
  VAR wlen       := M3WString.Length (s);
      wcharBytes := Target.WideCharSize () DIV Target.Char.size;
      bytes      := NEW (REF ARRAY OF CHAR, wlen * wcharBytes);
  BEGIN
    FOR k := 0 TO wlen - 1 DO
      VAR cp := M3WString.GetChar (s, k);
      BEGIN
        FOR b := 0 TO wcharBytes - 1 DO
          WITH c = VAL (Word.And (Word.RightShift (cp, b * 8), 16_FF), CHAR) DO
            IF Target.endian = Target.Endian.Big
              THEN bytes[k * wcharBytes + wcharBytes - 1 - b] := c;
              ELSE bytes[k * wcharBytes + b] := c;
            END;
          END;
        END;
      END;
    END;
    RETURN Text.FromChars (bytes^);
  END WideBytes;

PROCEDURE CompileLV (p: P;  <*UNUSED*> VAR container: MSIR.Value): MSIR.Value =
  (* A text literal has no addressable storage, but READONLY formal passing
     requires a pointer.  Spill the literal reference into a local alloca
     and return that address. *)
  VAR
    textVal : MSIR.Value;
    textT   : MSIR.T;
    slot    : MSIR.Value;
    b       : MSIR.Block;
  BEGIN
    IF NOT MSIREmit.IsEnabled () OR NOT MSIRBuilder.InProc () THEN
      RETURN NIL;
    END;
    textVal := Compile (p);
    IF textVal = NIL THEN RETURN NIL END;
    textT := MSIR.TGcRef (MSIR.TVoid ());
    b     := MSIRBuilder.CurrentBlock ();
    slot  := MSIR.BuildAlloca (b, "", textT);
    MSIR.BuildStore (b, textVal, slot);
    RETURN slot;
  END CompileLV;


BEGIN
END TextExpr.
