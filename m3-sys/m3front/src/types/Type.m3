(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Type.m3                                               *)
(* Last Modified On Tue May 23 15:37:08 PDT 1995 by kalsow     *)
(*      Modified On Fri May 28 16:29:19 PDT 1993 by muller     *)

UNSAFE MODULE Type EXPORTS Type, TypeRep;

IMPORT CG, Error, Token, Scanner, NamedType, Word;
IMPORT ArrayType, PackedType, EnumType, ObjectType, RefType;
IMPORT ProcType, UserProc, RecordType, SetType, SubrangeType, OpaqueType;
IMPORT Value, Module, Host, TypeFP, TypeTbl, WCharr, Brand;
IMPORT Addr, Bool, Charr, Card, EReel, Int, LInt, LReel, Mutex, Null;
IMPORT ObjectRef, ObjectAdr, Reel, Reff, Textt, Target, TInt, TFloat;
IMPORT Text, M3RT, TipeMap, TipeDesc, ErrType, OpenArrayType, M3ID;
IMPORT RTIO, RTParams, MSIREmit;
IMPORT MSIR, MSIRBuilder, MSIRType;
FROM M3 IMPORT QID;

VAR debug := FALSE;

CONST
  NOT_CHECKED = -1;

REVEAL
  Assumption = UNTRACED BRANDED "Type.Assumption" REF AssumptionRec;

TYPE
  AssumptionRec = RECORD
    prev : Assumption;
    a, b : T;
  END;

REVEAL
  ModuleInfo = BRANDED "Type.ModuleInfo" REF RECORD
    module_types   : T         := NIL;
    full_cells     : CellInfo  := NIL;
    cell_ptrs      : CellPtr   := NIL;
    next_to_set    : T         := NIL;
    module         : Module.T  := NIL;
    in_order       : BOOLEAN   := FALSE;
  END;

TYPE
  CellInfo = BRANDED "Type.CellInfo" REF RECORD
    next     : CellInfo  := NIL;
    type     : T         := NIL;
    unit     : Module.T  := NIL;
    offset   : INTEGER   := 0;
  END;

TYPE
  CellPtr = REF RECORD
    next   : CellPtr := NIL;
    type   : T       := NIL;
    offset : INTEGER := 0;
  END;

VAR compile_started : BOOLEAN    := FALSE;
VAR cur             : ModuleInfo := NIL;
VAR compiled        : TypeTbl.T  := NIL;  (* type -> BOOLEAN *)
VAR visible_cells   : TypeTbl.T  := NIL;  (* type -> CellInfo *)
VAR foreign_cells   : TypeTbl.T  := NIL;
  (* The cells visible_cells starts from (predefined, and imported units'
     full cells); unlike visible_cells it lasts until the next module. *)
VAR visible_types   : TypeTbl.T  := NIL;  (* type -> BOOLEAN *)

(************************************************************************)

(*EXPORTED*)
PROCEDURE Initialize () =
  BEGIN
    UserProc.Initialize ();
  END Initialize;

(*EXPORTED*)
PROCEDURE Reset () =
  BEGIN
    recursionDepth  := 0;
    compile_started := FALSE;
    cur             := NIL;
    TypeTbl.Reset (compiled);
    TypeTbl.Reset (visible_cells);
    TypeTbl.Reset (foreign_cells);
    TypeTbl.Reset (visible_types);
  END Reset;

(************************************************************************)

(*EXPORTED*)
PROCEDURE Parse (): T =
  TYPE TK = Token.T;
  VAR t: T;
      case := "";
  BEGIN
    CASE Scanner.cur.token OF
    | TK.tIDENT     => case := "NamedType"; t := NamedType.Parse ();
    | TK.tARRAY     => case := "ArrayType"; t := ArrayType.Parse ();
    | TK.tBITS      => case := "PackedType"; t := PackedType.Parse ();
    | TK.tBRANDED   => case := "RefType"; t := RefType.Parse ();
    | TK.tLBRACE    => case := "EnumType"; t := EnumType.Parse ();
    | TK.tUNTRACED  => case := "RefType"; t := RefType.Parse ();
    | TK.tOBJECT    => case := "ObjectType"; t := ObjectType.Parse (NIL, TRUE, NIL);
    | TK.tCALLCONV  => case := "ProcType1"; t := ProcType.Parse ();
    | TK.tPROCEDURE => case := "ProcType2"; t := ProcType.Parse ();
    | TK.tRECORD    => case := "RecordType"; t := RecordType.Parse ();
    | TK.tREF       => case := "RefType"; t := RefType.Parse ();
    | TK.tSET       => case := "SetType"; t := SetType.Parse ();
    | TK.tLBRACKET  => case := "SubrangeType"; t := SubrangeType.Parse ();
    | TK.tLPAREN =>
        case := "(";
        Scanner.GetToken (); (* ( *)
        t := Parse ();
        Scanner.Match (TK.tRPAREN);
        IF (Scanner.cur.token = TK.tBRANDED) THEN
          case := "(branded";
          t := ObjectType.Parse (t, FALSE, Brand.Parse ());
        ELSIF (Scanner.cur.token = TK.tOBJECT) THEN
          case := "(object";
          t := ObjectType.Parse (t, FALSE, NIL);
        END;
    ELSE
        Scanner.Fail ("bad type expression");
        t := NIL;
    END;
    IF debug THEN
      RTIO.PutText ("Type.Parse ");
      RTIO.PutText (case);
      RTIO.PutText (" ");
      RTIO.PutRef (t);
      RTIO.PutText ("\n");
      RTIO.Flush ();
    END;
    RETURN t;
  END Parse;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE Init (t: T;  c: Class) =
  BEGIN
    t.origin     := Scanner.offset;
    t.info.class := c;
    t.uid        := NO_UID;
    t.scc_id     := NO_SCC;
    t.rep_id     := NO_UID;
    t.checkDepth := NOT_CHECKED;
    t.checked    := FALSE;
    t.errored    := FALSE;
    t.next       := cur.module_types;   cur.module_types := t;
    t.info.lazyAligned := FALSE;
  END Init;

(*EXPORTED*)
PROCEDURE SetModule (new: ModuleInfo): ModuleInfo =
  VAR old := cur;
  BEGIN
    IF (new = NIL) THEN new := NEW (ModuleInfo) END;
    cur := new;
    RETURN old;
  END SetModule;

PROCEDURE Reorder () =
  VAR a, b, c: T;
  BEGIN
    IF cur.in_order THEN RETURN END;
    a := cur.module_types;
    b := NIL;
    WHILE (a # NIL) DO
      c := a.next;
      a.next := b;
      b := a;
      a := c;
    END;
    cur.module_types := b;
    cur.in_order := TRUE;
  END Reorder;

(************************************************************************)

(*EXPORTED*)
PROCEDURE Check (t: T): T =
  (* ensure that 't' is checked and return the underlying constructed type *)
  VAR save_offset, save_depth: INTEGER;
  BEGIN
    IF (t = NIL) THEN t := ErrType.T END;
    IF (NOT t.checked) THEN
      IF (t.checkDepth = recursionDepth) THEN
        IllegalRecursion (t);
        RETURN ErrType.T;
      ELSE
        (* this node is not currently being checked at the current depth *)
        save_offset := Scanner.offset;
        save_depth := t.checkDepth;
        Scanner.offset := t.origin;
        t.checkDepth := recursionDepth;
        t.check ();
        Scanner.offset := save_offset;
        t.checkDepth := save_depth;
        t.checked := TRUE;
      END;
    END;
    RETURN Strip (t);
  END Check;

(*EXPORTED*)
PROCEDURE CheckInfo (t: T;  VAR x: Info): T =
  VAR u := Check (t);
  BEGIN
    x := u.info;
    RETURN u;
  END CheckInfo;

PROCEDURE Typename (t: T; VAR typename: M3ID.T) =
BEGIN
  typename := t.info.name;
END Typename;

(************************************************************************)

(*EXPORTED*)
PROCEDURE StraddleFreeScalars
  (t: T;  offs: INTEGER; IsEltOrField: BOOLEAN): BOOLEAN =
(* Returns TRUE iff no scalars within a value of type 't', located at
   a bit offset of 'offs' from a word boundary, cross word boundaries.  *)
  BEGIN
    IF t = NIL THEN RETURN TRUE END;
    RETURN t.no_straddle (offs, IsEltOrField);
  END StraddleFreeScalars;

(* internal to Strip *)
(* Remove typenames. *)
PROCEDURE StripOne (VAR u: T): BOOLEAN =
  BEGIN
    IF (u.info.class # Class.Named) THEN RETURN TRUE END;
    u := NamedType.Strip (u);
    RETURN FALSE;
  END StripOne;

(*EXPORTED*)
(* Remove typenames. *)
PROCEDURE Strip (t: T): T =
  VAR u := t;  v := t;
  BEGIN
    IF (u = NIL) THEN RETURN NIL END;
    LOOP
      (* If there is a cycle, then advancing one at a time
       * and two at a time will eventually make them equal.
       *)
      IF StripOne (u) THEN RETURN u END;
      IF StripOne (v) OR StripOne (v) THEN RETURN v END;
      IF (u = v) THEN IllegalRecursion (t); RETURN ErrType.T END;
    END;
  END Strip;

(* internal to StripPacked *)
(* Remove typenames and packing. *)
PROCEDURE StripPackedOne (VAR u: T): BOOLEAN =
  BEGIN
    CASE u.info.class OF
    | Class.Named     => u := NamedType.Strip (u);
    | Class.Packed    => u := PackedType.Base (u);
    ELSE                 RETURN TRUE;
    END;
    RETURN FALSE;
  END StripPackedOne;

(*EXPORTED*)
(* Remove typenames and packing. *)
PROCEDURE StripPacked (t: T): T =
  VAR u := t;  v := t;
  BEGIN
    IF (u = NIL) THEN RETURN NIL END;
    LOOP
      (* If there is a cycle, then advancing one at a time
       * and two at a time will eventually make them equal.
       *)
      IF StripPackedOne (u) THEN RETURN u; END;
      IF StripPackedOne (v) OR StripPackedOne (v) THEN RETURN v; END;
      IF (u = v) THEN IllegalRecursion (t); RETURN ErrType.T END;
    END;
  END StripPacked;

(* internal to Base *)
(* Remove typenames and packing and subrange. *)
PROCEDURE BaseOne (VAR u: T): BOOLEAN =
  BEGIN
    CASE u.info.class OF
    | Class.Named     => u := NamedType.Strip (u);
    | Class.Packed    => u := PackedType.Base (u);
    | Class.Subrange  => u := SubrangeType.Base (u);
    ELSE                 RETURN TRUE;
    END;
    RETURN FALSE;
  END BaseOne;

(*EXPORTED*)
(* Remove typenames and packing and subrange. *)
PROCEDURE Base (t: T): T =
  VAR u := t;  v := t;
  BEGIN
    IF (u = NIL) THEN RETURN NIL END;
    LOOP
      (* If there is a cycle, then advancing one at a time
       * and two at a time will eventually make them equal.
       *)
      IF BaseOne (u) THEN RETURN u; END;
      IF BaseOne (v) OR BaseOne (v) THEN RETURN v; END;
      IF (u = v) THEN IllegalRecursion (t); RETURN ErrType.T END;
    END;
  END Base;

(*EXPORTED*)
PROCEDURE CGType (t: T;  in_memory: BOOLEAN): CG.Type =
  BEGIN
    t := Check (t);
    IF (in_memory)
      THEN RETURN t.info.mem_type;
      ELSE RETURN t.info.stk_type;
    END;
  END CGType;

(*EXPORTED*)
PROCEDURE IsStructured (t: T): BOOLEAN =
(* Always represented as an address on the CG stack (record, array, or large set) *)
(* PRE: t need not be checked. *) 
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    CASE Check(t).info.class OF
    | Class.Named,
      Class.Packed    => RETURN IsStructured (Base (t));
    | Class.Record,
      Class.Array,
      Class.OpenArray => RETURN TRUE;
    | Class.Set       => RETURN (t.info.size > Target.Word.size);
    ELSE                 RETURN FALSE;
    END;
  END IsStructured;

(*EXPORTED*)
PROCEDURE LoadScalar (t: T) =
  BEGIN
    t := Check (t);
    CASE t.info.class OF
    | Class.Integer, Class.Longint, Class.Real, Class.Longreal, Class.Extended,
      Class.Enum, Class.Object, Class.Opaque, Class.Procedure,
      Class.Ref, Class.Subrange =>
        CG.Load_indirect (t.info.stk_type, 0, t.info.size, t.info.alignment);
    | Class.Packed =>
        IF NOT IsStructured (t) THEN
          CG.Load_indirect (t.info.stk_type, 0, t.info.size, t.info.alignment);
        END;
    | Class.Set =>
        IF (t.info.size <= Target.Integer.size) THEN
          CG.Load_indirect (t.info.stk_type, 0, t.info.size, t.info.alignment);
        END;
    | Class.Error, Class.Named, Class.Array, Class.OpenArray, Class.Record =>
        (* skip -- either it's structured or it's an error *)
    END;
  END LoadScalar;

(*EXPORTED*)
PROCEDURE IsLazyAligned (t: T): BOOLEAN =
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    RETURN t.info.lazyAligned;
  END IsLazyAligned;

(*EXPORTED*)
PROCEDURE SetLazyAlignment (t: T; on: BOOLEAN) =
  BEGIN
    IF t # NIL THEN
      t.info.lazyAligned := on;
    END;
  END SetLazyAlignment;

(*EXPORTED*)
PROCEDURE BeginSetGlobals () =
  BEGIN
    Reorder ();
    cur.next_to_set := cur.module_types;
    cur.module := Module.Current ();
    TypeTbl.Reset (visible_cells);
    TypeTbl.Reset (foreign_cells);
    InitPredefinedCells ();
    Module.VisitImports (NoteCells);
  END BeginSetGlobals;

PROCEDURE NoteCells (m: Module.T) =
  VAR
    mi := Module.GetTypeInfo (m);
    c  := mi.full_cells;
  BEGIN
    WHILE (c # NIL) DO
      EVAL TypeTbl.Put (visible_cells, c.type, c);
      EVAL TypeTbl.Put (foreign_cells, c.type, c);
      c := c.next;
    END;
  END NoteCells;

(*EXPORTED*)
PROCEDURE SetGlobals (origin: INTEGER) =
  VAR t := cur.next_to_set;  u: T;
  BEGIN
    WHILE (t # NIL) AND (t.origin <= origin) DO
      u := Check (t);
      IF (u.info.class = Class.Ref) OR (u.info.class = Class.Object) THEN
        IF (TypeTbl.Get (visible_cells, u) = NIL) THEN
          AddCell (u);
        END;
      END;
      t := t.next;
    END;
    cur.next_to_set := t;
    IF (t = NIL) THEN (*done*) TypeTbl.Reset (visible_cells);
    END;
  END SetGlobals;

PROCEDURE InitPredefinedCells () =
  BEGIN
    EVAL TypeTbl.Put (visible_cells, Check(Null.T),      Null.T);
    EVAL TypeTbl.Put (foreign_cells, Check(Null.T),      Null.T);
    EVAL TypeTbl.Put (visible_cells, Check(Addr.T),      Addr.T);
    EVAL TypeTbl.Put (foreign_cells, Check(Addr.T),      Addr.T);
    EVAL TypeTbl.Put (visible_cells, Check(Reff.T),      Reff.T);
    EVAL TypeTbl.Put (foreign_cells, Check(Reff.T),      Reff.T);
    EVAL TypeTbl.Put (visible_cells, Check(ObjectRef.T), ObjectRef.T);
    EVAL TypeTbl.Put (foreign_cells, Check(ObjectRef.T), ObjectRef.T);
    EVAL TypeTbl.Put (visible_cells, Check(ObjectAdr.T), ObjectAdr.T);
    EVAL TypeTbl.Put (foreign_cells, Check(ObjectAdr.T), ObjectAdr.T);
    (********** opaque types don't have typecells ************
    EVAL TypeTbl.Put (visible_cells, Check(Textt.T),     Textt.T);
    EVAL TypeTbl.Put (visible_cells, Check(Mutex.T),     Mutex.T);
    **********************************************************)
  END InitPredefinedCells;

(*EXPORTED*)
PROCEDURE OwnsCell (t: T): BOOLEAN =
  VAR c := cur.full_cells;
  BEGIN
    t := Strip (Check (t));
    WHILE (c # NIL) DO
      IF (c.type = t) THEN RETURN TRUE END;
      c := c.next;
    END;
    RETURN FALSE;
  END OwnsCell;

(*EXPORTED*)
PROCEDURE IsForeignCell (t: T): BOOLEAN =
  BEGIN
    RETURN TypeTbl.Get (foreign_cells, Check (t)) # NIL;
  END IsForeignCell;

(*EXPORTED*)
PROCEDURE AddCell (t: T) =
  VAR c := NEW (CellInfo);  size := M3RT.TC_SIZE;  u: T;
  BEGIN
    t := Strip (t);
    IF (t.info.class = Class.Object) THEN
      size := M3RT.OTC_SIZE;
    ELSIF RefType.Split (t, u) AND OpenArrayType.Is (u) THEN
      size := M3RT.ATC_SIZE;
    END;
    c.next   := cur.full_cells;  cur.full_cells := c;
    c.type   := t;
    c.unit   := cur.module;
    c.offset := Module.Allocate (size, Target.Address.align, FALSE, "typecell");
    EVAL TypeTbl.Put (visible_cells, t, c);
  END AddCell;

(*EXPORTED*)
PROCEDURE IsOrdinal (t: T): BOOLEAN =
  VAR u := StripPacked (Check (t));  c := u.info.class;
  BEGIN
    RETURN (c = Class.Integer) OR (c = Class.Longint) OR (c = Class.Subrange)
           OR (c = Class.Enum) OR (c = Class.Error);
  END IsOrdinal;

(*EXPORTED*)
PROCEDURE Number (t: T): Target.Int =
  VAR
    u := StripPacked (Check (t));
    c := u.info.class;
    b: BOOLEAN;
    min, max, tmp: Target.Int;
  BEGIN
    IF (c = Class.Subrange) THEN
      b := SubrangeType.Split (u, min, max);  <*ASSERT b*>
    ELSIF (c = Class.Enum) THEN
      b := TInt.FromInt (EnumType.NumElts (u), max);  <*ASSERT b*>
      RETURN max;
    ELSIF (c = Class.Integer) THEN
      min := Target.Integer.min;
      max := Target.Integer.max;
    ELSIF (c = Class.Longint) THEN
      min := Target.Longint.min;
      max := Target.Longint.max;
    ELSIF (c = Class.Error) THEN
      RETURN TInt.Zero;
    ELSE
      Error.Msg ("INTERNAL ERROR: Type.Number applied to a non-ordinal type");
      <*ASSERT FALSE*>
    END;
    IF TInt.Subtract (max, min, tmp)
      AND TInt.Add (tmp, TInt.One, max)
      AND NOT TInt.LT (max, Target.Integer.min)
      AND NOT TInt.LT (Target.Integer.max, max) THEN
      RETURN max;
    END;
    Error.Msg ("type has too many elements");
    RETURN Target.Integer.max;
  END Number;

(*EXPORTED*)
PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int): BOOLEAN =
  VAR u := StripPacked (Check (t));  c := u.info.class;  b: BOOLEAN;
  BEGIN
    IF (c = Class.Subrange) THEN
      b := SubrangeType.Split (u, min, max);  <*ASSERT b*>
      RETURN TRUE;
    ELSIF (c = Class.Enum) THEN
      b := TInt.FromInt (EnumType.NumElts (u), min);  <*ASSERT b*>
      b := TInt.Subtract (min, TInt.One, max);   <*ASSERT b*>
      min := TInt.Zero;
      RETURN TRUE;
    ELSIF (c = Class.Integer) THEN
      min := Target.Integer.min;
      max := Target.Integer.max;
      RETURN TRUE;
    ELSIF (c = Class.Longint) THEN
      min := Target.Longint.min;
      max := Target.Longint.max;
      RETURN TRUE;
    ELSE
      min := TInt.Zero;
      max := TInt.MOne;
      RETURN FALSE;
    END;
  END GetBounds;

PROCEDURE IllegalRecursion (t: T) =
  VAR name: QID;  v: Value.T;
  BEGIN
    IF (t.errored) THEN
      (* don't reissue the error message *)
    ELSIF NamedType.SplitV (t, v) THEN
      Value.IllegalRecursion (v);
    ELSIF NamedType.Split (t, name) THEN
      Error.QID (name, "illegal recursive type declaration");
    ELSE
      Error.Msg ("illegal recursive type declaration");
    END;
    t.errored := TRUE;
  END IllegalRecursion;

(************************************************************************)

(*EXPORTED*)
PROCEDURE IsEqual (a, b: T;  x: Assumption): BOOLEAN =
  (* Considers ErrType.T to be equal to any type. *)
  VAR assume: AssumptionRec;  y: Assumption;  ac, bc: Class;
  BEGIN
    IF (a = NIL) OR (b = NIL) THEN RETURN FALSE END;
    IF (a = b) (*** OR (a = NIL) OR (b = NIL) ***) THEN RETURN TRUE END;

    a := Strip (a);
    b := Strip (b);
    ac := a.info.class;  bc := b.info.class;
    IF (a = b) THEN RETURN TRUE END;
    IF (ac = Class.Error) OR (bc = Class.Error) THEN RETURN TRUE END; (*Reduce error cascade.*)
    IF (ac # bc) THEN RETURN FALSE END;

    (* try their id's first *)
    IF (a.uid # NO_UID) AND (b.uid # NO_UID) THEN RETURN (a.uid = b.uid) END;
    
    (* at this point, both types have the same class, but one or both
       of them is unchecked *)

    (* search the existing list of assumptions *)
    y := x;
    WHILE (y # NIL) DO
      IF (y.a = a) THEN
        IF (y.b = b) THEN RETURN TRUE END;
      ELSIF (y.a = b) THEN
        IF (y.b = a) THEN RETURN TRUE END;
      END;
      y := y.prev;
    END;

    (* add a new assumption *)
    assume.prev := x;
    assume.a := a;
    assume.b := b;
    y := LOOPHOLE (ADR (assume), Assumption);
    (* Pretty edgy:  Building a linked list whose nodes are instances of
       local variable 'assume' of procedures on the call chain! *)

    IF NOT a.isEqual (b, y) THEN RETURN FALSE END;

    IF (x = NIL) THEN
      (* with no assumptions we now know that the types are equal... *)
      IF (a.uid = NO_UID) THEN a.fp := b.fp;  a.uid := b.uid END;
      IF (b.uid = NO_UID) THEN b.fp := a.fp;  b.uid := a.uid END;
    END;

    RETURN TRUE;
  END IsEqual;

(************************************************************************)

(*EXPORTED*)
PROCEDURE IsSubtype (a, b: T): BOOLEAN =
  BEGIN
    IF (a = NIL) OR (b = NIL) THEN RETURN FALSE END;
    IF (a = b) (*** OR (a = NIL) OR (b = NIL) ***) THEN RETURN TRUE END;

    a := Strip (a);
    b := Strip (b);
    IF (a.info.class = Class.Error) OR (b.info.class = Class.Error) THEN RETURN TRUE END; (*Reduce error cascade.*)
    a := StripPacked (a);
    b := StripPacked (b);

    (* try their id's first *)
    IF (a.uid = NO_UID) OR (b.uid = NO_UID) THEN
      IF IsEqual (a, b, NIL) THEN RETURN TRUE END;
    ELSIF (a.uid = b.uid) THEN
      RETURN TRUE;
    END;

    (* I give up, call the methods. *)
    RETURN a.isSubtype (b) OR OpaqueType.IsSubtype (a, b);
  END IsSubtype;

PROCEDURE IsCharacterType (t: T): BOOLEAN =
  BEGIN
    RETURN IsEqual(t, Charr.T, NIL) OR IsEqual(t, WCharr.T, NIL); 
  END IsCharacterType; 

(*EXPORTED*)
PROCEDURE IsAssignable (a, b: T): BOOLEAN =
  VAR i, e: T;  min_a, max_a, min_b, max_b, min, max: Target.Int;
  VAR base_a, base_b: T; 
  BEGIN
    IF IsEqual (a, b, NIL) OR IsSubtype (b, a) THEN
      RETURN TRUE;
    ELSIF IsOrdinal (a) THEN
      (* ordinal types:  OK if there is a common supertype
         and they have at least one member in common. *)
      base_a := Base(a); 
      base_b := Base(b); 
      IF (IsEqual (base_a, base_b, NIL) 
          OR (IsCharacterType (base_a) AND IsCharacterType(base_b))  
         )
         AND GetBounds (a, min_a, max_a)
         AND GetBounds (b, min_b, max_b) THEN
        (* check for a non-empty intersection *)
        min := min_a;  IF TInt.LT (min, min_b) THEN min := min_b; END;
        max := max_a;  IF TInt.LT (max_b, max) THEN max := max_b; END;
        RETURN TInt.LE (min, max);
      ELSE
        RETURN FALSE;
      END;
    ELSIF IsSubtype (a, b) THEN
      (* may be ok, but must narrow rhs before doing the assignment *)
      RETURN IsSubtype (b, Reff.T)
          OR ArrayType.Split (b, i, e)
          OR (IsSubtype (b, Addr.T)
              AND (NOT Module.IsSafe() OR NOT IsEqual (b, Addr.T, NIL)));
    ELSE
      RETURN FALSE;
    END;
  END IsAssignable;

(************************************************************************)

(*EXPORTED*)
PROCEDURE GlobalUID (t: T): INTEGER =
  VAR u := Check (t);
  BEGIN
    IF (u.uid = NO_UID) THEN
      EVAL TypeFP.FromType (u);
    END;
    IF (t # NIL) AND (t.uid = NO_UID) THEN
      t.uid := u.uid;
      t.fp  := u.fp;
    END;
    RETURN u.uid;
  END GlobalUID;

(*EXPORTED*)
PROCEDURE Name (t: T): TEXT =
  CONST digits = ARRAY [0..15] OF CHAR { '0','1','2','3','4','5','6','7',
                                         '8','9','a','b','c','d','e','f' };
  VAR buf: ARRAY [0..9] OF CHAR;  h := GlobalUID (t);
  BEGIN
    buf [0] := '_';
    buf [1] := 't';
    FOR i := 9 TO 2 BY -1 DO
      buf [i] := digits [Word.Mod (h, 16)];  h := Word.Divide (h, 16);
    END;
    RETURN Text.FromChars (buf);
  END Name;

(************************************************************************)

(*EXPORTED*)
PROCEDURE CompileAll () =
  VAR t := cur.module_types;
  BEGIN
    WHILE (t # NIL) DO
      Compile (t);
      t := t.next;
    END;
  END CompileAll;

(*EXPORTED*)
PROCEDURE Compile (t: T) =
  VAR save: INTEGER;  u := Check (t);
  BEGIN
    IF (NOT compile_started) THEN InitCompilation () END;
    IF (TypeTbl.Put (compiled, u, u) # NIL) THEN RETURN END;
    save := Scanner.offset;
    Scanner.offset := t.origin;
    t.compile ();
    Scanner.offset := save;
    IF (TypeTbl.Get (visible_types, u) # NIL) THEN
      (* it's visible in one of our imports *)
      Host.env.note_type (GlobalUID (u), imported := TRUE);
    ELSIF Module.IsInterface () THEN
      Host.env.note_type (GlobalUID (t), imported := FALSE);
    END;
  END Compile;

PROCEDURE InitCompilation () =
  BEGIN
    compile_started := TRUE;
    TypeTbl.Reset (compiled);
    TypeTbl.Reset (visible_types);
    IF (Host.emitBuiltins) THEN RETURN END;
    Module.VisitImports (NoteTypes);
    EVAL TypeTbl.Put (compiled, Check(Addr.T),      Addr.T);
    EVAL TypeTbl.Put (compiled, Check(Bool.T),      Bool.T);
    EVAL TypeTbl.Put (compiled, Check(Charr.T),     Charr.T);
    EVAL TypeTbl.Put (compiled, Check(Card.T),      Card.T);
    EVAL TypeTbl.Put (compiled, Check(EReel.T),     EReel.T);
    EVAL TypeTbl.Put (compiled, Check(Int.T),       Int.T);
    EVAL TypeTbl.Put (compiled, Check(LInt.T),      LInt.T);
    EVAL TypeTbl.Put (compiled, Check(LReel.T),     LReel.T);
    EVAL TypeTbl.Put (compiled, Check(Mutex.T),     Mutex.T);
    EVAL TypeTbl.Put (compiled, Check(Null.T),      Null.T);
    EVAL TypeTbl.Put (compiled, Check(ObjectRef.T), ObjectRef.T);
    EVAL TypeTbl.Put (compiled, Check(ObjectAdr.T), ObjectAdr.T);
    EVAL TypeTbl.Put (compiled, Check(Reel.T),      Reel.T);
    EVAL TypeTbl.Put (compiled, Check(Reff.T),      Reff.T);
    EVAL TypeTbl.Put (compiled, Check(Textt.T),     Textt.T);
    EVAL TypeTbl.Put (compiled, Check(WCharr.T),    WCharr.T);
    EVAL TypeTbl.Put (compiled, Check(ErrType.T),   ErrType.T);
  END InitCompilation;

PROCEDURE NoteTypes (m: Module.T) =
  VAR
    mi := Module.GetTypeInfo (m);
    t  := mi.module_types;
  BEGIN
    WHILE (t # NIL) DO
      IF (t.info.class # Class.Named) THEN
        EVAL TypeTbl.Put (visible_types, t, t);
      END;
      t := t.next;
    END;
  END NoteTypes;

PROCEDURE AddCellPtr (t: T): CellPtr =
  VAR c := NEW (CellPtr);
  BEGIN
    c.next   := cur.cell_ptrs;  cur.cell_ptrs := c;
    c.type   := t;
    c.offset := Module.Allocate (2 * Target.Address.pack,
                                 Target.Address.align, FALSE, "typecell ptr");
    RETURN c;
  END AddCellPtr;

PROCEDURE FindCell (t: T): CellPtr =
  VAR c := cur.cell_ptrs;  u := Check (t);
  BEGIN
    LOOP
      IF (c = NIL) THEN RETURN AddCellPtr (u); END;
      IF IsEqual (c.type, u, NIL) THEN RETURN c; END;
      c := c.next;
    END;
  END FindCell;

(*EXPORTED*)
PROCEDURE LoadInfo (t: T;  offset: INTEGER;  addr: BOOLEAN := FALSE) =
  VAR
    c := FindCell (t);
    v := Module.GlobalData (FALSE);
  BEGIN
    IF (offset < 0) THEN
      <*ASSERT NOT addr*>
      CG.Load_addr (v, c.offset, M3RT.TC_ALIGN);
    ELSIF (offset = M3RT.TC_typecode) THEN
      CG.Load_int (Target.Integer.cg_type, v, c.offset + Target.Address.pack);
    ELSE
      CG.Load_addr (v, c.offset, M3RT.TC_ALIGN);
      IF (addr) THEN
        CG.Load_indirect (CG.Type.Addr, offset, Target.Address.size);
        CG.Boost_addr_alignment (Target.Address.align);
      ELSE
        CG.Load_indirect (Target.Integer.cg_type, offset, Target.Integer.size);
      END;
    END;
  END LoadInfo;

(*EXPORTED*)
PROCEDURE InitCost (t: T;  ifZeroed: BOOLEAN): INTEGER =
  BEGIN
    RETURN Check (t).initCost (ifZeroed);
  END InitCost;

(*EXPORTED*)
PROCEDURE GenMap (t: T;  offset, size: INTEGER;  refs_only: BOOLEAN) =
  VAR u := Check (t);  nat_sz := u.info.size;
  BEGIN
    IF (size < 0) THEN size := nat_sz END;
    IF (refs_only) AND (NOT u.info.isTraced) THEN RETURN END;
    u.mapper (offset, MIN (size, nat_sz), refs_only);
  END GenMap;

(*EXPORTED*)
PROCEDURE GenDesc (t: T) =
  BEGIN
    Check (t).gen_desc ();
  END GenDesc;

(*EXPORTED*)
PROCEDURE GenTag (t: T;  tag: TEXT;  offset: INTEGER) =
  BEGIN
    (** CG.Gen_location (t.origin); **)
    CG.Comment (offset, FALSE, tag, Name (t));
  END GenTag;

(*EXPORTED*)
PROCEDURE LinkName (t: T;  tag: TEXT): TEXT =
  CONST Insert = ARRAY BOOLEAN OF TEXT { "_M3", "_I3" };
  BEGIN
    RETURN M3ID.ToText (Module.Name (NIL))
         & Insert[Module.IsInterface ()] & Name (t) & tag;
  END LinkName;

(*EXPORTED*)
PROCEDURE GenCellsMSIR () =
  (* Walk cur.module_types directly (bypassing visible_cells dedup) and call
     InitTypecellMSIR for every OBJECT/REF type declared in this module that
     does NOT yet have a TypeDesc registered.  This ensures the TypeDesc
     appears in the module .ll even when the interface compilation phase
     already registered the type (visible_cells dedup then skips AddCell for
     the module, leaving full_cells empty and GenCells unable to emit it).
     Only fires when full_cells is empty (module was skipped by dedup); the
     GenCells() call later handles the normal case. *)
  VAR t    : T;
      u    : T;
      info : Info;
      m    : MSIR.Module;
      uid  : INTEGER;
      found: BOOLEAN;
  BEGIN
    IF NOT MSIREmit.IsEnabled() THEN RETURN END;
    IF cur.full_cells # NIL THEN RETURN END; (* GenCells handles it *)
    m := MSIREmit.CurrentModule();
    IF m = NIL THEN RETURN END;
    Reorder();
    t := cur.module_types;
    WHILE t # NIL DO
      u := Check(t);
      EVAL CheckInfo(u, info);
      IF (info.class = Class.Ref OR info.class = Class.Object)
         AND NOT IsForeignCell (u) THEN
        uid := GlobalUID(u);
        (* Check if a TypeDesc for this uid is already registered. *)
        found := FALSE;
        FOR i := 0 TO MSIR.ModuleTypeDescCount(m) - 1 DO
          IF MSIR.TypeDescUID(MSIR.ModuleTypeDesc(m, i)) = uid THEN
            found := TRUE; EXIT;
          END;
        END;
        IF NOT found THEN
          IF info.class = Class.Ref THEN
            RefType.InitTypecellMSIR(u);
          ELSE
            ObjectType.InitTypecellMSIR(u);
          END;
        END;
      END;
      t := t.next;
    END;
  END GenCellsMSIR;

PROCEDURE GenCells (): INTEGER =
  VAR cell := cur.full_cells;  prev := 0;
  BEGIN
    IF (cell = NIL) THEN RETURN -1; END;
    WHILE (cell # NIL) DO
      CG.Comment (cell.offset, FALSE, "typecell for ", Name (cell.type));
      IF (cell.type.info.class = Class.Ref) THEN
        RefType.InitTypecell     (cell.type, cell.offset, prev);
        RefType.InitTypecellMSIR (cell.type);
      ELSE
        ObjectType.InitTypecell     (cell.type, cell.offset, prev);
        (* The object-layout link note belongs to this step, not to either
           payload, so it is made once whichever payloads run (D29). *)
        ObjectType.NoteOffsets      (cell.type, cell.type);
        ObjectType.InitTypecellMSIR (cell.type);
      END;
      prev := cell.offset;
      cell := cell.next;
    END;
    RETURN prev;
  END GenCells;

(*EXPORTED*)
PROCEDURE GenCellPtrs (): INTEGER =
  VAR
    unit := Module.GlobalData (FALSE);
    cell := cur.cell_ptrs;
    prev := 0;
  BEGIN
    (* initialize the linked list of type cell pointers *)
    IF (cell = NIL) THEN RETURN -1; END;
    WHILE (cell # NIL) DO
      IF (prev # 0) THEN CG.Init_var (cell.offset, unit, prev, FALSE); END;
      CG.Init_intt (cell.offset + Target.Address.pack, Target.Integer.size,
                      GlobalUID (cell.type), FALSE);
      prev := cell.offset;
      cell := cell.next;
    END;
    RETURN prev;
  END GenCellPtrs;

(********************** variable initialization **************************)

(*EXPORTED*)
PROCEDURE InitValue (t: T;  zeroed: BOOLEAN) =
  VAR c1, c2: INTEGER;  tmp: CG.Val;
  BEGIN
    t := Check (t);

    c1 := InitCost (t, zeroed);
    IF (c1 = 0) THEN
      CG.Discard (CG.Type.Addr);
      RETURN;
    END;

    IF (NOT zeroed) THEN
      c2 := InitCost (t, TRUE);
      IF (c2 = 0) THEN
        (* all we need to do is zero it *)
        CG.Boost_addr_alignment (t.info.alignment);
        Zero (t);
        RETURN;
      ELSIF (c1 > 2 * c2) THEN
        (* it will pay to zero the variable first *)
        tmp := CG.Pop ();
        CG.Push (tmp);
        CG.Boost_addr_alignment (t.info.alignment);
        Zero (t);
        CG.Push (tmp);
        CG.Boost_addr_alignment (t.info.alignment);
        t.initValue (TRUE);
        CG.Free (tmp);
        RETURN;
      END;
    END;

    t.initValue (zeroed);
  END InitValue;

(*EXPORTED*)
PROCEDURE InitValueMSIR (t: T;  base: MSIR.Value;  bitOff: INTEGER;
                         zeroed: BOOLEAN) =
  (* Same cost logic as InitValue. *)
  VAR c1, c2: INTEGER;
  BEGIN
    IF base = NIL THEN RETURN END;
    t := Check (t);
    c1 := InitCost (t, zeroed);
    IF (c1 = 0) THEN RETURN END;
    IF (NOT zeroed) THEN
      c2 := InitCost (t, TRUE);
      IF (c2 = 0) THEN
        ZeroMSIR (t, base, bitOff);
        RETURN;
      ELSIF (c1 > 2 * c2) THEN
        ZeroMSIR (t, base, bitOff);
        t.initValueMSIR (base, bitOff, TRUE);
        RETURN;
      END;
    END;
    t.initValueMSIR (base, bitOff, zeroed);
  END InitValueMSIR;

PROCEDURE ScalarStorageMSIR (t: T): MSIR.T =
  (* The MSIR type a value of t is stored as, or NIL if t is not stored as a
     single scalar (aggregates, wide sets).  Integers use the storage width,
     which can be narrower than the computation type (BITS 8 FOR [0..255]). *)
  VAR mt := MSIRType.Translate (t);  size := t.info.size;
  BEGIN
    IF mt = NIL THEN RETURN NIL END;
    CASE MSIR.Kind (mt) OF
    | MSIR.TypeKind.I1, MSIR.TypeKind.I8, MSIR.TypeKind.I16,
      MSIR.TypeKind.I32, MSIR.TypeKind.I64, MSIR.TypeKind.W8,
      MSIR.TypeKind.W16, MSIR.TypeKind.W32, MSIR.TypeKind.W64 =>
        IF MSIR.BitWidth (mt) # size THEN RETURN MSIR.TI (size) END;
        RETURN mt;
    | MSIR.TypeKind.Enum =>
        (* An enumeration (or a subrange of one) is stored at its own size.
           Returning NIL here stored a default such as FIRST(M3CG.ZType) = 4
           as the i64 constant it was built as, 7 bytes past a 1-byte field. *)
        RETURN MSIR.TW (size);
    | MSIR.TypeKind.F32, MSIR.TypeKind.F64, MSIR.TypeKind.F128,
      MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot =>
        RETURN mt;
    ELSE
        RETURN NIL;
    END;
  END ScalarStorageMSIR;

PROCEDURE IsIntKind (k: MSIR.TypeKind): BOOLEAN =
  BEGIN
    RETURN k IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.I1, MSIR.TypeKind.I8, MSIR.TypeKind.I16,
             MSIR.TypeKind.I32, MSIR.TypeKind.I64, MSIR.TypeKind.W8,
             MSIR.TypeKind.W16, MSIR.TypeKind.W32, MSIR.TypeKind.W64 };
  END IsIntKind;

(*EXPORTED*)
PROCEDURE ZeroMSIR (t: T;  base: MSIR.Value;  bitOff: INTEGER) =
  VAR size: INTEGER;  st: MSIR.T;  ptr, z: MSIR.Value;  b: MSIR.Block;
  BEGIN
    IF base = NIL THEN RETURN END;
    t := Check (t);
    size := t.info.size;
    IF size <= 0 THEN RETURN END;
    IF bitOff MOD Target.Byte # 0 OR size MOD Target.Byte # 0 THEN
      VAR zero := MSIR.ConstInt (MSIR.TI (Target.Integer.size), 0);
          off := bitOff;  left := size;  w: INTEGER;
      BEGIN
        IF size <= Target.Integer.size THEN
          MSIRBuilder.InsertBitField (base, bitOff, size, zero);
          RETURN;
        END;
        (* more than a word: the bits up to the first whole byte, the
           whole bytes, and the bits after the last *)
        w := (-off) MOD Target.Byte;
        IF w > 0 THEN
          MSIRBuilder.InsertBitField (base, off, w, zero);
          INC (off, w);  DEC (left, w);
        END;
        IF left >= Target.Byte THEN
          b := MSIRBuilder.CurrentBlock ();
          IF b = NIL THEN RETURN END;
          MSIRBuilder.EmitZeroBytes (
            MSIRBuilder.BuildPtrByteOff (b, "", base, off DIV Target.Byte),
            left DIV Target.Byte);
          INC (off, (left DIV Target.Byte) * Target.Byte);
          left := left MOD Target.Byte;
        END;
        IF left > 0 THEN MSIRBuilder.InsertBitField (base, off, left, zero) END;
      END;
      RETURN;
    END;
    b := MSIRBuilder.CurrentBlock ();
    IF b = NIL THEN RETURN END;
    ptr := MSIRBuilder.BuildPtrByteOff (b, "", base, bitOff DIV Target.Byte);
    st := ScalarStorageMSIR (t);
    IF st # NIL THEN
      z := MSIR.ConstZero (st);
      IF z # NIL THEN
        MSIR.BuildStore (b, z, MSIR.RetypeValue (ptr, MSIR.TPtr (st)));
        RETURN;
      END;
    END;
    MSIRBuilder.EmitZeroBytes (ptr, size DIV Target.Byte);
  END ZeroMSIR;

(*EXPORTED*)
PROCEDURE StoreScalarMSIR (t: T;  base: MSIR.Value;  bitOff: INTEGER;
                           v: MSIR.Value) =
  VAR
    size : INTEGER;
    st, vt : MSIR.T;
    b    : MSIR.Block;
    min, max : Target.Int;
  BEGIN
    IF base = NIL OR v = NIL THEN RETURN END;
    t := Check (t);
    size := t.info.size;
    IF bitOff MOD Target.Byte # 0 OR size MOD Target.Byte # 0 THEN
      MSIRBuilder.InsertBitField (base, bitOff, size, v);
      RETURN;
    END;
    b  := MSIRBuilder.CurrentBlock ();
    IF b = NIL THEN RETURN END;
    vt := MSIR.ValueType (v);
    st := ScalarStorageMSIR (t);
    IF st = NIL THEN st := vt END;  (* wide set or aggregate value: as is *)
    IF MSIR.GetValueKind (v) = MSIR.ValueKind.ConstNil THEN
      v := MSIR.RetypeValue (v, st);
    ELSIF IsIntKind (MSIR.Kind (vt)) AND IsIntKind (MSIR.Kind (st))
          AND MSIR.BitWidth (vt) # MSIR.BitWidth (st) THEN
      IF MSIR.BitWidth (vt) > MSIR.BitWidth (st) THEN
        v := MSIR.BuildINarrow (b, "", v, st);
      ELSIF GetBounds (t, min, max) AND TInt.LT (min, TInt.Zero) THEN
        v := MSIR.BuildSExt (b, "", v, st);
      ELSE
        v := MSIR.BuildZExt (b, "", v, st);
      END;
    END;
    MSIR.BuildStore (b, v,
      MSIR.RetypeValue (
        MSIRBuilder.BuildPtrByteOff (b, "", base, bitOff DIV Target.Byte),
        MSIR.TPtr (st)));
  END StoreScalarMSIR;

(*EXPORTED*)
PROCEDURE Zero (full_t: T) =
  VAR
    u    := Check (full_t);
    t    := Base (u);
    size := u.info.size;
  BEGIN
    CASE t.info.class OF
    | Class.Integer, Class.Longint, Class.Subrange, Class.Enum =>
        CG.Load_integer (u.info.stk_type, TInt.Zero);
        CG.Store_indirect (u.info.stk_type, 0, size);
    | Class.Real =>
        CG.Load_float (TFloat.ZeroR);
        CG.Store_indirect (CG.Type.Reel, 0, size);
    | Class.Longreal =>
        CG.Load_float (TFloat.ZeroL);
        CG.Store_indirect (CG.Type.LReel, 0, size);
    | Class.Extended =>
        CG.Load_float (TFloat.ZeroX);
        CG.Store_indirect (CG.Type.XReel, 0, size);
    | Class.Opaque, Class.Ref, Class.Object, Class.Procedure =>
        CG.Load_nil ();
        CG.Store_indirect (CG.Type.Addr, 0, size);
    | Class.Set =>
        IF (size <= Target.Integer.size) THEN
          CG.Load_integer (Target.Integer.cg_type, TInt.Zero);
          CG.Store_indirect (Target.Integer.cg_type, 0, size);
        ELSIF (size <= 8 * Target.Integer.size) THEN
          ZeroWords (size);
        ELSE
          CG.Zero (size);
        END;
    ELSE
        IF (size <= 0) THEN
          CG.Discard (CG.Type.Addr);
        ELSIF (size <= 8 * Target.Integer.size)
          AND (t.info.alignment >= Target.Integer.align)
          AND (size MOD Target.Integer.align = 0) THEN
          ZeroWords (size);
        ELSE
          CG.Zero (size);
        END;
    END;
  END Zero;

PROCEDURE ZeroWords (size: INTEGER) =
  VAR lv := CG.Pop ();  offset := 0;
  BEGIN
    WHILE (size >= Target.Integer.size) DO
      CG.Push (lv);
      CG.Load_integer (Target.Integer.cg_type, TInt.Zero);
      CG.Store_indirect (Target.Integer.cg_type, offset, Target.Integer.size);
      INC (offset, Target.Integer.size);
      DEC (size, Target.Integer.size);
    END;
    CG.Free (lv);
  END ZeroWords;

(************************** default methods *******************************)

(*EXPORTED (TypeRep.i3) *)
PROCEDURE NeverEqual (a, b: TT;  <*UNUSED*> x: Assumption): BOOLEAN =
  BEGIN
    <* ASSERT a # b *>
    RETURN FALSE;
  END NeverEqual;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE NoSubtypes (<*UNUSED*> a, b: T): BOOLEAN =
  BEGIN
    (* a is not a subtype of any type b *)
    RETURN FALSE;
  END NoSubtypes;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE InitToZeros (t: T;  zeroed: BOOLEAN) =
  BEGIN
    IF NOT zeroed
      THEN Zero (t);
      ELSE CG.Discard (CG.Type.Addr);
    END;
  END InitToZeros;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE InitToZerosMSIR (t: T;  base: MSIR.Value;  bitOff: INTEGER;
                           zeroed: BOOLEAN) =
  BEGIN
    IF NOT zeroed THEN ZeroMSIR (t, base, bitOff) END;
  END InitToZerosMSIR;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE GenRefMap (t: T;  offset, size: INTEGER;  refs_only: BOOLEAN) =
  VAR u := Check (t);
  BEGIN
    <*ASSERT size = Target.Address.size*>
    IF u.info.isTraced THEN
      TipeMap.Add (offset, TipeMap.Op.Ref, 0);
    ELSIF (NOT refs_only) THEN
      TipeMap.Add (offset, TipeMap.Op.UntracedRef, 0);
    END;
  END GenRefMap;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE GenRefDesc (t: T) =
  TYPE  TT = TipeDesc.Op;
  CONST XX = ARRAY BOOLEAN OF TT { TT.UntracedRef, TT.Ref };
  VAR u := Check (t);
  BEGIN
    IF TipeDesc.AddO (XX [u.info.isTraced], u) THEN
      TipeDesc.AddU (GlobalUID (u));
    END;
  END GenRefDesc;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE ScalarNoStraddle
  (t: TT;  offset: INTEGER; <*UNUSED*> IsEltOrField: BOOLEAN): BOOLEAN =
(* To preclude word-boundary-straddle, this assumes t's size
   is no greater than its alignment. *) 
  VAR u := Check (t);
  BEGIN
    IF u.info.lazyAligned THEN
      RETURN (offset MOD 8 = 0);
    ELSE
      <* ASSERT u.info.size <= u.info.alignment *> 
      RETURN (offset MOD u.info.alignment = 0);
    END;
  END ScalarNoStraddle;

(*EXPORTED (TypeRep.i3) *)
PROCEDURE AddrNoStraddle
  (t: TT;  offset: INTEGER; <*UNUSED*> IsEltOrField: BOOLEAN): BOOLEAN =
  VAR u := Check (t);
  BEGIN
    IF u.info.lazyAligned THEN
      RETURN (offset MOD 8 = 0);
    ELSE
      RETURN (offset MOD Target.Address.align = 0);
    END;
  END AddrNoStraddle;

BEGIN
  debug := RTParams.IsPresent ("m3front-debug-type");
END Type.
