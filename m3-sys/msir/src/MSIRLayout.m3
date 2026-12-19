(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRLayout; the interface has the overview. *)

MODULE MSIRLayout;

IMPORT MSIR, RefSeq, TextRefTbl, M3RT, Target, Text, Fmt, TInt, TWord;
FROM MSIR IMPORT Op, TypeKind;

(*------------------------------------------------------------------ types *)

PROCEDURE IsInt (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND (MSIR.Kind (t) IN SET OF TypeKind {
             TypeKind.I1, TypeKind.I8, TypeKind.I16, TypeKind.I32,
             TypeKind.I64, TypeKind.W8, TypeKind.W16, TypeKind.W32,
             TypeKind.W64, TypeKind.Enum } OR IsOddInt (t));
  END IsInt;

(* An integer narrower than a word whose width is not 8, 16 or 32 (e.g. the
   i11 of a packed field); MSIR gives it kind IWide.  It is a word on the
   M3CG stack and its bytes in memory (Size), but has no memory type, so
   it is not loaded or stored directly. *)
PROCEDURE IsOddInt (t: MSIR.T): BOOLEAN =
  (* Wider than a word, an IWide is a multi-word set (IsWideSet); on a
     32-bit target that includes i33..i63, so an odd-width packed LONGINT
     field there is not supported. *)
  BEGIN
    RETURN t # NIL AND MSIR.Kind (t) = TypeKind.IWide
       AND MSIR.BitWidth (t) < 64 AND MSIR.BitWidth (t) <= Target.Word.size;
  END IsOddInt;

PROCEDURE IsPtr (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.Kind (t) IN SET OF TypeKind {
             TypeKind.Ptr, TypeKind.GcRef, TypeKind.GcSlot, TypeKind.Object };
  END IsPtr;

PROCEDURE IsFloat (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.IsFloat (MSIR.Kind (t));
  END IsFloat;

(* A set wider than a word: m3front types it as an integer iN and works on
   it with the set intrinsics (D19).  Here it is an aggregate of words,
   word-aligned as CG lays sets out, operated on by M3CG's set_* ops. *)
PROCEDURE IsWideSet (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN t # NIL AND MSIR.Kind (t) = TypeKind.IWide
       AND MSIR.BitWidth (t) > Target.Word.size;
  END IsWideSet;

PROCEDURE SetBytes (t: MSIR.T): INTEGER =
  BEGIN
    RETURN RoundUp (MSIR.BitWidth (t), Target.Word.size) DIV Target.Byte;
  END SetBytes;

(* Bit width of an integer type; i1 is 1. *)
PROCEDURE IntBits (t: MSIR.T): INTEGER =
  BEGIN
    IF MSIR.Kind (t) = TypeKind.Enum OR IsOddInt (t) THEN
      RETURN MSIR.BitWidth (t);
    END;
    CASE MSIR.Kind (t) OF
    | TypeKind.I1 => RETURN 1;
    | TypeKind.I8, TypeKind.W8 => RETURN 8;
    | TypeKind.I16, TypeKind.W16 => RETURN 16;
    | TypeKind.I32, TypeKind.W32 => RETURN 32;
    ELSE RETURN 64;
    END;
  END IntBits;

(* The bytes an odd-width integer (i24, i11, ...) occupies in memory. *)
PROCEDURE OddIntBytes (t: MSIR.T): INTEGER =
  BEGIN
    RETURN (IntBits (t) + 7) DIV 8;
  END OddIntBytes;

PROCEDURE Canon (READONLY v: Target.Int;  bits: INTEGER): Target.Int =
  VAR r, sign, p: Target.Int;
  BEGIN
    IF bits = 1 THEN TWord.And (v, TInt.One, r);  RETURN r END;
    IF bits = 64 THEN EVAL TInt.Extend (v, 8, r);  RETURN r END;
    IF bits > 64 THEN RETURN v END;
    EVAL TWord.Extract (v, 0, bits, r);
    EVAL TWord.Extract (v, bits - 1, 1, sign);
    IF NOT TInt.EQ (sign, TInt.Zero) THEN
      TWord.Shift (TInt.One, bits, p);
      EVAL TInt.Subtract (r, p, r);
    END;
    RETURN r;
  END Canon;

PROCEDURE WideWord (READONLY v: Target.Int;  k: INTEGER): Target.Int =
  VAR wb := Target.Integer.size;  r: Target.Int;
  BEGIN
    IF (k + 1) * wb <= 64 THEN
      EVAL TWord.Extract (v, k * wb, wb, r);
      RETURN Canon (r, wb);
    END;
    IF TInt.LT (v, TInt.Zero) THEN RETURN TInt.MOne END;
    RETURN TInt.Zero;
  END WideWord;

PROCEDURE OddIntShift (k, n: INTEGER): INTEGER =
  BEGIN
    IF Target.endian = Target.Endian.Big THEN RETURN (n - 1 - k) * 8 END;
    RETURN k * 8;
  END OddIntShift;

(* M3RT's layout constants are in bits. *)
PROCEDURE B (bits: INTEGER): INTEGER =
  BEGIN
    RETURN bits DIV Target.Byte;
  END B;

PROCEDURE RoundUp (n, a: INTEGER): INTEGER =
  BEGIN
    IF a <= 1 THEN RETURN n END;
    RETURN (n + a - 1) DIV a * a;
  END RoundUp;

(* The byte offset of field i of struct t: the natural layout MSIRToLLVM's
   struct types get from LLVM.  (MSIR.Field.offset is debug information,
   set only for structs translated from M3 records.) *)
PROCEDURE FieldOffset (t: MSIR.T;  i: INTEGER): INTEGER =
  VAR off := 0;  a, sz: INTEGER;
  BEGIN
    FOR k := 0 TO i DO
      sz := Size (MSIR.StructField (t, k).type, a);
      off := RoundUp (off, a);
      IF k < i THEN INC (off, sz) END;
    END;
    RETURN off;
  END FieldOffset;

(* Byte size and alignment of t, or -1 if unknown. *)
PROCEDURE Size (t: MSIR.T;  VAR align: INTEGER): INTEGER =
  VAR n, a, sz, end: INTEGER;  f: MSIR.Field;
  BEGIN
    align := 1;
    IF t = NIL THEN RETURN -1 END;
    IF IsPtr (t) THEN align := Target.Address.bytes; RETURN align END;
    IF IsFloat (t) THEN
      CASE MSIR.Kind (t) OF
      | TypeKind.F32 => align := 4;  RETURN 4;
      | TypeKind.F64 => align := Target.Longreal.align DIV Target.Byte;
                        RETURN 8;
      ELSE align := 16;  RETURN 16;
      END;
    END;
    IF IsWideSet (t) THEN align := Target.Word.bytes;  RETURN SetBytes (t) END;
    IF IsOddInt (t) THEN
      (* its bytes, at any byte: where M3 lays out a field BITS 24 FOR ...,
         and what LoadOddInt and StoreOddInt access (MSIRToLLVM gives a
         struct member of the type as [n x i8]) *)
      align := 1;
      RETURN OddIntBytes (t);
    END;
    IF IsInt (t) THEN
      IF IntBits (t) = 64 THEN
        align := Target.Longint.align DIV Target.Byte;  (* 4 on I386 *)
        RETURN 8;
      END;
      align := MAX (1, IntBits (t) DIV 8);
      RETURN align;
    END;
    CASE MSIR.Kind (t) OF
    | TypeKind.FixedArray =>
        sz := Size (MSIR.FixedArrayElt (t), align);
        IF sz < 0 THEN RETURN -1 END;
        align := MAX (align, MSIR.TypeAlign (t) DIV 8);  (* M3's *)
        RETURN sz * MSIR.FixedArrayLen (t);
    | TypeKind.Struct =>
        (* natural layout, as LLVM gives MSIRToLLVM's struct types *)
        end := 0;
        FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
          f := MSIR.StructField (t, i);
          sz := Size (f.type, a);
          IF sz < 0 THEN RETURN -1 END;
          align := MAX (align, a);
          end := RoundUp (end, a) + sz;
        END;
        align := MAX (align, MSIR.TypeAlign (t) DIV 8);  (* M3's *)
        RETURN RoundUp (end, align);
    | TypeKind.OpenArray =>
        align := Target.Address.bytes;
        RETURN Target.Address.bytes
                 + MSIR.OpenArrayRank (t) * Target.Integer.bytes;
    ELSE
      n := -1;
    END;
    RETURN n;
  END Size;

(*-------------------------------------------------------------- segments *)

PROCEDURE NewSeg (t: T;  size: INTEGER): Seg =
  VAR s := NEW (Seg, index := t.segs.size (), size := size,
                items := NEW (RefSeq.T).init ());
  BEGIN
    t.segs.addhi (s);
    RETURN s;
  END NewSeg;

PROCEDURE Alloc (s: Seg;  size, align: INTEGER;  it: Item;
                 tag: TEXT := NIL): INTEGER =
  BEGIN
    it.off := RoundUp (s.size, MAX (align, 1));
    it.size := size;  it.align := MAX (align, 1);  it.tag := tag;
    s.size := it.off + size;
    s.items.addhi (it);
    RETURN it.off;
  END Alloc;

PROCEDURE NewSym (t: T;  name: TEXT;  s: Seg;  off: INTEGER) =
  BEGIN
    EVAL t.syms.put (name, NEW (Loc, off := off, s := s));
  END NewSym;

PROCEDURE New (m: MSIR.Module;  exFrame: BOOLEAN): T =
  VAR nImports, nProcs, nTC, nTL, k: INTEGER;  src: TEXT;
      ptr := Target.Address.bytes;
      tcs: REF ARRAY OF TypecellItem;
      modName := MSIR.ModuleName (m);
      t := NEW (T, segs := NEW (RefSeq.T).init (),
                syms := NEW (TextRefTbl.Default).init ());
  BEGIN
    t.cseg := NewSeg (t, 0);
    t.dseg := NewSeg (t, 0);
    nImports := MSIR.ModuleImportBinderCount (m);
    nProcs := MSIR.ModuleProcCount (m);
    nTC := MSIR.ModuleTypeDescCount (m);
    nTL := MSIR.ModuleTypeLinkCount (m);

    (* data: ModuleInfo, user globals, imports *)
    NewSym (t, MSIR.ModuleInfoName (m), t.dseg,
            Alloc (t.dseg, B (M3RT.MI_SIZE), ptr, NEW (ModuleInfoItem),
                   "*module info*"));
    VAR n := MSIR.ModuleGlobalStructSize (m) - B (M3RT.MI_SIZE);
    BEGIN
      IF n > 0 THEN EVAL Alloc (t.dseg, n, 1, NEW (GlobalsItem)) END;
    END;
    IF nImports > 0 THEN
      k := Alloc (t.dseg, nImports * B (M3RT.II_SIZE), ptr, NEW (ImportsItem));
      FOR i := 0 TO nImports - 1 DO
        NewSym (t, modName & "_M3_imp." & Fmt.Int (i), t.dseg,
                k + i * B (M3RT.II_SIZE));
      END;
    END;

    (* constants: procedure names and table, file name, global GC map *)
    VAR names := NEW (REF ARRAY OF INTEGER, nProcs);
    BEGIN
      FOR i := 0 TO nProcs - 1 DO
        VAR n := MSIR.ProcName (MSIR.ModuleProc (m, i));
        BEGIN
          names[i] := Alloc (t.cseg, Text.Length (n) + 1, 1,
                             NEW (CharsItem, chars := n), "*proc name* " & n);
        END;
      END;
      t.procInfoOff := -1;
      IF nProcs > 0 THEN
        t.procInfoOff := Alloc (t.cseg, (nProcs + 1) * B (M3RT.PI_SIZE), ptr,
                              NEW (ProcInfoItem, names := names), "*proc info*");
      END;
    END;
    src := SourceFile (m);
    t.fileOff := Alloc (t.cseg, Text.Length (src) + 1, 1, NEW (CharsItem, chars := src),
                      "*file name*");
    t.gcMapOff := Bytes (t, MSIR.ModuleGcMap (m), "*global gc map*");

    (* typecells *)
    tcs := NEW (REF ARRAY OF TypecellItem, nTC);
    t.typecells := nTC;
    t.firstTC := -1;
    FOR i := 0 TO nTC - 1 DO
      VAR d := MSIR.ModuleTypeDesc (m, i);  sz: INTEGER;
          it := NEW (TypecellItem, d := d, index := i);
      BEGIN
        CASE MSIR.TypeDescKind (d) OF
        | TK_Obj => sz := B (M3RT.OTC_SIZE);
        | TK_Array => sz := B (M3RT.ATC_SIZE);
        ELSE sz := B (M3RT.TC_SIZE);
        END;
        tcs[i] := it;
        NewSym (t, MSIR.TypeDescName (d), t.dseg,
                Alloc (t.dseg, sz, ptr, it, "typecell " & MSIR.TypeDescName (d)));
        IF i = 0 THEN t.firstTC := it.off END;
        IF i > 0 THEN tcs[i-1].next := it.off END;
        IF MSIR.TypeDescUserName (d) # NIL THEN
          it.name := Alloc (t.cseg, Text.Length (MSIR.TypeDescUserName (d)) + 1,
                            1, NEW (CharsItem, chars := MSIR.TypeDescUserName (d)),
                            "type name");
        END;
        it.typeMap := Bytes (t, MSIR.TypeDescTypeMap (d), "type_map");
        it.gcMap := Bytes (t, MSIR.TypeDescGcMap (d), "gc_map");
        it.desc := Bytes (t, MSIR.TypeDescPickleDesc (d), "type_desc");
        VAR cb: INTEGER;  chars := MSIR.TypeDescBrand (d, cb);
        BEGIN
          IF chars # NIL THEN
            it.brand := Alloc (t.cseg, Target.Integer.bytes + NUMBER (chars^) + cb,
                               ptr, NEW (BrandItem, d := d), "brand");
          END;
        END;
        IF MSIR.TypeDescKind (d) = TK_Obj AND MethodMode (d) = LinkMode.Table THEN
          it.methods := Alloc (t.cseg, MSIR.TypeDescMethodCount (d) * ptr, ptr,
                               NEW (MethodsItem, d := d), "method list");
        END;
      END;
    END;

    (* type links, chained through defn *)
    t.lastTL := -1;
    FOR i := 0 TO nTL - 1 DO
      VAR tl := MSIR.ModuleTypeLink (m, i);
          it := NEW (TypeLinkItem, tl := tl, prev := t.lastTL);
      BEGIN
        t.lastTL := Alloc (t.dseg, 2 * ptr, ptr, it,
                         "typecell ptr " & MSIR.TypeLinkName (tl));
        NewSym (t, MSIR.TypeLinkName (tl), t.dseg, t.lastTL);
      END;
    END;

    t.fullRevOff := AllocRevs (t, m, partial := FALSE);
    t.partRevOff := AllocRevs (t, m, partial := TRUE);

    FOR i := 0 TO MSIR.ModuleExcDescCount (m) - 1 DO
      VAR d := MSIR.ModuleExcDesc (m, i);  it := NEW (ExcItem, d := d);
          disp := MSIR.ExcDescDisplay (d);
      BEGIN
        IF disp # NIL AND NOT Text.Equal (disp, "") THEN
          it.name := Alloc (t.cseg, Text.Length (disp) + 1, 1,
                            NEW (CharsItem, chars := disp), "exception name");
        END;
        NewSym (t, MSIR.ExcDescName (d), t.dseg,
                Alloc (t.dseg, B (M3RT.ED_SIZE), ptr, it,
                       "exception " & MSIR.ExcDescName (d)));
      END;
    END;

    IF MSIR.ModuleTextLitCount (m) > 0 THEN
      k := Alloc (t.cseg, 5 * ptr, ptr, NEW (TextMethodsItem), "TEXT literal methods");
      FOR uid := 0 TO MSIR.ModuleTextLitCount (m) - 1 DO
        NewSym (t, "textlit_" & Fmt.Int (uid), t.cseg,
                Alloc (t.cseg, 3 * ptr + TextLitBytes (m, uid), ptr,
                       NEW (TextLitItem, uid := uid, methods := k),
                       "*TEXT literal*"));
      END;
    END;

    t.backing := NEW (RefSeq.T).init ();
    FOR i := 0 TO MSIR.ModuleGlobalCount (m) - 1 DO
      VAR g := MSIR.ModuleGlobal (m, i);  a: INTEGER;  bs: Backing;
      BEGIN
        IF MSIR.GlobalIsExternal (g) THEN
          (* An <*EXTERNAL*> variable (D28): a C symbol, named as declared. *)
          VAR sz := Size (MSIR.GlobalType (g), a);
          BEGIN
            bs := NEW (Backing, name := MSIR.GlobalName (g), align := MAX (a, 1),
                       external := TRUE, global := g,
                       seg := NewSeg (t, MAX (sz, 0)));
            t.backing.addhi (bs);
            NewSym (t, bs.name, bs.seg, 0);
          END;
        ELSIF IsBacking (g) THEN
          EVAL Size (MSIR.GlobalType (g), a);
          bs := NEW (Backing, name := MSIR.GlobalName (g), align := MAX (a, 1),
                     global := g, seg := NewSeg (t, MSIR.GlobalBackingBytes (g)));
          t.backing.addhi (bs);
          NewSym (t, bs.name, bs.seg, 0);
        ELSIF IsStandalone (g) THEN
          VAR sz := Size (MSIR.GlobalType (g), a);
          BEGIN
            NewSym (t, MSIR.GlobalName (g), t.dseg,
                    Alloc (t.dseg, sz, MAX (a, 1), NEW (SpaceItem),
                           MSIR.GlobalName (g)));
          END;
        END;
      END;
    END;

    t.handlesLists := NEW (RefSeq.T).init ();
    (* A RAISES clause's list: the RAISES frame's (ex_frame) or
       CheckRaises's (ex_stack); an Except scope's, for ex_frame. *)
    FOR pi := 0 TO nProcs - 1 DO
      VAR p := MSIR.ModuleProc (m, pi);  sc: MSIR.Scope;  n: INTEGER;
          it: HandlesItem;  hasElse: BOOLEAN;
      BEGIN
        n := MSIR.ProcRaisesCount (p);
        IF MSIR.ProcChecksRaises (p) AND n > 0 THEN
          it := NEW (HandlesItem, p := p,
                     uids := NEW (REF ARRAY OF INTEGER, n));
          FOR j := 0 TO n - 1 DO
            it.uids[j] := MSIR.ExcDescUID (MSIR.ProcRaises (p, j));
          END;
          EVAL Alloc (t.cseg, (n + 1) * Target.Integer.bytes, ptr, it, "*exception list*");
          t.handlesLists.addhi (it);
        END;
        FOR k := 0 TO MSIR.ProcScopeCount (p) - 1 DO
          IF NOT exFrame THEN EXIT END;  (* RAISES lists only *)
          sc := MSIR.ProcScopeAt (p, k);
          IF MSIR.ScopeKindOf (sc) = MSIR.ScopeKind.Except THEN
            n := MSIR.ScopeHandlerCount (sc);  hasElse := FALSE;
            FOR j := 0 TO n - 1 DO
              IF MSIR.ScopeHandler (sc, j).exc = NIL THEN hasElse := TRUE END;
            END;
            IF NOT hasElse THEN
              it := NEW (HandlesItem, s := sc,
                         uids := NEW (REF ARRAY OF INTEGER, n));
              FOR j := 0 TO n - 1 DO
                it.uids[j] := MSIR.ExcDescUID (MSIR.ScopeHandler (sc, j).exc);
              END;
              EVAL Alloc (t.cseg, (n + 1) * Target.Integer.bytes, ptr, it, "*exception list*");
              t.handlesLists.addhi (it);
            END;
          END;
        END;
      END;
    END;

    t.typecases := NEW (RefSeq.T).init ();
    FOR pi := 0 TO nProcs - 1 DO
      VAR p := MSIR.ModuleProc (m, pi);  b: MSIR.Block;  i: MSIR.Insn;
          it: TypecaseItem;
      BEGIN
        FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
          b := MSIR.ProcBlock (p, bi);
          FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
            i := MSIR.BlockInsn (b, ii);
            IF MSIR.InsnOp (i) = Op.Typecase THEN
              it := NEW (TypecaseItem, insn := i);
              EVAL Alloc (t.dseg, MSIR.InsnTypecaseClauseCount (i) * 2 * ptr,
                          ptr, it, "TYPECASE type table");
              t.typecases.addhi (it);
            END;
          END;
        END;
      END;
    END;

    FOR i := 0 TO MSIR.ModuleConstArrayCount (m) - 1 DO
      VAR ca := MSIR.ModuleConstArray (m, i);  a: INTEGER;
          sz := Size (MSIR.ConstArrayEltType (ca), a);
          s  := t.cseg;
      BEGIN
        IF MSIR.ConstArrayIsWritable (ca) THEN s := t.dseg END;
        NewSym (t, MSIR.ConstArrayName (ca), s,
                Alloc (s, MAX (sz, 0) * MSIR.ConstArrayEltCount (ca),
                       MAX (a, ptr), NEW (ConstArrayItem, ca := ca),
                       MSIR.ConstArrayName (ca)));
      END;
    END;
  RETURN t;
  END New;

(* A private, untraced global with no place in the module's global struct
   and no backing storage of its own (Formal's constdope_N): it gets space
   in the data segment. *)
PROCEDURE IsStandalone (g: MSIR.Global): BOOLEAN =
  VAR a: INTEGER;
  BEGIN
    RETURN NOT MSIR.GlobalIsExternal (g) AND MSIR.GlobalByteOffset (g) < 0
       AND NOT IsBacking (g) AND NOT MSIR.GlobalIsTraced (g)
       AND Size (MSIR.GlobalType (g), a) > 0;
  END IsStandalone;

PROCEDURE IsBacking (g: MSIR.Global): BOOLEAN =
  BEGIN
    RETURN NOT MSIR.GlobalIsExternal (g) AND MSIR.GlobalByteOffset (g) < 0
       AND MSIR.GlobalBackingBytes (g) > 0;
  END IsBacking;

PROCEDURE Bytes (t: T;  b: MSIR.GcMapBytes;  tag: TEXT): INTEGER =
  BEGIN
    IF b = NIL OR NUMBER (b^) = 0 THEN RETURN -1 END;
    RETURN Alloc (t.cseg, NUMBER (b^), 1, NEW (BytesItem, b := b), tag);
  END Bytes;

PROCEDURE TextLitBytes (m: MSIR.Module;  uid: INTEGER): INTEGER =
  VAR cnt := MSIR.ModuleTextLitCnt (m, uid);  w := 1;
  BEGIN
    IF cnt < 0 THEN w := Target.WideCharSize () DIV Target.Char.size END;
    RETURN (ABS (cnt) + 1) * w;
  END TextLitBytes;

PROCEDURE SourceFile (m: MSIR.Module): TEXT =
  VAR src := MSIR.ModuleSrcFile (m);
  BEGIN
    IF src = NIL OR Text.Equal (src, "") THEN src := MSIR.ModuleName (m) END;
    RETURN src;
  END SourceFile;

PROCEDURE HandlesOff (t: T;  sc: MSIR.Scope): INTEGER =
  BEGIN
    FOR k := 0 TO t.handlesLists.size () - 1 DO
      WITH it = NARROW (t.handlesLists.get (k), HandlesItem) DO
        IF it.s = sc AND sc # NIL THEN RETURN it.off END;
      END;
    END;
    <* ASSERT FALSE *>
  END HandlesOff;

PROCEDURE RaisesOff (t: T;  p: MSIR.Proc): INTEGER =
  BEGIN
    FOR k := 0 TO t.handlesLists.size () - 1 DO
      WITH it = NARROW (t.handlesLists.get (k), HandlesItem) DO
        IF it.p = p THEN RETURN it.off END;
      END;
    END;
    <* ASSERT FALSE *>
  END RaisesOff;

PROCEDURE TypecaseOff (t: T;  i: MSIR.Insn): INTEGER =
  BEGIN
    FOR k := 0 TO t.typecases.size () - 1 DO
      WITH it = NARROW (t.typecases.get (k), TypecaseItem) DO
        IF it.insn = i THEN RETURN it.off END;
      END;
    END;
    <* ASSERT FALSE *>
  END TypecaseOff;

(* The module's full_rev or partial_rev array, terminated by a zero entry;
   -1 if it has none of that kind. *)
CONST RevTag = ARRAY BOOLEAN OF TEXT {"revelations", "partial revelations"};

PROCEDURE AllocRevs (t: T;  m: MSIR.Module;  partial: BOOLEAN): INTEGER =
  VAR n := 0;
  BEGIN
    FOR i := 0 TO MSIR.ModuleRevelationCount (m) - 1 DO
      IF MSIR.RevelationIsPartial (MSIR.ModuleRevelation (m, i)) = partial THEN
        INC (n);
      END;
    END;
    IF n = 0 THEN RETURN -1 END;
    RETURN Alloc (t.dseg, (n + 1) * B (M3RT.RV_SIZE), Target.Address.bytes,
                  NEW (RevItem, partial := partial), RevTag[partial]);
  END AllocRevs;

(* How an object typecell's methods reach its method suite, as in
   MSIRToLLVM.EmitTypeCells. *)
PROCEDURE MethodMode (d: MSIR.TypeDesc): LinkMode =
  VAR n := MSIR.TypeDescMethodCount (d);
  BEGIN
    IF MSIR.TypeDescUseLinkProc (d) AND MSIR.TypeDescMethodInitCount (d) > 0 THEN
      RETURN LinkMode.Inits;
    ELSIF n = 0 THEN
      RETURN LinkMode.None;
    END;
    FOR j := 0 TO n - 1 DO
      IF MSIR.TypeDescMethod (d, j) = NIL THEN RETURN LinkMode.Slots END;
    END;
    RETURN LinkMode.Table;
  END MethodMode;

(*-------------------------------------------------------------- symbols *)

PROCEDURE ContainsDunder (n: TEXT): BOOLEAN =
  VAR i: INTEGER;
  BEGIN
    IF n = NIL THEN RETURN FALSE END;
    i := Text.FindChar (n, '_');
    WHILE i >= 0 AND i + 1 < Text.Length (n) DO
      IF Text.GetChar (n, i + 1) = '_' THEN RETURN TRUE END;
      i := Text.FindChar (n, '_', i + 1);
    END;
    RETURN FALSE;
  END ContainsDunder;

PROCEDURE DotsToUnderscore (n: TEXT): TEXT =
  VAR result := "";  start, dot: INTEGER;
  BEGIN
    start := 0;
    LOOP
      dot := Text.FindChar (n, '.', start);
      IF dot < 0 THEN RETURN result & Text.Sub (n, start) END;
      result := result & Text.Sub (n, start, dot - start) & "__";
      start := dot + 1;
    END;
  END DotsToUnderscore;

PROCEDURE IsOwnProc (m: MSIR.Module;  p: MSIR.Proc): BOOLEAN =
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      IF MSIR.ModuleProc (m, i) = p THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsOwnProc;

PROCEDURE IsOwnProcName (m: MSIR.Module;  n: TEXT): BOOLEAN =
  VAR pn: TEXT;
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      pn := MSIR.ProcName (MSIR.ModuleProc (m, i));
      IF pn # NIL AND n # NIL AND Text.Equal (pn, n) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END IsOwnProcName;

PROCEDURE ProcSymbol (m: MSIR.Module;  p: MSIR.Proc): TEXT =
  VAR n := MSIR.ProcName (p);  modName := MSIR.ModuleName (m);
  BEGIN
    IF n = NIL THEN n := "" END;
    IF IsOwnProc (m, p) THEN
      IF ContainsDunder (n) THEN RETURN n END;
      RETURN modName & "__" & n;
    ELSIF Text.FindChar (n, '.') >= 0 THEN
      RETURN DotsToUnderscore (n);
    ELSIF IsOwnProcName (m, n) THEN
      (* An extern stub whose scope name was empty: one of m's own
         procedures, or m's binder (a MODULE calling its own <Mod>_M3), which
         is the public binder, not the body <Mod>__<Mod>_M3. *)
      IF ContainsDunder (n)
         OR Text.Equal (n, modName & "_M3")
         OR Text.Equal (n, modName & "_I3") THEN
        RETURN n;
      END;
      RETURN modName & "__" & n;
    ELSE
      RETURN n;
    END;
  END ProcSymbol;

PROCEDURE Visit (it: Item;  v: Visitor) =
  BEGIN
    TYPECASE it OF
    | CharsItem (x) => v.chars (x);
    | BytesItem (x) => v.bytes (x);
    | ProcInfoItem (x) => v.procInfo (x);
    | ModuleInfoItem (x) => v.moduleInfo (x);
    | GlobalsItem (x) => v.globals (x);
    | SpaceItem (x) => v.space (x);
    | ImportsItem (x) => v.imports (x);
    | TypecellItem (x) => v.typecell (x);
    | BrandItem (x) => v.brand (x);
    | MethodsItem (x) => v.methods (x);
    | TypeLinkItem (x) => v.typeLink (x);
    | RevItem (x) => v.revs (x);
    | ExcItem (x) => v.exc (x);
    | TextMethodsItem (x) => v.textMethods (x);
    | TextLitItem (x) => v.textLit (x);
    | ConstArrayItem (x) => v.constArray (x);
    | TypecaseItem (x) => v.typecase (x);
    | HandlesItem (x) => v.handles (x);
    ELSE <* ASSERT FALSE *>
    END;
  END Visit;

BEGIN
END MSIRLayout.
