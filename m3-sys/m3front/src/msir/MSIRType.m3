MODULE MSIRType;

IMPORT MSIR, Type, Int, LInt, Bool, Target;
IMPORT Addr, Reff, Charr, WCharr, Reel, LReel, EReel;
IMPORT RecordType, Field, M3ID, Value, Text, RefType, ArrayType, TInt;
IMPORT OpenArrayType, SetType, Method, TipeMap;
IMPORT EnumType, ObjectType, Fmt, NamedType, ProcType, Formal, ESet;
IMPORT MSIRPuns, MSIREmit, MSIRBitLoc, MSIRBuilder;

(* Per-module translation cache: maps base Type.T pointer → MSIR.T.
   Ensures repeated calls for the same M3 type return the same MSIR.T
   object so that pointer-identity checks in MSIRToLLVM dedup correctly. *)
CONST MaxTypeCache = 512;
TYPE CacheEntry = RECORD key: Type.T;  val: MSIR.T END;
VAR cache : REF ARRAY OF CacheEntry := NEW(REF ARRAY OF CacheEntry, MaxTypeCache);
    cacheN: INTEGER := 0;

(* Per-module debug-type cache: Type.T -> MSIR.DbgT. *)
CONST MaxDbgCache = 1024;
TYPE DbgCacheEntry = RECORD key: Type.T;  val: MSIR.DbgT END;
VAR dcache : REF ARRAY OF DbgCacheEntry := NEW(REF ARRAY OF DbgCacheEntry, MaxDbgCache);
    dcacheN: INTEGER := 0;

PROCEDURE Reset() =
  BEGIN
    cacheN := 0;  dcacheN := 0;  blockMaps := NIL;  nTypeNotes := 0;
  END Reset;

TYPE BlockMapEntry = REF RECORD
    uid : INTEGER;
    map : MSIR.GcMapBytes;  (* NIL: no traced references *)
    next: BlockMapEntry;
  END;

VAR blockMaps: BlockMapEntry := NIL;  (* the module's element maps, by type *)

PROCEDURE BlockMap(t: Type.T): MSIR.GcMapBytes =
  VAR uid := Type.GlobalUID(t);  m := blockMaps;
  BEGIN
    WHILE m # NIL DO
      IF m.uid = uid THEN RETURN m.map END;
      m := m.next;
    END;
    TipeMap.Start();
    Type.GenMap(t, 0, -1, refs_only := TRUE);
    m := NEW(BlockMapEntry, uid := uid, map := TipeMap.Finish(),
             next := blockMaps);
    blockMaps := m;
    RETURN m.map;
  END BlockMap;

PROCEDURE ByteSize(t: Type.T): INTEGER =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo(t, info);
    RETURN info.size DIV Target.Byte;
  END ByteSize;

PROCEDURE CanMix(t: Type.T): BOOLEAN =
  VAR
    info: Type.Info;  u, index, elt: Type.T;  fields: Value.T;
    field: Field.Info;
  BEGIN
    IF t = NIL THEN RETURN FALSE END;
    u := Type.CheckInfo(t, info);
    IF 0 <= info.size AND info.size <= Target.Byte THEN RETURN FALSE END;
    u := Type.CheckInfo(Type.StripPacked(u), info);
    CASE info.class OF
    | Type.Class.Ref, Type.Class.Object, Type.Class.Opaque,
      Type.Class.Procedure =>
        RETURN TRUE;
    | Type.Class.Enum, Type.Class.Subrange =>
        RETURN Type.HasSpareBits(t);
    | Type.Class.Array =>
        RETURN ArrayType.Split(u, index, elt) AND CanMix(elt);
    | Type.Class.OpenArray =>
        RETURN CanMix(OpenArrayType.NonopenEltType(u));
    | Type.Class.Record =>
        IF NOT RecordType.Split(u, fields) THEN RETURN FALSE END;
        WHILE fields # NIL DO
          Field.Split(fields, field);
          IF CanMix(field.type) THEN RETURN TRUE END;
          fields := fields.next;
        END;
        RETURN FALSE;
    ELSE
        RETURN FALSE;
    END;
  END CanMix;

PROCEDURE CopyUnit(t: Type.T): INTEGER =
  VAR info: Type.Info;  u := 1;
  BEGIN
    IF NOT CanMix(t) THEN RETURN 0 END;
    IF OpenArrayType.Is(Type.Base(t)) THEN
      t := OpenArrayType.NonopenEltType(Type.Base(t));
    END;
    EVAL Type.CheckInfo(t, info);
    WHILE u < Target.Word.bytes AND info.alignment MOD (2 * u * Target.Byte) = 0 DO
      u := 2 * u;
    END;
    RETURN u;
  END CopyUnit;

PROCEDURE LoadBarrier(t: Type.T;  VAR bytes: INTEGER): MSIR.GcMapBytes =
  VAR info: Type.Info;
  BEGIN
    bytes := 0;
    IF OpenArrayType.Is(t) THEN RETURN NIL END;
    EVAL Type.CheckInfo(t, info);
    IF info.size <= 0 OR info.size MOD Target.Byte # 0 THEN RETURN NIL END;
    bytes := info.size DIV Target.Byte;
    RETURN BlockMap(t);
  END LoadBarrier;

(* The caches grow as a module needs (MaxTypeCache and MaxDbgCache are
   only their first sizes): a translation that missed the cache would be
   a second, distinct MSIR type for the same Modula-3 type. *)
PROCEDURE RoomInCache (): BOOLEAN =
  BEGIN
    IF cacheN >= NUMBER(cache^) THEN
      VAR new := NEW(REF ARRAY OF CacheEntry, 2 * NUMBER(cache^));
      BEGIN SUBARRAY(new^, 0, NUMBER(cache^)) := cache^;  cache := new END;
    END;
    RETURN TRUE;
  END RoomInCache;

PROCEDURE RoomInDbgCache (): BOOLEAN =
  BEGIN
    IF dcacheN >= NUMBER(dcache^) THEN
      VAR new := NEW(REF ARRAY OF DbgCacheEntry, 2 * NUMBER(dcache^));
      BEGIN SUBARRAY(new^, 0, NUMBER(dcache^)) := dcache^;  dcache := new END;
    END;
    RETURN TRUE;
  END RoomInDbgCache;

PROCEDURE ObjectName(t: Type.T;  hint: TEXT): TEXT =
  (* The qualified name of an object base type ("Module.Name", as its
     typecell names it): hint if non-empty, otherwise ObjectType.UserName. *)
  VAR raw: TEXT;
  BEGIN
    IF hint # NIL AND Text.Length(hint) > 0 THEN RETURN hint END;
    raw := ObjectType.UserName(t);
    IF raw = NIL THEN RETURN "" END;
    RETURN raw;
  END ObjectName;

PROCEDURE TranslateVar(t: Type.T): MSIR.T =
  BEGIN
    IF t # NIL AND NOT Type.IsStructured (t) THEN t := Type.StripPacked (t) END;
    RETURN Translate (t);
  END TranslateVar;

PROCEDURE Translate(t: Type.T): MSIR.T =
  VAR base: Type.T;  info: Type.Info;  nameId: M3ID.T;  typeName: TEXT;
      origInfo: Type.Info;
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    (* Capture the original type's size BEFORE stripping Named/Packed/Subrange.
       Subranges of Int.T like Ctypes.int (32-bit) must use their own size, not
       Target.Integer.size (64-bit), so that LOOPHOLE and field accesses emit the
       correct bitwidth. *)
    EVAL Type.CheckInfo(t, origInfo);
    (* Capture the human-readable name BEFORE stripping the Named wrapper.
       Type.Typename returns "Module__Name"; make it "Module.Name". *)
    Type.Typename(t, nameId);
    IF nameId = M3ID.NoID
      THEN typeName := ""
      ELSE typeName := Dotted(M3ID.ToText(nameId))
    END;
    base := Type.Base(t);  (* strips Named, Packed, Subrange layers *)

    (* Integer-like builtins — use the original type's size so that narrow
       subranges of INTEGER (e.g. Ctypes.int = 32 bits) get TI(32) not TI(64).
       For non-negative subranges (CARDINAL, [0..N], CHAR, Word-family), emit
       TW (unsigned word) so that CoerceToMSIR can distinguish signed widening
       (SExt) from unsigned widening (ZExt) purely from the MSIR kind, without
       needing M3 type bounds at widening time.  M3 subranges with lo ≥ 0 are
       semantically unsigned even when stored in a signed INTEGER representation. *)
    (* Integer-like builtins — use the original type's size so that narrow
       subranges of INTEGER (e.g. Ctypes.int = 32 bits) get TI(32) not TI(64).
       Non-negative subranges (CARDINAL, [0..N]) use TW (unsigned word) so that
       CoerceToMSIR can use ZExt (correct for unsigned) purely from the MSIR kind,
       rather than needing to consult M3 type bounds at widening time.
       Word.T = INTEGER at 64-bit → no widening needed (both are full word size). *)
    IF base = Int.T OR base = LInt.T THEN
      VAR sz : INTEGER;
          lo, hi: Target.Int;
      BEGIN
        IF base = Int.T THEN sz := Target.Integer.size ELSE sz := Target.Longint.size END;
        IF origInfo.size > 0 THEN sz := origInfo.size END;
        IF (t # base)           (* it's a subrange, not the raw INTEGER type *)
           AND Type.GetBounds(t, lo, hi)
           AND TInt.LE(TInt.Zero, lo) THEN
          (* Non-negative subrange → unsigned word type (mirrors CG Word8/Word16/...) *)
          IF sz <= 8    THEN RETURN MSIR.TW(8)  END;
          IF sz <= 16   THEN RETURN MSIR.TW(16) END;
          IF sz <= 32   THEN RETURN MSIR.TW(32) END;
          RETURN MSIR.TW(64);
        END;
        (* signed, in whatever width (BITS 24 FOR [-5 .. 5]) *)
        RETURN MSIR.TIS(sz);
      END;
    END;
    IF base = Bool.T  THEN RETURN MSIR.TI1() END;  (* BOOLEAN: I1, not W1 — no W1 kind exists *)
    IF base = Charr.T THEN RETURN MSIR.TW(Target.Char.size) END; (* CHAR unsigned *)
    IF base = WCharr.T THEN
      (* WIDECHAR unsigned, as CHAR (CG's Word16 or Word32); size from
         CheckInfo since Target has no WChar constant *)
      EVAL Type.CheckInfo(base, info);
      RETURN MSIR.TW(info.size);
    END;

    (* Floating-point builtins *)
    IF base = Reel.T  THEN RETURN MSIR.TF(32) END;
    IF base = LReel.T THEN RETURN MSIR.TF(64) END;
    IF base = EReel.T THEN RETURN MSIR.TF(Target.Extended.size) END;

    (* Pointer / reference builtins *)
    IF base = Addr.T  THEN RETURN MSIR.TPtr(MSIR.TVoid()) END;
    IF base = Reff.T  THEN RETURN MSIR.TGcRef(MSIR.TVoid()) END;

    (* Remaining types: dispatch on class *)
    EVAL Type.CheckInfo(base, info);
    CASE info.class OF

    | Type.Class.Integer, Type.Class.Longint =>
        (* Some non-builtin integer-class type (unusual but possible). *)
        IF info.size <= 0 THEN RETURN NIL END;
        RETURN MSIR.TI(info.size);

    | Type.Class.Enum =>
        IF info.size <= 0 THEN RETURN NIL END;
        RETURN TranslateEnum(base, typeName, info.size);

    | Type.Class.Real     => RETURN MSIR.TF(32);
    | Type.Class.Longreal => RETURN MSIR.TF(64);
    | Type.Class.Extended => RETURN MSIR.TF(Target.Extended.size);

    | Type.Class.Record =>
        RETURN TranslateRecord(base, typeName);

    | Type.Class.Set =>
        (* All set sizes map to iN — LLVM supports arbitrary-width integers. *)
        IF info.size > 0 THEN
          RETURN SetT (info.size);
        END;
        RETURN NIL;

    | Type.Class.Array =>
        RETURN TranslateFixedArray(base);

    | Type.Class.OpenArray =>
        RETURN TranslateOpenArray(base);

    | Type.Class.Procedure =>
        RETURN MSIR.TPtr(MSIR.TVoid());   (* function pointer, opaque *)

    | Type.Class.Object, Type.Class.Opaque =>
        (* Build a typed object ref so DWARF can show fields.
           typeName may be empty when the base type has no Named wrapper;
           fall back to the user_name recorded by NoteRefName. *)
        VAR mt := TranslateObject(base, ObjectName(base, typeName));
        BEGIN
          IF mt = NIL THEN
            IF info.isTraced THEN RETURN MSIR.TGcRef(MSIR.TVoid())
            ELSE RETURN MSIR.TPtr(MSIR.TVoid())
            END;
          END;
          IF info.isTraced THEN RETURN MSIR.TGcRef(mt)
          ELSE RETURN MSIR.TPtr(mt)
          END;
        END;

    | Type.Class.Ref =>
        VAR target: Type.T;  targetMsir: MSIR.T := MSIR.TVoid();
        BEGIN
          (* Try to thread a typed target so we get e.g. TPtr(i64) for
             UNTRACED REF INTEGER. Conservatively fall back to TVoid for
             pointer-of-pointer or pointer-to-record/object cases — those
             can be self-referential and would recurse without a visited
             set. *)
          IF RefType.Split(base, target) AND target # NIL THEN
            VAR ti: Type.Info;
            BEGIN
              EVAL Type.CheckInfo(target, ti);
              CASE ti.class OF
              | Type.Class.Integer, Type.Class.Longint,
                Type.Class.Enum, Type.Class.Real,
                Type.Class.Longreal, Type.Class.Extended =>
                  VAR tt := Translate(target);
                  BEGIN
                    IF tt # NIL THEN targetMsir := tt END;
                  END;
              ELSE
                (* Record/Object/Ref/etc.: leave as void to avoid recursion. *)
              END;
            END;
          END;
          IF info.isTraced
            THEN RETURN MSIR.TGcRef(targetMsir);
            ELSE RETURN MSIR.TPtr(targetMsir);
          END;
        END;

    ELSE
      RETURN NIL;
    END;
  END Translate;

PROCEDURE TranslateObject(t: Type.T;  name: TEXT): MSIR.T =
  (* Build MSIR.TObject for an OBJECT or Opaque type, with own fields at their
     absolute bit offsets.  Returns NIL if the type is opaque or offsets unknown.
     Pre-registers a NIL sentinel in the cache before recursing to break cycles
     (e.g. TYPE T = OBJECT next: T END). *)
  VAR
    flds     : Value.T;
    finfo    : Field.Info;
    n        : INTEGER := 0;
    bitOff   : INTEGER;
    align    : INTEGER;
    v        : Value.T;
    super    : Type.T;
    superM   : MSIR.T := NIL;
    ft       : MSIR.T;
    fi       : INTEGER;
    selfIdx  : INTEGER := -1;
  BEGIN
    FOR k := 0 TO cacheN - 1 DO
      IF cache[k].key = t THEN RETURN cache[k].val END;
    END;
    ObjectType.GetFieldsOffsetAndAlign(t, bitOff, align);
    IF bitOff < 0 THEN RETURN NIL END;  (* opaque — offsets unknown *)
    (* Pre-register NIL to break self-referential cycles. *)
    IF RoomInCache() THEN
      selfIdx := cacheN;
      cache[cacheN].key := t;
      cache[cacheN].val := NIL;
      INC(cacheN);
    END;
    flds := ObjectType.FieldList(t);
    v := flds;
    WHILE v # NIL DO INC(n);  v := v.next END;
    (* Translate super type recursively, extracting its user-visible name
       so the MSIR.TObject gets a proper name regardless of call order. *)
    super := ObjectType.Super(t);
    IF super # NIL THEN
      superM := TranslateObject(super, ObjectName(super, ""));
      (* an opaque supertype, whose size the builder knows (its "magic")
         though its fields are not visible here *)
      IF superM = NIL THEN superM := OpaqueObject(super, "") END;
    END;
    (* Build own-field array with absolute bit offsets. *)
    VAR msirFs := NEW(REF ARRAY OF MSIR.Field, n);
    BEGIN
      fi := 0;
      v  := flds;
      WHILE v # NIL DO
        Field.Split(v, finfo);
        ft := Translate(finfo.type);
        IF ft = NIL THEN ft := MSIR.TPtr(MSIR.TVoid()) END;  (* opaque / cycle *)
        msirFs[fi].name   := M3ID.ToText(finfo.name);
        IF msirFs[fi].name = NIL THEN msirFs[fi].name := "" END;
        msirFs[fi].type   := ft;
        msirFs[fi].offset := bitOff + finfo.offset;
        VAR fti: Type.Info;
        BEGIN
          EVAL Type.CheckInfo(finfo.type, fti);
          msirFs[fi].bitSize := fti.size;
        END;
        INC(fi);
        v := v.next;
      END;
      VAR objName : TEXT;
          result  : MSIR.T;
      BEGIN
        IF name = NIL OR Text.Length(name) = 0
          THEN objName := Type.Name(t)
          ELSE objName := name
        END;
        IF objName = NIL THEN objName := "" END;
        result := MSIR.TObject(
                    objName,
                    superM, msirFs^);
        (* for the type table (O24) *)
        MSIR.SetTypeUID(result, Type.GlobalUID(t));
        MSIR.SetObjectDataOffset(result, bitOff);
        NoteType(t);
        IF selfIdx >= 0 THEN
          cache[selfIdx].val := result;  (* update sentinel with real type *)
        END;
        RETURN result;
      END;
    END;
  END TranslateObject;

PROCEDURE OpaqueObject(t: Type.T;  name: TEXT): MSIR.T =
  VAR r: MSIR.T;
  BEGIN
    name := ObjectName(t, name);
    r := MSIR.TObject(name, NIL, ARRAY OF MSIR.Field {});
    MSIR.SetTypeUID(r, Type.GlobalUID(t));
    NoteType(t);  (* for the type table (O24) *)
    RETURN r;
  END OpaqueObject;

PROCEDURE TranslateEnum(t: Type.T;  name: TEXT;  bits: INTEGER): MSIR.T =
  (* VAR inits that call into the type system are deferred until after the
     NIL guard and cache check so that a NIL or cache-hit t does not crash
     before we have a chance to handle it. *)
  VAR n      : INTEGER;
      ls     : REF ARRAY OF TEXT;
      v      : Value.T;
      i      : INTEGER;
      result : MSIR.T;
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    FOR k := 0 TO cacheN - 1 DO
      IF cache[k].key = t THEN RETURN cache[k].val END;
    END;
    n  := EnumType.NumElts(t);
    ls := NEW(REF ARRAY OF TEXT, MAX(n, 0));
    i  := 0;
    v  := EnumType.EltList(t);
    WHILE v # NIL AND i < n DO
      ls[i] := M3ID.ToText(Value.CName(v));
      v := v.next;  INC(i);
    END;
    result := MSIR.TEnum(name, bits, ls^);
    IF RoomInCache() THEN
      cache[cacheN].key := t;
      cache[cacheN].val := result;
      INC(cacheN);
    END;
    RETURN result;
  END TranslateEnum;

(* The bytes and the alignment (in bytes) a lowering gives a member of type
   t when it lays a struct out for itself: LLVM's rules for MSIRToLLVM's
   types, which MSIRToM3CG.Size follows.  -1 if t has no such size. *)
PROCEDURE NaturalSize(t: MSIR.T;  VAR align: INTEGER): INTEGER =
  VAR bits, sz, a, end: INTEGER;
  BEGIN
    align := 1;
    IF t = NIL THEN RETURN -1 END;
    bits := MSIR.BitWidth(t);
    CASE MSIR.Kind(t) OF
    | MSIR.TypeKind.I1 => RETURN 1;
    | MSIR.TypeKind.I8, MSIR.TypeKind.I16, MSIR.TypeKind.I32,
      MSIR.TypeKind.W8, MSIR.TypeKind.W16, MSIR.TypeKind.W32,
      MSIR.TypeKind.Enum =>
        align := MAX(1, bits DIV Target.Byte);
        RETURN align;
    | MSIR.TypeKind.I64, MSIR.TypeKind.W64 =>
        align := Target.Longint.align DIV Target.Byte;
        RETURN 8;
    | MSIR.TypeKind.IWide =>
        IF bits <= 64 AND bits <= Target.Word.size THEN
          RETURN (bits + Target.Byte - 1) DIV Target.Byte;  (* its bytes *)
        END;
        align := Target.Word.align DIV Target.Byte;  (* a set of words *)
        RETURN (bits + Target.Word.size - 1) DIV Target.Word.size
                 * (Target.Word.size DIV Target.Byte);
    | MSIR.TypeKind.F32 => align := 4;  RETURN 4;
    | MSIR.TypeKind.F64 =>
        align := Target.Longreal.align DIV Target.Byte;
        RETURN 8;
    | MSIR.TypeKind.F128 => align := 16;  RETURN 16;
    | MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef, MSIR.TypeKind.GcSlot,
      MSIR.TypeKind.Object =>
        align := Target.Address.align DIV Target.Byte;
        RETURN Target.Address.size DIV Target.Byte;
    | MSIR.TypeKind.FixedArray =>
        sz := NaturalSize(MSIR.FixedArrayElt(t), align);
        IF sz < 0 THEN RETURN -1 END;
        align := MAX(align, MSIR.TypeAlign(t) DIV Target.Byte);
        RETURN sz * MSIR.FixedArrayLen(t);
    | MSIR.TypeKind.Struct =>
        end := 0;
        FOR i := 0 TO MSIR.StructFieldCount(t) - 1 DO
          sz := NaturalSize(MSIR.StructField(t, i).type, a);
          IF sz < 0 THEN RETURN -1 END;
          align := MAX(align, a);
          end := (end + a - 1) DIV a * a + sz;
        END;
        align := MAX(align, MSIR.TypeAlign(t) DIV Target.Byte);
        RETURN (end + align - 1) DIV align * align;
    ELSE
      RETURN -1;
    END;
  END NaturalSize;

PROCEDURE TranslateRecord(t: Type.T;  name: TEXT): MSIR.T =
  VAR
    fields: Value.T;
    n:      INTEGER := 0;
    v:      Value.T;
    finfo:  Field.Info;
    fti:    Type.Info;
  BEGIN
    FOR k := 0 TO cacheN - 1 DO
      IF cache[k].key = t THEN RETURN cache[k].val END;
    END;
    IF NOT RecordType.Split(t, fields) THEN RETURN NIL END;
    v := fields;
    WHILE v # NIL DO INC(n);  v := v.next END;
    (* Pre-check: if any field has a sub-byte offset or size (packed record),
       fall back to [N x i8] so the variable can still be bound.
       Field accesses on such records emit a more specific abandon. *)
    v := fields;
    WHILE v # NIL DO
      Field.Split(v, finfo);
      EVAL Type.CheckInfo(finfo.type, fti);
      IF finfo.offset MOD Target.Byte # 0 OR fti.size MOD Target.Byte # 0 THEN
        RETURN ByteArrayFallback(t);
      END;
      v := v.next;
    END;
    (* The struct states M3's layout: a field is preceded by explicit
       padding up to its offset, and the record is padded at the end to its
       size.  LLVM's implicit padding comes from its own alignments, which
       for a field it sees as bytes (a packed array, [N x i8]) are smaller
       than M3's, so without this a later field would sit too low and the
       record would be too small (p315's small packed arrays). *)
    VAR msirFields := NEW(REF ARRAY OF MSIR.Field, 2 * n + 1);
        nOut := 0;  at := 0;  (* bits laid out so far *)
        rti: Type.Info;
    PROCEDURE Pad (upTo: INTEGER) =
      BEGIN
        IF upTo > at THEN
          msirFields[nOut].name   := "";
          msirFields[nOut].type   :=
              MSIR.TFixedArray((upTo - at) DIV Target.Byte, MSIR.TI(Target.Byte));
          msirFields[nOut].offset := at;
          msirFields[nOut].bitSize := upTo - at;
          INC(nOut);  at := upTo;
        END;
      END Pad;
    BEGIN
      EVAL Type.CheckInfo(t, rti);
      v := fields;
      FOR i := 0 TO n - 1 DO
        Field.Split(v, finfo);
        EVAL Type.CheckInfo(finfo.type, fti);
        Pad(finfo.offset);
        VAR ft := Translate(finfo.type);
        BEGIN
          IF ft = NIL THEN RETURN NIL END;
          (* When actual storage width differs from natural MSIR type (e.g.
             [0..255] stored as 8 bits but Translate gives i64), use TI(size).
             Guard on BitWidth > 0 to leave non-scalar types (GcRef, Ptr, …)
             unchanged — their CM3 size matches pointer width but they carry
             GC metadata that must not be erased. *)
          IF fti.size > 0 AND MSIR.BitWidth(ft) > 0
                          AND fti.size # MSIR.BitWidth(ft) THEN
            IF MSIR.IsSignedInt(ft)
              THEN ft := MSIR.TIS(fti.size);
              ELSE ft := MSIR.TI(fti.size);
            END;
          END;
          msirFields[nOut].name   := M3ID.ToText(finfo.name);
          IF msirFields[nOut].name = NIL THEN msirFields[nOut].name := "" END;
          msirFields[nOut].type   := ft;
          msirFields[nOut].offset := finfo.offset; (* bit offset for DWARF *)
          msirFields[nOut].bitSize := fti.size;
          INC(nOut);
          at := finfo.offset + fti.size;
        END;
        v := v.next;
      END;
      Pad(rti.size);
      (* The lowerings lay a struct out for themselves, each member at its
         own alignment.  Where that does not put every field where M3 has
         it (BITS 32 FOR ... at an odd byte, in a record of whole bytes),
         the record is bytes, as one with a field under a byte is. *)
      VAR pos := 0;  sz, a: INTEGER;
      BEGIN
        FOR k := 0 TO nOut - 1 DO
          sz := NaturalSize(msirFields[k].type, a);
          IF sz < 0 OR pos MOD a # 0 THEN RETURN ByteArrayFallback(t) END;
          INC(pos, sz);
        END;
        IF pos * Target.Byte # rti.size THEN RETURN ByteArrayFallback(t) END;
      END;
      VAR result := MSIR.TStruct(name, SUBARRAY(msirFields^, 0, nOut));
      BEGIN
        MSIR.SetTypeUID(result, Type.GlobalUID(t));
        NoteType(t);  (* for the type table (O24) *)
        MSIR.SetTypeAlign(result, rti.alignment);
        MSIR.SetTypeWhole(result, CanMix(t));
        IF RoomInCache() THEN
          cache[cacheN].key := t;  cache[cacheN].val := result;
          INC(cacheN);
        END;
        RETURN result;
      END;
    END;
  END TranslateRecord;

PROCEDURE TranslateOpenArray(t: Type.T): MSIR.T =
  (* FLAT rank-N model, matching the M3 runtime dope contract: an open array of
     M3 open depth N is ONE fat pointer { data, n0, .., n_{N-1} } over flat
     row-major data whose element is the nearest NON-open element type.  The old
     per-level nesting (openarray<1> openarray<1> elt) implied the outer data
     region held inner dope structs — no M3 producer (heap NEW, fixed->open
     conversion, VALUE copies) builds that, so depth>=2 readers dereferenced
     flat data bytes as dope pointers (p277 OArrsInOArr SEGV, p269 D3..D6). *)
  VAR
    depth   := OpenArrayType.OpenDepth(t);
    eltT    := OpenArrayType.NonopenEltType(t);
    eltMsir : MSIR.T;
    eltPack : INTEGER;
  BEGIN
    IF depth <= 0 THEN RETURN NIL END;
    eltMsir := Translate(eltT);
    IF eltMsir = NIL THEN RETURN NIL END;
    (* Element storage-width override, mirroring TranslateFixedArray: when the
       packed element width differs from the natural scalar width AND is a whole
       number of bytes, use TI(eltPack) so elem_addr GEP strides match memory
       (e.g. BITS 16 FOR [0..N] stored 2 bytes, natural i64).  Sub-byte packs
       keep the nominal element type — bit-addressed access goes through
       Extract/InsertBitFieldDyn which ignores the element type entirely. *)
    eltPack := OpenArrayType.EltPack(t);
    IF eltPack >= Target.Byte AND eltPack MOD Target.Byte = 0
       AND MSIR.BitWidth(eltMsir) > 0 AND eltPack # MSIR.BitWidth(eltMsir) THEN
      eltMsir := MSIR.TI(eltPack);
    END;
    VAR r := MSIR.TOpenArray(depth, eltMsir);
    BEGIN
      (* for the type table (O24): its GlobalUID, and a stride MSIR's
         element type does not say (elements packed off a byte) *)
      MSIR.SetTypeUID(r, Type.GlobalUID(t));
      IF eltPack MOD Target.Byte # 0 THEN MSIR.SetArrayStride(r, eltPack) END;
      NoteType(t);
      RETURN r;
    END;
  END TranslateOpenArray;

PROCEDURE ByteArrayFallback(t: Type.T): MSIR.T =
  (* Return [N x i8] for a type whose contents can't be directly represented.
     Used for packed arrays/records so variables are bound even when
     element-level access will emit a more-specific abandon.
     INVARIANT: callers detect ByteArrayFallback outputs by checking
     ArrayType.EltsAreBitAddressed on the M3 source type, NOT by inspecting
     the MSIR element kind (I8), because ARRAY OF BYTE-SIZED-T also produces
     [N x i8] naturally (e.g. ARRAY OF CHAR → [N x w8], ARRAY OF BYTE → [N x i8]
     after eltPack override in TranslateFixedArray).  The M3 predicate is the
     only reliable discriminant.  See SubscriptExpr.CompileLV for usage. *)
  VAR tinfo: Type.Info;  nb: INTEGER;
  BEGIN
    EVAL Type.CheckInfo(t, tinfo);
    nb := (tinfo.size + Target.Byte - 1) DIV Target.Byte;
    (* A type of no bits (ARRAY [1..0] OF BITS 4 FOR ..., or a record of
       such) is [0 x i8]: a type like any other, with values, variables and
       fields, as an empty array of byte-sized elements is [0 x T]. *)
    IF nb < 0 THEN RETURN NIL END;
    VAR r := MSIR.TFixedArray(nb, MSIR.TI(Target.Byte));
    BEGIN
      MSIR.SetTypeAlign(r, tinfo.alignment);
      MSIR.SetTypeWhole(r, CanMix(t));
      (* the type table describes the record or array the bytes hold (O24) *)
      NoteType(t);
      IF tinfo.class = Type.Class.Record THEN
        MSIR.SetTypeUID(r, Type.GlobalUID(t));
        MSIR.SetRecordBytes(r, HeldBytes(t, nb)^);
      END;
      RETURN r;
    END;
  END ByteArrayFallback;

(* What the nb bytes of record t hold (MSIR.SetRecordBytes): each REAL,
   LONGREAL and EXTENDED that is aligned as C aligns one, and the runs of
   bytes that the other fields are in.  One that is not aligned is bytes in
   C too (M3C).  C passes a record of more than MaxC bytes by address or on
   the stack, whatever is in it, so of a larger one this says only that it
   is all bytes. *)
CONST MaxC = 32;  (* four LONGREALs in registers, on AArch64 *)

PROCEDURE HeldBytes(t: Type.T;  nb: INTEGER): REF ARRAY OF MSIR.Field =
  TYPE What = {Padding, Bytes, Float, More};  (* More: of a Float *)
  VAR what := ARRAY [0 .. MaxC - 1] OF What {What.Padding, ..};
      size := ARRAY [0 .. MaxC - 1] OF INTEGER {0, ..};  (* Float: its bits *)
      r := NEW(REF ARRAY OF MSIR.Field, MAX(MIN(nb, MaxC), 1));
      n := 0;  k, end: INTEGER;  res: REF ARRAY OF MSIR.Field;

  PROCEDURE Hold(mt: MSIR.T;  at, bytes: INTEGER) =
    BEGIN
      r[n] := MSIR.Field{name := "", type := mt, offset := at * Target.Byte,
                         bitSize := bytes * Target.Byte};
      INC(n);
    END Hold;

  PROCEDURE Fill(at, bits: INTEGER;  w: What) =
    BEGIN
      FOR i := at DIV Target.Byte TO (at + bits - 1) DIV Target.Byte DO
        what[i] := w;
      END;
    END Fill;

  PROCEDURE Float(at, bits, align: INTEGER) =
    BEGIN
      IF at MOD align # 0 THEN Fill(at, bits, What.Bytes);  RETURN END;
      Fill(at, bits, What.More);
      what[at DIV Target.Byte] := What.Float;
      size[at DIV Target.Byte] := bits;
    END Float;

  PROCEDURE Note(t: Type.T;  at: INTEGER) =
    VAR info, binfo: Type.Info;  base := Type.Base(t);  v: Value.T;
        f: Field.Info;  index, elt: Type.T;  pack: INTEGER;
    BEGIN
      EVAL Type.CheckInfo(t, info);
      IF info.size <= 0 THEN RETURN END;
      EVAL Type.CheckInfo(base, binfo);
      CASE binfo.class OF
      | Type.Class.Real     => Float(at, info.size, Target.Real.align);
      | Type.Class.Longreal => Float(at, info.size, Target.Longreal.align);
      | Type.Class.Extended => Float(at, info.size, Target.Extended.align);
      | Type.Class.Record =>
          EVAL RecordType.Split(base, v);
          WHILE v # NIL DO
            Field.Split(v, f);
            Note(f.type, at + f.offset);
            v := v.next;
          END;
      | Type.Class.Array =>
          EVAL ArrayType.Split(base, index, elt);
          pack := ArrayType.EltPack(base);
          IF pack > 0 THEN
            FOR i := 0 TO binfo.size DIV pack - 1 DO
              Note(elt, at + i * pack);
            END;
          END;
      ELSE Fill(at, info.size, What.Bytes);
      END;
    END Note;

  BEGIN
    IF nb > MaxC THEN
      Hold(MSIR.TFixedArray(nb, MSIR.TI(Target.Byte)), 0, nb);
    ELSE
      Note(t, 0);
      k := 0;
      WHILE k < nb DO
        end := k + 1;
        CASE what[k] OF
        | What.Float => Hold(MSIR.TF(size[k]), k, size[k] DIV Target.Byte);
        | What.Bytes =>
            WHILE end < nb AND what[end] = What.Bytes DO INC(end) END;
            Hold(MSIR.TFixedArray(end - k, MSIR.TI(Target.Byte)), k, end - k);
        | What.Padding, What.More => (* nothing *)
        END;
        k := end;
      END;
    END;
    res := NEW(REF ARRAY OF MSIR.Field, n);
    res^ := SUBARRAY(r^, 0, n);
    RETURN res;
  END HeldBytes;

PROCEDURE TranslateFixedArray(t: Type.T): MSIR.T =
  VAR
    indexT, eltT : Type.T;
    nElts        : INTEGER;
    eltMsir      : MSIR.T;
    eltPack      : INTEGER;
    lo, hi       : Target.Int;
    loI          : INTEGER;
  BEGIN
    FOR k := 0 TO cacheN - 1 DO
      IF cache[k].key = t THEN RETURN cache[k].val END;
    END;
    IF NOT ArrayType.Split(t, indexT, eltT) THEN RETURN NIL END;
    IF indexT = NIL THEN RETURN NIL END;  (* open: should not reach here *)
    IF NOT TInt.ToInt(Type.Number(indexT), nElts) THEN RETURN NIL END;
    loI := 0;
    IF Type.GetBounds(indexT, lo, hi) THEN
      IF NOT TInt.ToInt(lo, loI) THEN loI := 0 END;
    END;
    IF ArrayType.EltsAreBitAddressed(t) THEN
      (* Sub-byte elements: fall back to [N x i8] so the variable can be
         bound; element-level access will emit a more-specific abandon. *)
      RETURN ByteArrayFallback(t);
    END;
    eltMsir := Translate(eltT);
    IF eltMsir = NIL THEN
      (* Element type (e.g. a packed sub-array) not directly translatable:
         fall back to [N x i8] for the same reason. *)
      RETURN ByteArrayFallback(t);
    END;
    eltPack := ArrayType.EltPack(t);
    IF eltPack > 0 AND MSIR.BitWidth(eltMsir) > 0
                   AND eltPack # MSIR.BitWidth(eltMsir) THEN
      (* Actual storage width differs from the natural expression type.
         Use the packed width so GEP strides match actual memory layout.
         This covers BITS-annotated packed types AND compact subranges like
         [0..255] (which CM3 stores as a byte without an explicit BITS annotation)
         and BOOLEAN (enum size=8 stored in a byte, but Translate gives i1).
         Guard: only override scalar element types (BitWidth > 0).  For aggregate
         element types (FixedArray, GcRef, …) BitWidth = -1; their natural MSIR
         size already matches EltPack, so no override is needed — and replacing
         them with TI(eltPack) destroys type info needed for nested subscripts. *)
      eltMsir := MSIR.TI(eltPack);
    END;
    VAR result := MSIR.TFixedArray(nElts, eltMsir);
    BEGIN
      MSIR.SetTypeUID(result, Type.GlobalUID(t));
      NoteType(t);  (* for the type table (O24) *)
      VAR ainfo: Type.Info;
      BEGIN
        EVAL Type.CheckInfo(t, ainfo);
        MSIR.SetTypeAlign(result, ainfo.alignment);
        MSIR.SetTypeWhole(result, CanMix(t));
      END;
      IF loI # 0 THEN MSIR.SetFixedArrayLo(result, loI) END;
      IF RoomInCache() THEN
        cache[cacheN].key := t;  cache[cacheN].val := result;
        INC(cacheN);
      END;
      RETURN result;
    END;
  END TranslateFixedArray;

PROCEDURE IsPointer (mt: MSIR.T): BOOLEAN =
  BEGIN
    RETURN mt # NIL AND (MSIR.Kind (mt) = MSIR.TypeKind.Ptr
                         OR MSIR.Kind (mt) = MSIR.TypeKind.GcRef
                         OR MSIR.Kind (mt) = MSIR.TypeKind.GcSlot);
  END IsPointer;

PROCEDURE ComputeType(t: Type.T): MSIR.T =
  (* ZType: ZWidth(t) for any ordinal (BOOLEAN, CHAR, WIDECHAR, enumerations,
     subranges, LONGINT); Translate(t) otherwise.  See MSIRType.i3. *)
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    IF Type.IsOrdinal(t) THEN RETURN MSIR.TI(ZWidth(t)) END;
    RETURN Translate(t);
  END ComputeType;

PROCEDURE SetT(size: INTEGER): MSIR.T =
  BEGIN
    IF size > Target.Word.size THEN RETURN MSIR.TWideSet(size) END;
    RETURN MSIR.TI(size);
  END SetT;

PROCEDURE ZWidth(t: Type.T): INTEGER =
  BEGIN
    IF Type.Base(t) = LInt.T THEN RETURN Target.Longint.size END;
    RETURN Target.Integer.size;
  END ZWidth;

PROCEDURE FieldType(t: Type.T): MSIR.T =
  VAR ft := Translate(t);  info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo(t, info);
    IF ft # NIL AND info.size > 0 AND MSIR.BitWidth(ft) > 0
                AND info.size # MSIR.BitWidth(ft) THEN
      ft := MSIR.TI(info.size);
    END;
    RETURN ft;
  END FieldType;

PROCEDURE TranslateResult(t: Type.T): MSIR.T =
  BEGIN
    IF t = NIL THEN RETURN MSIR.TVoid() END;
    (* CG-faithful: a procedure result is the type's NATURAL (MType) width with
       signedness, exactly like CG's ProcType.CGResult = CGType(in_memory).  The
       callee's ReturnStmt narrows the i64 (ZType) computation value to this
       width (its INarrow branch), and every call site widens the result back to
       ZType (CoerceToMSIR, SExt/ZExt by the MType kind) — the same MType<->ZType
       discipline as memory stores/loads.  This is required for correctness of
       calls to <*EXTERNAL*> C functions returning sub-word ints (int8_t etc.),
       whose ABI returns only the natural width; declaring the call i64 read
       garbage upper bits (m3tests p228).
       Translate already encodes signedness (signed subrange -> TI, non-negative
       -> TW).  An enum yields TEnum (kind Enum, outside I1..W64), which would
       stop ReturnStmt's narrow branch from firing — so map it to a same-width
       unsigned TW (enum values are 0..n-1). *)
    IF Type.IsOrdinal(t) THEN
      VAR mt := Translate(t);
      BEGIN
        IF mt # NIL AND MSIR.Kind(mt) = MSIR.TypeKind.Enum THEN
          mt := MSIR.TW(MSIR.BitWidth(mt));
        END;
        RETURN mt;
      END;
    END;
    RETURN Translate(t);
  END TranslateResult;

(*------------------------------------------------------------ debug types *)

PROCEDURE DbgCached (t: Type.T): MSIR.DbgT =
  BEGIN
    FOR k := 0 TO dcacheN - 1 DO
      IF dcache[k].key = t THEN RETURN dcache[k].val END;
    END;
    RETURN NIL;
  END DbgCached;

PROCEDURE DbgReplace (t: Type.T;  d: MSIR.DbgT) =
  BEGIN
    FOR k := 0 TO dcacheN - 1 DO
      IF dcache[k].key = t THEN dcache[k].val := d;  RETURN END;
    END;
    DbgRemember(t, d);
  END DbgReplace;

PROCEDURE DbgRemember (t: Type.T;  d: MSIR.DbgT) =
  BEGIN
    IF RoomInDbgCache() THEN
      dcache[dcacheN].key := t;  dcache[dcacheN].val := d;  INC(dcacheN);
    END;
  END DbgRemember;

(* A translation already made for t or its base, or NIL: never a new one,
   so that describing a type has no side effects. *)
PROCEDURE TranslatedAlready (t: Type.T): MSIR.T =
  VAR b := Type.Base(t);
  BEGIN
    FOR k := 0 TO cacheN - 1 DO
      IF cache[k].key = t OR cache[k].key = b THEN RETURN cache[k].val END;
    END;
    RETURN NIL;
  END TranslatedAlready;

PROCEDURE DbgObject (t: Type.T): MSIR.DbgT =
  (* A reference to the structure: the lowering builds an object's
     structure as the referent of a reference. *)
  VAR r := Translate(t);
  BEGIN
    IF r # NIL AND MSIR.Kind(r) IN SET OF MSIR.TypeKind{MSIR.TypeKind.Ptr,
                                                       MSIR.TypeKind.GcRef} THEN
      r := MSIR.EltType(r);
    END;
    IF r = NIL OR MSIR.Kind(r) # MSIR.TypeKind.Object THEN RETURN NIL END;
    RETURN MSIR.DbgFromType(MSIR.TGcRef(r));
  END DbgObject;

PROCEDURE NameOf (t: Type.T;  default: TEXT): TEXT =
  (* The qualified name a user's named type was declared with
     ("Main.T", as its typecell names it, so a debugger can map one to
     the other), or a builtin's, which Tipe.Define records in the type
     itself.  (For user types that record is made only when the target
     asks for type names, as the C backend does, so they are named from
     the NamedType node.) *)
  VAR v: Value.T;  id: M3ID.T;
  BEGIN
    IF NamedType.SplitV(t, v) AND v # NIL THEN
      RETURN Value.GlobalName(v, dots := TRUE);
    END;
    Type.Typename(t, id);
    IF id # M3ID.NoID THEN RETURN Dotted(M3ID.ToText(id)) END;
    RETURN default;
  END NameOf;

PROCEDURE Dotted (raw: TEXT): TEXT =
  (* "Module__Name" as "Module.Name" *)
  VAR i := 0;  n := Text.Length(raw);
  BEGIN
    WHILE i + 1 < n DO
      IF Text.GetChar(raw, i) = '_' AND Text.GetChar(raw, i + 1) = '_' THEN
        RETURN Text.Sub(raw, 0, i) & "." & Text.Sub(raw, i + 2);
      END;
      INC(i);
    END;
    RETURN raw;
  END Dotted;

PROCEDURE DbgType(t: Type.T): MSIR.DbgT =
  VAR d: MSIR.DbgT;  u, b: Type.T;  info: Type.Info;  name: TEXT;
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    d := DbgCached(t);
    IF d # NIL THEN RETURN d END;
    u := Type.StripPacked(t);     (* renaming and packing, not subranges *)
    u := Type.CheckInfo(u, info);
    name := NameOf(t, NIL);
    IF info.class = Type.Class.Record OR info.class = Type.Class.Enum THEN
      (* One description however the type is reached, named or not; a name
         seen on any route is kept. *)
      d := DbgCached(u);
      IF d # NIL THEN
        IF name # NIL AND Text.Length(MSIR.DbgName(d)) = 0 THEN
          MSIR.DbgSetName(d, name);
        END;
        DbgRemember(t, d);
        RETURN d;
      END;
    END;
    CASE info.class OF
    | Type.Class.Integer =>
        d := MSIR.DbgBasic(Pick(name, "INTEGER"), MSIR.DbgEncoding.Signed, info.size);
    | Type.Class.Longint =>
        d := MSIR.DbgBasic(Pick(name, "LONGINT"), MSIR.DbgEncoding.Signed, info.size);
    | Type.Class.Real =>
        d := MSIR.DbgBasic(Pick(name, "REAL"), MSIR.DbgEncoding.Float, info.size);
    | Type.Class.Longreal =>
        d := MSIR.DbgBasic(Pick(name, "LONGREAL"), MSIR.DbgEncoding.Float, info.size);
    | Type.Class.Extended =>
        d := MSIR.DbgBasic(Pick(name, "EXTENDED"), MSIR.DbgEncoding.Float, info.size);
    | Type.Class.Subrange =>
        VAR lo, hi: Target.Int;  ok := Type.GetBounds(u, lo, hi);
            enc := MSIR.DbgEncoding.Signed;
        BEGIN
          b := Type.Base(u);
          IF ok AND TInt.LE(TInt.Zero, lo) THEN enc := MSIR.DbgEncoding.Unsigned END;
          IF b = Int.T OR b = LInt.T THEN
            d := MSIR.DbgBasic(Pick(name, Bounds(ok, lo, hi)), enc, info.size);
          ELSE  (* a subrange of an enumeration or CHAR *)
            d := MSIR.DbgAlias(Pick(name, Bounds(ok, lo, hi)), DbgType(b));
          END;
          IF ok THEN MSIR.DbgSetSubrange(d, lo, hi, Type.GlobalUID(b)) END;
        END;
    | Type.Class.Enum =>
        IF u = Bool.T THEN
          d := MSIR.DbgBasic("BOOLEAN", MSIR.DbgEncoding.Boolean, info.size);
        ELSIF u = Charr.T THEN
          d := MSIR.DbgBasic("CHAR", MSIR.DbgEncoding.Char, info.size);
        ELSIF u = WCharr.T THEN
          d := MSIR.DbgBasic("WIDECHAR", MSIR.DbgEncoding.Unsigned, info.size);
        ELSE
          VAR n := EnumType.NumElts(u);
              ls := NEW(REF ARRAY OF TEXT, MAX(n, 0));
              v := EnumType.EltList(u);
              i := 0;
          BEGIN
            WHILE v # NIL AND i < n DO
              ls[i] := M3ID.ToText(Value.CName(v));  v := v.next;  INC(i);
            END;
            d := MSIR.DbgEnum(Pick(name, ""), info.size, ls^);
            IF u # t THEN DbgRemember(u, d) END;
          END;
        END;
    | Type.Class.Record =>
        VAR fields: Value.T;  v: Value.T;  n := 0;  finfo: Field.Info;
            fti: Type.Info;
        BEGIN
          d := MSIR.DbgStruct(Pick(name, ""), info.size);
          DbgRemember(t, d);       (* before the fields: recursive types *)
          IF u # t THEN DbgRemember(u, d) END;
          IF RecordType.Split(u, fields) THEN
            v := fields;
            WHILE v # NIL DO INC(n);  v := v.next END;
            VAR fs := NEW(REF ARRAY OF MSIR.DbgField, n);
            BEGIN
              v := fields;
              FOR i := 0 TO n - 1 DO
                Field.Split(v, finfo);
                EVAL Type.CheckInfo(finfo.type, fti);
                fs[i].name := M3ID.ToText(finfo.name);
                IF fs[i].name = NIL THEN fs[i].name := "" END;
                fs[i].type := DbgType(finfo.type);
                fs[i].bitOffset := finfo.offset;
                fs[i].bitSize := fti.size;
                v := v.next;
              END;
              MSIR.DbgStructSetFields(d, fs^);
            END;
          END;
          NoteUID(d, t);
          RETURN d;
        END;
    | Type.Class.Array =>
        VAR index, elt: Type.T;  lo, hi: Target.Int;  loI, n: INTEGER;
        BEGIN
          IF ArrayType.Split(u, index, elt) AND index # NIL
             AND Type.GetBounds(index, lo, hi)
             AND TInt.ToInt(lo, loI) AND TInt.ToInt(Type.Number(index), n) THEN
            d := MSIR.DbgArray(DbgType(elt), loI, n);
            VAR ei: Type.Info;
            BEGIN
              (* an element packed narrower than its type (BITS n FOR T) *)
              EVAL Type.CheckInfo(Type.StripPacked(elt), ei);
              IF ArrayType.EltPack(u) # ei.size THEN
                MSIR.DbgSetArrayStride(d, ArrayType.EltPack(u));
              END;
            END;
            NoteUID(d, t);  (* the array's own UID, named or not *)
            IF name # NIL THEN d := MSIR.DbgAlias(name, d) END;
          ELSE
            d := MSIR.DbgPointer(Pick(name, ""), NIL);
          END;
        END;
    | Type.Class.OpenArray =>
        (* the lowering's dope type needs only the rank *)
        d := MSIR.DbgFromType(MSIR.TOpenArray(OpenArrayType.OpenDepth(u),
                                              MSIR.TVoid()));
        DbgRemember(t, d);       (* before the element: recursive types *)
        VAR elt: Type.T;
        BEGIN
          IF OpenArrayType.Split(u, elt) AND elt # NIL THEN
            MSIR.DbgSetOpenOf(d, DbgType(elt));
            VAR ei: Type.Info;
            BEGIN
              (* an element packed narrower than its type *)
              EVAL Type.CheckInfo(Type.StripPacked(elt), ei);
              IF OpenArrayType.OpenDepth(u) = 1
                 AND OpenArrayType.EltPack(u) # ei.size THEN
                MSIR.DbgSetArrayStride(d, OpenArrayType.EltPack(u));
              END;
            END;
          END;
        END;
        NoteUID(d, t);             (* the open array's own UID, named or not *)
        IF name # NIL THEN
          d := MSIR.DbgAlias(name, d);
          NoteUID(d, t);
          DbgReplace(t, d);
        END;
    | Type.Class.Object =>
        (* a reference to the object type's translation, if there is one *)
        VAR mt := TranslatedAlready(u);
        BEGIN
          IF mt # NIL AND MSIR.Kind(mt) = MSIR.TypeKind.Object THEN
            d := MSIR.DbgFromType(MSIR.TGcRef(mt));
          ELSIF mt # NIL THEN
            d := MSIR.DbgFromType(mt);
          ELSE
            d := MSIR.DbgPointer(Pick(name, ""), NIL);
          END;
          (* before the fields, which may refer to this type *)
          DbgRemember(t, d);
          NoteUID(d, t);
          AttachObject(d, u);
          IF MSIR.DbgObject(d) # NIL AND MSIR.DbgObject(d).name = NIL THEN
            MSIR.DbgObject(d).name := name;
          END;
          RETURN d;
        END;
    | Type.Class.Ref =>
        VAR target: Type.T;
        BEGIN
          d := MSIR.DbgPointer(Pick(name, ""), NIL);
          DbgRemember(t, d);       (* before the target: recursive types *)
          VAR traced: BOOLEAN;  brand: TEXT;
          BEGIN
            IF RefType.Detail(u, traced, brand) THEN
              MSIR.DbgSetRef(d, traced, brand);
            END;
          END;
          IF RefType.Split(u, target) AND target # NIL THEN
            MSIR.DbgSetBase(d, DbgType(target));
          END;
          NoteUID(d, t);
          IF name # NIL THEN
            (* debuggers ignore a name on a pointer type: a typedef keeps it *)
            d := MSIR.DbgAlias(name, d);
            NoteUID(d, t);
            DbgReplace(t, d);
          END;
          RETURN d;
        END;
    | Type.Class.Opaque =>
        (* Its revelation is not looked up: that would mark it used.  A
           typedef keeps its name visible to debuggers, which ignore a name
           on a pointer type.  An alias of a builtin (Text.T) takes the
           builtin's name, TEXT, which the debugger shims recognise. *)
        VAR id: M3ID.T;
        BEGIN
          (* a builtin's own name (TEXT for Text.T) *)
          Type.Typename(u, id);
          IF id # M3ID.NoID THEN name := Dotted(M3ID.ToText(id)) END;
        END;
        d := MSIR.DbgPointer("", NIL);
        IF name # NIL THEN d := MSIR.DbgAlias(name, d) END;
    | Type.Class.Procedure =>
        d := MSIR.DbgProc(Pick(name, ""));
        DbgRemember(t, d);       (* before the signature: recursive types *)
        NoteUID(d, t);
        AttachSignature(d, u);
    | Type.Class.Set =>
        IF info.size <= Target.Integer.size THEN
          d := MSIR.DbgBasic(Pick(name, "SET"), MSIR.DbgEncoding.Unsigned, info.size);
        ELSE
          d := MSIR.DbgArray(MSIR.DbgBasic("SET", MSIR.DbgEncoding.Unsigned,
                                           Target.Byte),
                             0, info.size DIV Target.Byte);
          IF name # NIL THEN d := MSIR.DbgAlias(name, d) END;
        END;
        VAR range: Type.T;
        BEGIN
          IF SetType.Split(u, range) AND range # NIL THEN
            MSIR.DbgSetSetOf(d, DbgType(range));
          END;
        END;
    ELSE
        RETURN NIL;
    END;
    DbgRemember(t, d);
    NoteUID(d, t);
    RETURN d;
  END DbgType;

(* The signature of the procedure type u, as ProcType.Compiler declares it
   to M3CG: set on d, its debug type. *)
PROCEDURE AttachSignature (d: MSIR.DbgT;  u: Type.T) =
  VAR sig := NEW(MSIR.DbgProcSig);  v: Value.T;  n := 0;  fi: Formal.Info;
      r := ProcType.Result(u);  ex := ProcType.Raises(u);  e: ESet.EList;
  BEGIN
    IF r # NIL AND NOT ProcType.LargeResult(r) THEN sig.result := DbgType(r) END;
    v := ProcType.Formals(u);
    WHILE v # NIL DO INC(n);  v := v.next END;
    sig.formals := NEW(REF ARRAY OF MSIR.DbgFormal, n);
    v := ProcType.Formals(u);
    FOR k := 0 TO n - 1 DO
      Formal.Split(v, fi);
      sig.formals[k].name := M3ID.ToText(fi.name);
      sig.formals[k].type := DbgType(fi.type);
      sig.formals[k].byRef := fi.mode # Formal.Mode.mVALUE
                              OR OpenArrayType.Is(fi.type);
      v := v.next;
    END;
    sig.raisesAny := ESet.RaisesAny(ex);
    IF NOT sig.raisesAny THEN
      n := 0;  e := ESet.ListE(ex);
      WHILE e # NIL DO INC(n);  e := e.next END;
      sig.raises := NEW(REF ARRAY OF TEXT, n);
      e := ESet.ListE(ex);
      FOR k := 0 TO n - 1 DO
        sig.raises[k] := Value.GlobalName(e.e);  e := e.next;
      END;
    END;
    sig.callConv := ProcType.CallConv(u).m3cg_id;
    MSIR.DbgSetProcSig(d, sig);
  END AttachSignature;

(* What M3CG's declare_object needs of the object type u (B73): set on d,
   the debug type of a reference to it, for MSIRToM3CG. *)
PROCEDURE AttachObject (d: MSIR.DbgT;  u: Type.T) =
  VAR super: Type.T;  brand: TEXT;  traced: BOOLEAN;
      fs, fo, mo, n := 0;  v: Value.T;  fi: Field.Info;  ti: Type.Info;
      mi: Method.Info;  o: MSIR.DbgObj;
  BEGIN
    IF d = NIL OR MSIR.DbgObject(d) # NIL THEN RETURN END;
    IF NOT ObjectType.Detail(u, super, brand, traced, fs, fo, mo) THEN RETURN END;
    o := NEW(MSIR.DbgObj, brand := brand, traced := traced, fieldSize := fs,
             fieldOffset := fo, methodOffset := mo);
    MSIR.DbgSetObject(d, o);    (* before the fields: cycles *)
    IF super # NIL THEN
      o.superUID := Type.GlobalUID(super);
      o.super := DbgType(super);
    END;
    v := ObjectType.FieldList(u);
    WHILE v # NIL DO INC(n);  v := v.next END;
    o.fields := NEW(REF ARRAY OF MSIR.DbgField, n);
    v := ObjectType.FieldList(u);
    FOR k := 0 TO n - 1 DO
      Field.Split(v, fi);
      EVAL Type.CheckInfo(fi.type, ti);
      o.fields[k] := MSIR.DbgField{name := M3ID.ToText(fi.name),
                                   type := DbgType(fi.type),
                                   bitOffset := fi.offset, bitSize := ti.size};
      v := v.next;
    END;
    (* its own new methods, as ObjectType.Compiler declared them *)
    n := 0;  v := ObjectType.MethodList(u);
    WHILE v # NIL DO
      Method.SplitX(v, mi);
      IF NOT mi.override THEN INC(n) END;
      v := v.next;
    END;
    o.methods := NEW(REF ARRAY OF MSIR.DbgMethod, n);
    n := 0;  v := ObjectType.MethodList(u);
    WHILE v # NIL DO
      Method.SplitX(v, mi);
      IF NOT mi.override THEN
        o.methods[n] := MSIR.DbgMethod{name := M3ID.ToText(mi.name),
                                       sig := DbgType(mi.signature)};
        INC(n);
      END;
      v := v.next;
    END;
  END AttachObject;

(* The UID of the type d describes, for the m3.uid annotation. *)
PROCEDURE NoteUID (d: MSIR.DbgT;  t: Type.T) =
  BEGIN
    IF d # NIL AND MSIR.DbgUID(d) = 0 THEN
      MSIR.DbgSetUID(d, Type.GlobalUID(t));
    END;
  END NoteUID;

PROCEDURE Pick (name, default: TEXT): TEXT =
  BEGIN
    IF name # NIL THEN RETURN name END;
    RETURN default;
  END Pick;

PROCEDURE Bounds (ok: BOOLEAN;  READONLY lo, hi: Target.Int): TEXT =
  VAR l, h: INTEGER;
  BEGIN
    IF ok AND TInt.ToInt(lo, l) AND TInt.ToInt(hi, h) THEN
      RETURN "[" & Fmt.Int(l) & ".." & Fmt.Int(h) & "]";
    END;
    RETURN "INTEGER";
  END Bounds;

(*------------------------------------------------- procedure signatures *)

(* The MSIR parameter for a formal of MSIR type pt.  VAR and READONLY
   formals are passed by reference (a READONLY one, scalar or not, as the C
   backend and Formal.EmitArg pass it, so a READONLY designator
   aliases its actual, p031); a VALUE open array by the address of its
   dope; a large VALUE formal Copied, by the address of its actual, unless
   it is a record and the procedure a C function (cabi), which takes it by
   value as C does (CRecord).  A definition, its closure shim and its
   stub share it, so a definition and its callers agree on the
   signature. *)
PROCEDURE FormalParam(READONLY info: Formal.Info;  pt: MSIR.T;
                      cabi := FALSE): MSIR.Param =
  VAR p: MSIR.Param;
  BEGIN
    p.name := "a." & M3ID.ToText(info.name);
    CASE info.mode OF
    | Formal.Mode.mVALUE =>
        p.mode := MSIR.ParamMode.ByValue;
        IF MSIR.Kind(pt) = MSIR.TypeKind.OpenArray THEN
          p.type := MSIR.TPtr(pt);
        ELSIF MSIR.IsLarge(pt) AND NOT (cabi AND CRecord(pt)) THEN
          p.mode := MSIR.ParamMode.Copied;  p.type := MSIR.TPtr(pt);
        ELSE
          p.type := pt;
        END;
    | Formal.Mode.mVAR =>
        p.mode := MSIR.ParamMode.Var;       p.type := MSIR.TPtr(pt);
    | Formal.Mode.mREADONLY =>
        p.mode := MSIR.ParamMode.Readonly;  p.type := MSIR.TPtr(pt);
    END;
    RETURN p;
  END FormalParam;

PROCEDURE Params(formals: Value.T;  cabi := FALSE): REF ARRAY OF MSIR.Param =
  VAR n := 0;  f := formals;  info: Formal.Info;  r: REF ARRAY OF MSIR.Param;
  BEGIN
    WHILE f # NIL DO INC(n);  f := f.next END;
    r := NEW(REF ARRAY OF MSIR.Param, n);
    f := formals;
    FOR i := 0 TO n - 1 DO
      Formal.Split(f, info);
      VAR pt := TranslateVar(info.type);
      BEGIN
        IF pt = NIL THEN RETURN NIL END;
        r[i] := FormalParam(info, pt, cabi);
      END;
      f := f.next;
    END;
    RETURN r;
  END Params;

PROCEDURE ArgModes(formals: Value.T;  n: INTEGER): REF ARRAY OF MSIR.ParamMode =
  VAR r := NEW(REF ARRAY OF MSIR.ParamMode, n);  info: Formal.Info;
      pt: MSIR.T;
  BEGIN
    FOR k := 0 TO n - 1 DO
      r[k] := MSIR.ParamMode.ByValue;
      IF formals # NIL THEN
        Formal.Split(formals, info);
        pt := TranslateVar(info.type);
        IF pt # NIL THEN r[k] := FormalParam(info, pt).mode END;
        formals := formals.next;
      END;
    END;
    RETURN r;
  END ArgModes;

PROCEDURE CallConv(procType: Type.T): MSIR.CallingConvention =
  VAR cc: Target.CallingConvention := NIL;
  BEGIN
    IF procType # NIL THEN cc := ProcType.CallConv(procType) END;
    IF cc # NIL AND cc.m3cg_id = 1 THEN
      RETURN MSIR.CallingConvention.WinAPI;
    END;
    RETURN MSIR.CallingConvention.M3;
  END CallConv;

PROCEDURE ResultByRef(resultT: MSIR.T;  cabi := FALSE): BOOLEAN =
  BEGIN
    RETURN MSIR.IsLarge(resultT) AND NOT (cabi AND CRecord(resultT));
  END ResultByRef;

(* C has no array or set values (an array formal is a pointer), so a C
   function takes and returns those as a Modula-3 procedure does, by
   address. *)
PROCEDURE CRecord(t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIR.IsRecord(t);
  END CRecord;

PROCEDURE MarkExternal(p: MSIR.Proc;  procType: Type.T) =
  VAR f := ProcType.Formals(procType);  info: Formal.Info;  k := 0;
      res := ProcType.Result(procType);
  BEGIN
    MSIR.ProcSetExternal(p, TRUE);
    WHILE f # NIL DO
      Formal.Split(f, info);
      IF info.mode = Formal.Mode.mVALUE AND IsAggType(info.type) THEN
        MSIR.SetParamDbgType(p, k, DbgType(info.type));
      END;
      INC(k);  f := f.next;
    END;
    IF res # NIL AND IsAggType(res) THEN
      MSIR.ProcSetResultDbg(p, DbgType(res));
    END;
  END MarkExternal;

(* A record or array type, which M3 passes by address. *)
PROCEDURE IsAggType(t: Type.T): BOOLEAN =
  VAR mt := TranslateVar(t);
  BEGIN
    RETURN mt # NIL AND MSIR.Kind(mt) IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.Struct, MSIR.TypeKind.FixedArray };
  END IsAggType;

(*----------------------------------------------------------- bit fields *)

PROCEDURE BitsOf(t: Type.T): MSIRBitLoc.Bits =
  VAR v: MSIRBitLoc.Bits;  info: Type.Info;  base: Type.T;  lo, hi: Target.Int;
  BEGIN
    v.type := Translate(t);
    IF v.type # NIL
       AND (MSIR.Kind(v.type) = MSIR.TypeKind.Struct
            OR MSIR.Kind(v.type) = MSIR.TypeKind.FixedArray) THEN
      EVAL Type.CheckInfo(Type.StripPacked(t), info);
      IF info.size > 0 THEN v.bytes := (info.size + 7) DIV 8 END;
    ELSE
      base := Type.StripPacked(t);  (* need not be packed itself *)
      v.natural := Translate(base);
      v.zt := ComputeType(base);
      v.signed := Type.GetBounds(base, lo, hi) AND TInt.LT(lo, TInt.Zero);
    END;
    RETURN v;
  END BitsOf;

PROCEDURE LoadBitLoc(READONLY loc: MSIRBitLoc.T): MSIR.Value =
  VAR v := MSIRBuilder.ExtractBitLoc(loc, BitsOf(loc.type));  oneByte: BOOLEAN;
  BEGIN
    IF loc.unit # 0 THEN RETURN v END;
    IF loc.idx = NIL
       OR loc.scale MOD Target.Byte = 0 AND loc.scale # 0
       OR loc.scale = 0 AND loc.width MOD Target.Byte = 0 THEN
      (* a run-time part, if any, is of whole bytes *)
      oneByte := loc.bitOff MOD Target.Byte + loc.width <= Target.Byte;
    ELSE
      oneByte := loc.bitOff = 0 AND loc.width > 0
                 AND Target.Byte MOD loc.width = 0
                 AND (loc.scale = 0 OR loc.scale = loc.width);
    END;
    IF NOT oneByte THEN Type.CheckTorn(loc.type, v, inPieces := TRUE) END;
    RETURN v;
  END LoadBitLoc;

(*------------------------------------------------------ field addresses *)

PROCEDURE FieldOf (container: Type.T;  name: M3ID.T): FieldFacts =
  VAR f := FieldFacts {uid := 0, punned := FALSE, name := NIL,
                       slot := MSIR.SlotKind.None, slotUID := 0};
  BEGIN
    IF container # NIL THEN
      f.uid := Type.GlobalUID (Type.Base (container));
      NoteType (container);  (* for the type table (O24) *)
      f.punned := MSIRPuns.IsPunned (container);
    END;
    IF name # M3ID.NoID THEN f.name := M3ID.ToText (name) END;
    IF container # NIL AND name # M3ID.NoID THEN
      f.slot := MSIRPuns.RefKey (FieldTypeOf (container, name), f.slotUID);
    END;
    RETURN f;
  END FieldOf;

(* The type of the field name that container declares, or NIL. *)
PROCEDURE FieldTypeOf (container: Type.T;  name: M3ID.T): Type.T =
  VAR info: Type.Info;  u := Type.CheckInfo (Type.Base (container), info);
      v: Value.T := NIL;  vis: Type.T;  f: Field.Info;
  BEGIN
    CASE info.class OF
    | Type.Class.Record => IF NOT RecordType.LookUp (u, name, v) THEN v := NIL END;
    | Type.Class.Object => IF NOT ObjectType.LookUp (u, name, v, vis) THEN v := NIL END;
    ELSE
    END;
    IF v = NIL OR NOT Field.Is (v) THEN RETURN NIL END;
    Field.Split (v, f);
    RETURN f.type;
  END FieldTypeOf;

(*----------------------------------------------------------- type table *)

(* The types the module's type table must describe (O24), noted while its
   MSIR is built and described at its end (DescribeTypes), when every
   translation the code needed has been made: describing a type translates
   its fields' types, which must not change the order of the translations
   the code itself asks for (MSIRType's object types break cycles by it). *)
VAR
  typeNotes  := NEW (REF ARRAY OF Type.T, 64);
  nTypeNotes := 0;

PROCEDURE NoteType (t: Type.T) =
  VAR bigger: REF ARRAY OF Type.T;
  BEGIN
    IF t = NIL OR MSIREmit.CurrentModule () = NIL THEN RETURN END;
    IF nTypeNotes = NUMBER (typeNotes^) THEN
      bigger := NEW (REF ARRAY OF Type.T, 2 * nTypeNotes);
      SUBARRAY (bigger^, 0, nTypeNotes) := typeNotes^;
      typeNotes := bigger;
    END;
    typeNotes[nTypeNotes] := t;
    INC (nTypeNotes);
  END NoteType;

PROCEDURE DescribeTypes () =
  VAR k := 0;
  BEGIN
    (* describing a type can translate, and so note, more *)
    WHILE k < nTypeNotes DO
      Type.Describe (typeNotes[k]);
      INC (k);
    END;
    nTypeNotes := 0;
  END DescribeTypes;

BEGIN
END MSIRType.
