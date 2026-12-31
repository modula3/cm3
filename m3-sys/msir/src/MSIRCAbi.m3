MODULE MSIRCAbi;

IMPORT MSIR, Target, Text;

TYPE
  TK = MSIR.TypeKind;
  LeafKind = {Int, F32, F64, F128};
  Leaf = RECORD kind: LeafKind;  offset, bytes: INTEGER END;

CONST
  MaxLeaves = 64;   (* enough for any value up to 64 bytes *)

TYPE
  Leaves = RECORD
    n        : INTEGER := 0;
    overflow : BOOLEAN := FALSE;
    a        : ARRAY [0 .. MaxLeaves - 1] OF Leaf;
  END;

(*----------------------------------------------------------- the target *)

PROCEDURE ForTarget (): ABI =
  VAR s := Target.System_name;
  BEGIN
    IF s = NIL THEN RETURN ABI.None END;
    IF Has (s, "_NT") OR Has (s, "MINGW") OR Has (s, "CYGWIN") THEN
      RETURN ABI.None;  (* the Windows conventions *)
    END;
    IF Prefix (s, "AMD64_") THEN RETURN ABI.SysV64 END;
    IF Prefix (s, "ARM64_DARWIN") OR Prefix (s, "ARM64_IOS") THEN
      RETURN ABI.Apple64;
    END;
    IF Prefix (s, "ARM64_") THEN RETURN ABI.AAPCS64 END;
    IF Prefix (s, "S390X_") THEN RETURN ABI.S390X END;
    RETURN ABI.None;
  END ForTarget;

PROCEDURE Prefix (s, p: TEXT): BOOLEAN =
  BEGIN
    RETURN Text.Length (s) >= Text.Length (p)
       AND Text.Equal (Text.Sub (s, 0, Text.Length (p)), p);
  END Prefix;

PROCEDURE Has (s, p: TEXT): BOOLEAN =
  VAR n := Text.Length (p);
  BEGIN
    FOR i := 0 TO Text.Length (s) - n DO
      IF Text.Equal (Text.Sub (s, i, n), p) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END Has;

(*----------------------------------------------------------- the layout *)

PROCEDURE WideIsWords (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIR.BitWidth (t) > Target.Integer.size;
  END WideIsWords;

PROCEDURE ScalarBytes (t: MSIR.T): INTEGER =
  VAR bw := MSIR.BitWidth (t);  b := 1;
  BEGIN
    IF bw <= 0 THEN RETURN Target.Address.bytes END;  (* pointers etc. *)
    WHILE b * 8 < bw DO b := b * 2 END;
    RETURN b;
  END ScalarBytes;

PROCEDURE Size (t: MSIR.T): INTEGER =
  VAR off, a: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN 0 END;
    CASE MSIR.Kind (t) OF
    | TK.Void => RETURN 0;
    | TK.Struct =>
        off := 0;
        FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
          VAR ft := MSIR.StructField (t, i).type;
          BEGIN
            a := Align (ft);
            off := RoundUp (off, a) + Size (ft);
          END;
        END;
        RETURN RoundUp (off, Align (t));
    | TK.FixedArray =>
        RETURN MSIR.FixedArrayLen (t) * Size (MSIR.FixedArrayElt (t));
    | TK.IWide =>
        IF WideIsWords (t) THEN
          RETURN RoundUp (MSIR.BitWidth (t), Target.Integer.size)
                   DIV Target.Integer.size * Target.Integer.bytes;
        END;
        RETURN (MSIR.BitWidth (t) + 7) DIV 8;
    | TK.OpenArray =>
        RETURN Target.Address.bytes
                 + MSIR.OpenArrayRank (t) * Target.Integer.bytes;
    | TK.I1  => RETURN 1;
    | TK.F32 => RETURN 4;
    | TK.F64 => RETURN 8;
    | TK.F128 => RETURN 16;
    ELSE RETURN ScalarBytes (t);
    END;
  END Size;

PROCEDURE Align (t: MSIR.T): INTEGER =
  VAR a: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN 1 END;
    CASE MSIR.Kind (t) OF
    | TK.Struct =>
        a := 1;
        FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
          a := MAX (a, Align (MSIR.StructField (t, i).type));
        END;
        RETURN a;
    | TK.FixedArray =>
        a := Align (MSIR.FixedArrayElt (t));
        IF MSIR.IsRecord (t) THEN
          a := MAX (a, MSIR.TypeAlign (t) DIV Target.Byte);
        END;
        RETURN a;
    | TK.IWide =>
        IF WideIsWords (t) THEN RETURN Target.Integer.bytes END;
        RETURN 1;
    | TK.OpenArray => RETURN Target.Address.bytes;
    | TK.I1  => RETURN 1;
    | TK.F32 => RETURN 4;
    | TK.F64 => RETURN 8;
    | TK.F128 => RETURN 16;
    ELSE RETURN MIN (ScalarBytes (t), 8);
    END;
  END Align;

PROCEDURE RoundUp (n, a: INTEGER): INTEGER =
  BEGIN
    IF a <= 1 THEN RETURN n END;
    RETURN (n + a - 1) DIV a * a;
  END RoundUp;

(* The scalars of a value of type t at byte offset base, in order. *)
PROCEDURE Walk (t: MSIR.T;  base: INTEGER;  VAR l: Leaves) =
  VAR es: INTEGER;  held := MSIR.RecordBytes (t);
  BEGIN
    IF t = NIL OR l.overflow THEN RETURN END;
    IF held # NIL THEN
      FOR i := 0 TO LAST (held^) DO
        Walk (held[i].type, base + held[i].offset DIV 8, l);
      END;
      RETURN;
    END;
    CASE MSIR.Kind (t) OF
    | TK.Void => (* nothing *)
    | TK.Struct =>
        FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
          VAR f := MSIR.StructField (t, i);
          BEGIN
            (* the front end's padding has no name (MSIRType) *)
            IF f.name # NIL AND NOT Text.Equal (f.name, "") THEN
              Walk (f.type, base + f.offset DIV 8, l);
            END;
          END;
        END;
    | TK.FixedArray =>
        es := Size (MSIR.FixedArrayElt (t));
        FOR i := 0 TO MSIR.FixedArrayLen (t) - 1 DO
          Walk (MSIR.FixedArrayElt (t), base + i * es, l);
          IF l.overflow THEN RETURN END;
        END;
    | TK.IWide =>
        IF WideIsWords (t) THEN
          FOR k := 0 TO Size (t) DIV Target.Integer.bytes - 1 DO
            Add (l, LeafKind.Int, base + k * Target.Integer.bytes,
                 Target.Integer.bytes);
          END;
        ELSE
          Add (l, LeafKind.Int, base, Size (t));
        END;
    | TK.OpenArray =>
        Add (l, LeafKind.Int, base, Target.Address.bytes);
        FOR k := 0 TO MSIR.OpenArrayRank (t) - 1 DO
          Add (l, LeafKind.Int, base + Target.Address.bytes
                                  + k * Target.Integer.bytes,
               Target.Integer.bytes);
        END;
    | TK.F32  => Add (l, LeafKind.F32, base, 4);
    | TK.F64  => Add (l, LeafKind.F64, base, 8);
    | TK.F128 => Add (l, LeafKind.F128, base, 16);
    ELSE Add (l, LeafKind.Int, base, Size (t));
    END;
  END Walk;

PROCEDURE Add (VAR l: Leaves;  k: LeafKind;  offset, bytes: INTEGER) =
  BEGIN
    IF l.n >= MaxLeaves THEN l.overflow := TRUE;  RETURN END;
    l.a[l.n].kind := k;  l.a[l.n].offset := offset;  l.a[l.n].bytes := bytes;
    INC (l.n);
  END Add;

PROCEDURE SetPart (VAR info: Info;  k: PartKind;  offset, bytes: INTEGER) =
  BEGIN
    info.parts[info.nParts].kind := k;
    info.parts[info.nParts].offset := offset;
    info.parts[info.nParts].bytes := bytes;
    INC (info.nParts);
    info.extent := MAX (info.extent, offset + bytes);
  END SetPart;

(*------------------------------------------------ System V x86-64 (3.2.3) *)

TYPE Class = {NoClass, Integer, SSE};

(* A value of type t: its parts if it goes in registers, with the
   integer and SSE registers it takes; how = ByVal (Indirect for a result)
   if in memory. *)
PROCEDURE SysV (t: MSIR.T;  isResult: BOOLEAN;  VAR info: Info;
                VAR nInt, nSse: INTEGER): TEXT =
  VAR
    size := Size (t);
    l    : Leaves;
    cls  := ARRAY [0 .. 1] OF Class {Class.NoClass, ..};
    e, lo, n: INTEGER;
    hasF64, f0, f4, hi: BOOLEAN;
  BEGIN
    info := Info {};  nInt := 0;  nSse := 0;
    IF size = 0 THEN RETURN "an empty record" END;
    IF size > 16 THEN RETURN Memory (info, isResult) END;
    Walk (t, 0, l);
    <* ASSERT NOT l.overflow *>
    FOR i := 0 TO l.n - 1 DO
      WITH f = l.a[i] DO
        IF f.kind = LeafKind.F128 THEN RETURN "a 128-bit float member" END;
        IF f.offset MOD LeafAlign (f.bytes) # 0
          OR f.offset DIV 8 # (f.offset + f.bytes - 1) DIV 8 THEN
          RETURN Memory (info, isResult);  (* unaligned *)
        END;
        e := f.offset DIV 8;
        IF f.kind = LeafKind.Int THEN
          cls[e] := Class.Integer;
        ELSIF cls[e] = Class.NoClass THEN
          cls[e] := Class.SSE;
        END;
      END;
    END;
    n := (size + 7) DIV 8;
    FOR k := 0 TO n - 1 DO
      lo := 8 * k;
      IF cls[k] = Class.SSE THEN
        (* as clang: a double; two floats; or a float with nothing but
           padding after it in the eightbyte *)
        hasF64 := FALSE;  f0 := FALSE;  f4 := FALSE;  hi := FALSE;
        FOR i := 0 TO l.n - 1 DO
          WITH f = l.a[i] DO
            IF f.offset DIV 8 = k THEN
              IF f.kind = LeafKind.F64 THEN hasF64 := TRUE END;
              IF f.kind = LeafKind.F32 AND f.offset = lo THEN f0 := TRUE END;
              IF f.kind = LeafKind.F32 AND f.offset = lo + 4 THEN f4 := TRUE END;
              IF f.offset >= lo + 4 THEN hi := TRUE END;
            END;
          END;
        END;
        IF hasF64 THEN
          SetPart (info, PartKind.F64, lo, 8);
        ELSIF f0 AND f4 THEN
          SetPart (info, PartKind.F32x2, lo, 8);
        ELSIF f0 AND NOT hi THEN
          SetPart (info, PartKind.F32, lo, 4);
        ELSE
          SetPart (info, PartKind.F64, lo, 8);  (* a float at lo + 4 alone *)
        END;
        INC (nSse);
      ELSE
        (* INTEGER, or bytes that are only padding, which C would not
           leave a whole eightbyte of *)
        SetPart (info, PartKind.Int, lo, MIN (8, size - lo));
        INC (nInt);
      END;
    END;
    RETURN NIL;
  END SysV;

PROCEDURE LeafAlign (bytes: INTEGER): INTEGER =
  BEGIN
    IF bytes = 2 OR bytes = 4 OR bytes = 8 THEN RETURN bytes END;
    RETURN 1;
  END LeafAlign;

PROCEDURE Memory (VAR info: Info;  isResult: BOOLEAN): TEXT =
  BEGIN
    info := Info {};
    IF isResult THEN info.how := How.Indirect ELSE info.how := How.ByVal END;
    RETURN NIL;
  END Memory;

PROCEDURE ClassifySysV (READONLY params: ARRAY OF MSIR.T;  result: MSIR.T;
                        VAR pinfo: ARRAY OF Info;  VAR rinfo: Info): TEXT =
  VAR freeInt := 6;  freeSse := 8;  nInt, nSse: INTEGER;  err: TEXT;
  BEGIN
    IF MSIR.IsLarge (result) THEN
      err := SysV (result, TRUE, rinfo, nInt, nSse);
      IF err # NIL THEN RETURN err END;
      IF rinfo.how = How.Indirect THEN DEC (freeInt) END;  (* %rdi *)
    END;
    FOR i := 0 TO LAST (params) DO
      WITH t = params[i] DO
        IF MSIR.IsLarge (t) THEN
          err := SysV (t, FALSE, pinfo[i], nInt, nSse);
          IF err # NIL THEN RETURN err END;
          IF pinfo[i].how = How.Direct THEN
            IF nInt <= freeInt AND nSse <= freeSse THEN
              DEC (freeInt, nInt);  DEC (freeSse, nSse);
            ELSE
              EVAL Memory (pinfo[i], FALSE);  (* all of it, or none *)
            END;
          END;
        ELSIF t # NIL AND MSIR.Kind (t) IN SET OF TK {TK.F32, TK.F64, TK.F128} THEN
          IF freeSse > 0 THEN DEC (freeSse) END;
        ELSIF t # NIL AND MSIR.Kind (t) = TK.OpenArray THEN
          freeInt := MAX (0, freeInt - 1 - MSIR.OpenArrayRank (t));
        ELSE
          IF freeInt > 0 THEN DEC (freeInt) END;
        END;
      END;
    END;
    RETURN NIL;
  END ClassifySysV;

(*------------------------------------------------- AAPCS64 and Apple arm64 *)

PROCEDURE AAPCS (t: MSIR.T;  VAR info: Info): TEXT =
  VAR size := Size (t);  l: Leaves;  k: LeafKind;  hfa: BOOLEAN;
  BEGIN
    info := Info {};
    IF size = 0 THEN RETURN "an empty record" END;
    Walk (t, 0, l);
    FOR i := 0 TO l.n - 1 DO
      IF l.a[i].kind = LeafKind.F128 THEN RETURN "a 128-bit float member" END;
    END;
    (* A homogeneous floating-point aggregate: one to four members, all
       float or all double, and nothing else (5.9.5). *)
    hfa := NOT l.overflow AND l.n >= 1 AND l.n <= 4
             AND l.a[0].kind IN SET OF LeafKind {LeafKind.F32, LeafKind.F64};
    IF hfa THEN
      k := l.a[0].kind;
      FOR i := 0 TO l.n - 1 DO
        IF l.a[i].kind # k OR l.a[i].offset # i * l.a[0].bytes THEN
          hfa := FALSE;
        END;
      END;
      hfa := hfa AND size = l.n * l.a[0].bytes;
    END;
    IF hfa THEN
      FOR i := 0 TO l.n - 1 DO
        IF k = LeafKind.F32
          THEN SetPart (info, PartKind.F32, l.a[i].offset, 4);
          ELSE SetPart (info, PartKind.F64, l.a[i].offset, 8);
        END;
      END;
      info.homogeneous := TRUE;
    ELSIF size > 16 THEN
      info.how := How.Indirect;  (* a copy's address; a result's, in x8 *)
    ELSIF size <= 8 THEN
      SetPart (info, PartKind.Int, 0, 8);
    ELSIF Align (t) >= 16 THEN
      SetPart (info, PartKind.Int, 0, 16);  (* i128, an even register pair *)
    ELSE
      SetPart (info, PartKind.Int, 0, 8);
      SetPart (info, PartKind.Int, 8, 8);
      info.homogeneous := TRUE;             (* [2 x i64] *)
    END;
    RETURN NIL;
  END AAPCS;

PROCEDURE ClassifyAAPCS (READONLY params: ARRAY OF MSIR.T;  result: MSIR.T;
                         VAR pinfo: ARRAY OF Info;  VAR rinfo: Info): TEXT =
  (* LLVM's AArch64 lowering allocates the registers: an array argument
     goes in consecutive registers or on the stack whole. *)
  VAR err: TEXT;
  BEGIN
    IF MSIR.IsLarge (result) THEN
      err := AAPCS (result, rinfo);
      IF err # NIL THEN RETURN err END;
    END;
    FOR i := 0 TO LAST (params) DO
      IF MSIR.IsLarge (params[i]) THEN
        err := AAPCS (params[i], pinfo[i]);
        IF err # NIL THEN RETURN err END;
      END;
    END;
    RETURN NIL;
  END ClassifyAAPCS;

(*---------------------------------------- the s390x ELF ABI supplement *)

(* Whether t, a record, has a float or a double as its only member, at any
   depth of nested records: the s390x ABI passes such a record in a
   floating-point register.  An array, even of one element, is not looked
   through (clang's GetSingleElementType). *)
PROCEDURE SingleFloat (t: MSIR.T): MSIR.T =
  VAR only: MSIR.T := NIL;  n := 0;
  BEGIN
    IF t = NIL THEN RETURN NIL END;
    CASE MSIR.Kind (t) OF
    | TK.F32, TK.F64 => RETURN t;
    | TK.Struct =>
        FOR i := 0 TO MSIR.StructFieldCount (t) - 1 DO
          VAR f := MSIR.StructField (t, i);
          BEGIN
            (* the front end's padding has no name (MSIRType) *)
            IF f.name # NIL AND NOT Text.Equal (f.name, "") THEN
              INC (n);  only := f.type;
            END;
          END;
        END;
        IF n # 1 THEN RETURN NIL END;
        RETURN SingleFloat (only);
    ELSE RETURN NIL;
    END;
  END SingleFloat;

PROCEDURE S390X (t: MSIR.T;  isResult: BOOLEAN;  VAR info: Info): TEXT =
  VAR size := Size (t);  f: MSIR.T;
  BEGIN
    info := Info {};
    IF size = 0 THEN RETURN "an empty record" END;
    IF isResult THEN
      info.how := How.Indirect;  (* every aggregate, through %r2 *)
    ELSIF size = 1 OR size = 2 OR size = 4 OR size = 8 THEN
      f := SingleFloat (t);
      IF f # NIL AND Size (f) = size THEN
        IF MSIR.Kind (f) = TK.F32
          THEN SetPart (info, PartKind.F32, 0, 4);
          ELSE SetPart (info, PartKind.F64, 0, 8);
        END;
      ELSE
        (* an integer of the record's size, its bytes in memory order:
           the register holds them right-justified, as a load would *)
        SetPart (info, PartKind.Int, 0, size);
        IF size < 8 THEN info.parts[0].ext := Ext.NoExt END;
      END;
    ELSE
      info.how := How.Indirect;  (* a copy's address *)
    END;
    RETURN NIL;
  END S390X;

PROCEDURE ClassifyS390X (READONLY params: ARRAY OF MSIR.T;  result: MSIR.T;
                         VAR pinfo: ARRAY OF Info;  VAR rinfo: Info): TEXT =
  (* LLVM's SystemZ lowering allocates the registers. *)
  VAR err: TEXT;
  BEGIN
    IF MSIR.IsLarge (result) THEN
      err := S390X (result, TRUE, rinfo);
      IF err # NIL THEN RETURN err END;
    END;
    FOR i := 0 TO LAST (params) DO
      IF MSIR.IsLarge (params[i]) THEN
        err := S390X (params[i], FALSE, pinfo[i]);
        IF err # NIL THEN RETURN err END;
      END;
    END;
    RETURN NIL;
  END ClassifyS390X;

(*----------------------------------------------------- integer extension *)

PROCEDURE Extension (abi: ABI;  t: MSIR.T): Ext =
  VAR k: TK;  bits: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN Ext.None END;
    CASE abi OF
    | ABI.SysV64, ABI.Apple64 => bits := 32;
    | ABI.S390X => bits := 64;
    | ABI.AAPCS64, ABI.None => RETURN Ext.None;
    END;
    k := MSIR.Kind (t);
    CASE k OF
    | TK.I1 => RETURN Ext.Zero;
    | TK.I8, TK.W8 => IF bits <= 8 THEN RETURN Ext.None END;
    | TK.I16, TK.W16 => IF bits <= 16 THEN RETURN Ext.None END;
    | TK.I32, TK.W32 => IF bits <= 32 THEN RETURN Ext.None END;
    ELSE RETURN Ext.None;
    END;
    IF k IN SET OF TK {TK.I8, TK.I16, TK.I32}
      THEN RETURN Ext.Sign;
      ELSE RETURN Ext.Zero;
    END;
  END Extension;

(*---------------------------------------------------------------- Classify *)

PROCEDURE Classify (abi: ABI;
                    READONLY params: ARRAY OF MSIR.T;
                    result: MSIR.T;
                    VAR pinfo: ARRAY OF Info;
                    VAR rinfo: Info): TEXT =
  BEGIN
    <* ASSERT NUMBER (pinfo) >= NUMBER (params) *>
    rinfo := Info {};
    FOR i := 0 TO LAST (params) DO pinfo[i] := Info {} END;
    CASE abi OF
    | ABI.SysV64 => RETURN ClassifySysV (params, result, pinfo, rinfo);
    | ABI.AAPCS64, ABI.Apple64 =>
        RETURN ClassifyAAPCS (params, result, pinfo, rinfo);
    | ABI.S390X => RETURN ClassifyS390X (params, result, pinfo, rinfo);
    | ABI.None =>
        RETURN "the C convention for records by value is not implemented"
                 & " for this target";
    END;
  END Classify;

BEGIN
END MSIRCAbi.
