(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

(* MSIRLayout -- where an MSIR unit's data goes in memory, for the back ends
   that lay data out themselves (MSIRToM3CG, and MSIRToC, MSIR-design O24).
   Back-end neutral: it decides sizes and offsets, and a back end emits each
   item its own way through a Visitor.

   - MSIR types: their sizes and alignments in memory (Size), the natural
     layout MSIRToLLVM's struct types get from LLVM.
   - The unit's segments, as CG's data conventions lay them out, so a unit
     laid out here links with one compiled through the front end's own M3CG
     stream: one data segment ("M_<Mod>" / "I_<Mod>") holding RT0.ModuleInfo,
     the user globals at the front end's offsets, the RT0.ImportInfo
     records, typecells, type links, revelations, exception descriptors and
     TYPECASE tables; one constant segment holding procedure names,
     RT0.ProcInfo, the source file name, GC and type maps, brands, method
     lists, TEXT literals, constant arrays and ex_frame handler lists; and a
     segment of its own for each large or <*EXTERNAL*> global. *)

INTERFACE MSIRLayout;

IMPORT MSIR, RefSeq, TextRefTbl, M3RT, Target;

(*------------------------------------------------------------------ types *)

PROCEDURE IsInt (t: MSIR.T): BOOLEAN;
(* An integer, enumeration or odd-width integer type. *)

PROCEDURE IsOddInt (t: MSIR.T): BOOLEAN;
(* An integer narrower than a word whose width is not 8, 16 or 32 (an IWide
   such as the i11 of a packed field). *)

PROCEDURE IsPtr (t: MSIR.T): BOOLEAN;
PROCEDURE IsFloat (t: MSIR.T): BOOLEAN;

PROCEDURE IsWideSet (t: MSIR.T): BOOLEAN;
(* A set wider than a word (an IWide): laid out as words. *)

PROCEDURE SetBytes (t: MSIR.T): INTEGER;
(* The bytes of a wide set: its words'. *)

PROCEDURE IntBits (t: MSIR.T): INTEGER;
(* Bit width of an integer type; i1 is 1. *)

PROCEDURE OddIntBytes (t: MSIR.T): INTEGER;
(* The bytes an odd-width integer occupies in memory. *)

PROCEDURE Canon (READONLY v: Target.Int;  bits: INTEGER): Target.Int;
(* v sign-extended from its low "bits" bits (i1: 0 or 1). *)

PROCEDURE WideWord (READONLY v: Target.Int;  k: INTEGER): Target.Int;
(* Word k of a multi-word set constant: the integer v of type iN, i.e. v in
   the low word and its sign in the others (m3front uses 0 and -1). *)

PROCEDURE OddIntShift (k, n: INTEGER): INTEGER;
(* The bit position, within an odd-width integer of n bytes, of its byte
   at offset k, in the target's byte order. *)

PROCEDURE B (bits: INTEGER): INTEGER;
(* bits in bytes: M3RT's layout constants are in bits. *)

PROCEDURE RoundUp (n, a: INTEGER): INTEGER;

PROCEDURE Size (t: MSIR.T;  VAR align: INTEGER): INTEGER;
(* Byte size and alignment of t, or -1 if unknown. *)

PROCEDURE FieldOffset (t: MSIR.T;  i: INTEGER): INTEGER;
(* The byte offset of field i of struct t. *)

(*-------------------------------------------------------------- segments *)

TYPE
  (* A list of items at increasing offsets.  index numbers the unit's
     segments from 0, so that a back end can keep its own per segment. *)
  Seg = REF RECORD
    index : CARDINAL;
    size  : INTEGER := 0;
    items : RefSeq.T;
  END;

  Loc = REF RECORD off: INTEGER;  s: Seg END;   (* where a symbol is *)

  Item = OBJECT
    off : INTEGER;
    size, align := 0;      (* in bytes, as allocated: for the load map *)
    tag : TEXT := NIL;     (* what it is, in the load map *)
  END;

  (* The items.  An offset of -1 means none.  Each is BRANDED: object types
     are structural, so two items with the same fields would otherwise be
     one type, and Visit could not tell them apart. *)
  CharsItem = Item BRANDED OBJECT chars: TEXT END;
  BytesItem = Item BRANDED OBJECT b: MSIR.GcMapBytes END;
  ProcInfoItem = Item BRANDED OBJECT names: REF ARRAY OF INTEGER END;
                                     (* per procedure, its name's offset *)
  ModuleInfoItem = Item BRANDED OBJECT END;
  GlobalsItem = Item BRANDED OBJECT END;     (* the user globals *)
  SpaceItem = Item BRANDED OBJECT END;       (* zero-filled *)
  ImportsItem = Item BRANDED OBJECT END;
  TypecellItem = Item BRANDED OBJECT
    d: MSIR.TypeDesc;
    index: CARDINAL;                 (* the unit's typecells from 0 *)
    next, name, typeMap, gcMap, desc, brand, methods := -1;
  END;
  BrandItem = Item BRANDED OBJECT d: MSIR.TypeDesc END;
  MethodsItem = Item BRANDED OBJECT d: MSIR.TypeDesc END;
  TypeLinkItem = Item BRANDED OBJECT tl: MSIR.TypeLink;  prev := -1 END;
  RevItem = Item BRANDED OBJECT partial: BOOLEAN END;
  ExcItem = Item BRANDED OBJECT d: MSIR.ExcDesc;  name := -1 END;
  TextMethodsItem = Item BRANDED OBJECT END;
  TextLitItem = Item BRANDED OBJECT uid: INTEGER;  methods: INTEGER END;
  ConstArrayItem = Item BRANDED OBJECT ca: MSIR.ConstArray END;
  (* RTHooks.TypecaseCell array of a TYPECASE: defn (resolved lazily by
     ScanTypecase), uid; the ELSE clause's uid 0 ends it. *)
  TypecaseItem = Item BRANDED OBJECT insn: MSIR.Insn END;
  (* ex_frame: the exceptions an Except scope handles (s), or that a
     procedure's RAISES clause allows (p), as the frame's NIL-terminated
     list of uids (ESet's layout). *)
  HandlesItem = Item BRANDED OBJECT
                  s: MSIR.Scope := NIL;  p: MSIR.Proc := NIL;
                  uids: REF ARRAY OF INTEGER
                END;

  Visitor = OBJECT METHODS
    chars (it: CharsItem);
    bytes (it: BytesItem);
    procInfo (it: ProcInfoItem);
    moduleInfo (it: ModuleInfoItem);
    globals (it: GlobalsItem);
    space (it: SpaceItem);
    imports (it: ImportsItem);
    typecell (it: TypecellItem);
    brand (it: BrandItem);
    methods (it: MethodsItem);
    typeLink (it: TypeLinkItem);
    revs (it: RevItem);
    exc (it: ExcItem);
    textMethods (it: TextMethodsItem);
    textLit (it: TextLitItem);
    constArray (it: ConstArrayItem);
    typecase (it: TypecaseItem);
    handles (it: HandlesItem);
  END;

  (* A large global (size > Max_zero_global) lives in its own zeroed
     global; the module struct's slot points to it (a global initializer).
     The CG path does the same (Variable.Declare, t.bss_var).  An
     <*EXTERNAL*> variable (D28) is a C symbol, named as declared. *)
  Backing = REF RECORD
    seg: Seg;  name: TEXT;  align: INTEGER;
    external := FALSE;
    global: MSIR.Global;
  END;

  T = REF RECORD
    cseg, dseg  : Seg;          (* constant and data segments *)
    segs        : RefSeq.T;     (* every Seg, by index *)
    syms        : TextRefTbl.T; (* symbol (no '@') -> Loc *)
    backing     : RefSeq.T;     (* Backing *)
    typecases   : RefSeq.T;     (* TypecaseItem *)
    handlesLists: RefSeq.T;     (* HandlesItem, per Except scope or RAISES *)
    typecells   : CARDINAL := 0;
    procInfoOff, gcMapOff, fileOff: INTEGER;
    firstTC, lastTL, fullRevOff, partRevOff: INTEGER;
  END;

PROCEDURE New (m: MSIR.Module;  exFrame: BOOLEAN): T;
(* Choose m's symbols and segment offsets.  exFrame: the exception model is
   ex_frame, whose Except scopes need handler lists. *)

PROCEDURE Alloc (s: Seg;  size, align: INTEGER;  it: Item;
                 tag: TEXT := NIL): INTEGER;
(* Add it to s, aligned, and return its offset. *)

PROCEDURE Bytes (t: T;  b: MSIR.GcMapBytes;  tag: TEXT): INTEGER;
(* Add the bytes b to the constant segment; -1 if there are none. *)

PROCEDURE Visit (it: Item;  v: Visitor);
(* Call v's method for it. *)

PROCEDURE HandlesOff (t: T;  sc: MSIR.Scope): INTEGER;
PROCEDURE RaisesOff (t: T;  p: MSIR.Proc): INTEGER;
PROCEDURE TypecaseOff (t: T;  i: MSIR.Insn): INTEGER;
(* The offsets of an Except scope's handler list, a procedure's RAISES
   list, and a TYPECASE's table. *)

PROCEDURE IsStandalone (g: MSIR.Global): BOOLEAN;
(* A private, untraced global with no place in the module's global struct
   and no backing storage of its own: it gets space in the data segment. *)

PROCEDURE IsBacking (g: MSIR.Global): BOOLEAN;
(* A global with storage of its own (a Backing). *)

PROCEDURE TextLitBytes (m: MSIR.Module;  uid: INTEGER): INTEGER;
(* The bytes of TEXT literal uid's characters, with the NUL. *)

PROCEDURE SourceFile (m: MSIR.Module): TEXT;
(* The unit's source file, or its name. *)

PROCEDURE ProcSymbol (m: MSIR.Module;  p: MSIR.Proc): TEXT;
(* The linker name of procedure p in unit m, as every lowering names it, so
   that their units link together: a procedure of m is <Mod>__<Proc>
   unless its name already holds a "__" (a procedure m defines for an
   interface it exports); a qualified name Intf.P is Intf__P; an
   unqualified name of one of m's procedures is m's procedure, except m's
   own binder (<Mod>_M3, <Mod>_I3); any other name (a C function) is as
   given. *)

CONST TK_Obj = ORD (M3RT.TypeKind.Obj);  TK_Array = ORD (M3RT.TypeKind.Array);

TYPE LinkMode = {None, Inits, Slots, Table};

PROCEDURE MethodMode (d: MSIR.TypeDesc): LinkMode;
(* How an object typecell's methods reach its method suite, as in
   MSIRToLLVM.EmitTypeCells. *)

END MSIRLayout.
