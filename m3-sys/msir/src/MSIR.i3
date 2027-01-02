(* MSIR -- the Modula-3 Semantic IR: a typed SSA IR between m3front and
   the code generators.  It keeps the Modula-3 meaning that M3CG and LLVM
   IR lose: traced versus untraced references, EH scopes, and the runtime
   interactions (checks, type tests, allocation, RAISE, method lookup) are
   ops, not code (D20, D31).  Control flow is a flat graph of blocks; the
   structure is in the ops.  MSIR-design.md records the decisions (D1-D36)
   and open questions (O1-O21) cited here.

   Pipeline.  m3front builds one Module per unit as it compiles, through
   MSIRBuilder (m3front/src/msir), and MSIRVerifier checks it.  Each
   lowering first runs MSIRRuntime.Expand, which turns the runtime ops into
   compares, branches, loads and calls of the module's RtHook procedures,
   and then lowers the module:
     MSIRToLLVM  MSIREH.LowerModule (EH scopes to invoke/landingpad/resume),
                 then textual LLVM IR;
     MSIRToM3CG  its own EH lowering, then M3CG for the existing backends.
   MSIRPrinter writes the readable form (<unit>.msir).

   Abstractions and invariants.
   - T: types are structural (Equal); integers of one width are equal
     whatever their sign.  gc_ref T is a traced reference held in a
     register, gc_slot T is memory holding one (D5), ptr T is untraced.  A
     traced load is gc.load, or a plain load recording the front end's
     decision that it needs no barrier (D30); a traced store is gc.store.
   - Value: an SSA value: a constant, a procedure or block parameter, an
     instruction result, or a reference to a global symbol.
   - Insn: an Op, operands, an optional result and op-specific attributes
     (see the Insn accessors).  Each carries the source line current when
     it was built, or the one its builder was given.
   - Block: a label, typed parameters (no phi nodes), and instructions
     ending in one terminator.  Each block belongs to one EH scope.
   - Proc: parameters with modes (VAR and READONLY are ptr, D16), a result,
     and blocks; the first is the entry, and BuildAlloca puts every alloca
     there.  It also carries attributes (RAISES set, D10; linkage) and a
     scope tree.
   - Scope (D26): Except and Finally scopes protect blocks; Handler and
     FinallyCode scopes hold their code.  An edge leaving a scope is
     unwind_to or ret_through_envelope (D8).  invoke, landingpad,
     extractvalue and resume appear only after MSIREH.
   - Module: the procs and the unit's runtime data: the RT0 ModuleInfo with
     its embedded globals, typecells (TypeDesc), type links, revelations,
     exception descriptors, TEXT literals, constant arrays, import binders,
     gc maps, debug info, and the table of runtime procedures it calls
     (RtHook, D34).
   - Runtime ops (D31-D36): nil_check, range_check, subscript_check,
     shape_check, fault, istype, narrow, new, openarray.new, raise and
     method.  They exist so that passes can see their meaning; only
     MSIRRuntime expands them.

   Sections: types; values; debug types (DWARF only); procedures and
   attributes; blocks; EH scopes; the module and its runtime data; Insn
   (Op and accessors); builders by kind; rewriting primitives for passes. *)

INTERFACE MSIR;

IMPORT Target;

(*------------------------------------------------------------------- Types *)

TYPE T <: REFANY;                     (* opaque MSIR type *)

TYPE TypeKind = {
  Void,
  I1, I8, I16, I32, I64,              (* signed integer widths *)
  IWide,                               (* arbitrary-width signed integer (multi-word sets) *)
  W8, W16, W32, W64,                  (* unsigned (word) widths *)
  F32, F64, F128,
  Ptr,                                (* untraced pointer *)
  GcRef,                              (* register-resident traced ref *)
  GcSlot,                             (* memory-resident traced slot *)
  Struct,
  Object,                             (* class type with super, methods, descriptor *)
  OpenArray,                          (* fat pointer: { data, sizes... } *)
  FixedArray,                         (* ARRAY [lo..hi] OF T: contiguous storage *)
  Enum                                (* enumeration type: integer storage + label names for DWARF *)
};

TYPE Field  = RECORD name: TEXT;  type: T;  offset: INTEGER := 0;
                      bitSize: INTEGER := -1  END;
                                             (* offset: bit offset of the field
                                                within its containing struct,
                                                as computed by M3 record layout.
                                                Used by MSIRToLLVM for DWARF
                                                DW_AT_data_member_location.
                                                bitSize: the bits the field
                                                occupies there, as M3 lays it
                                                out (-1: not stated).  A field
                                                is packed when its offset or
                                                bitSize is not whole bytes. *)

PROCEDURE TVoid(): T;
PROCEDURE TI1(): T;
PROCEDURE TI(bits: INTEGER): T;       (* bits in {8,16,32,64} or any multiple of 8 > 64 (IWide) *)
PROCEDURE TIS(bits: INTEGER): T;
(* TI(bits), for a signed value.  Of a width that is not 8, 16, 32 or 64 and
   no more than 64 (the i24 of BITS 24 FOR [-5 .. 5]) the kind is IWide,
   which says nothing of sign; TIS marks the type signed (IsSignedInt), so
   that a value of it is widened by sign.  TI's own such type is widened by
   zero. *)
PROCEDURE IsSignedInt(t: T): BOOLEAN;
(* I8 .. I64, or an odd width made by TIS *)
PROCEDURE TWideSet(bits: INTEGER): T;
(* A set wider than the target's word, as an integer of kind IWide even
   where bits is 64 (a 32-bit target), so that it is never taken for a
   scalar i64: front end and back ends treat IWide wider than a word as a
   multi-word set (D19). *)
PROCEDURE TW(bits: INTEGER): T;
PROCEDURE TF(bits: INTEGER): T;       (* bits in {32,64,128} *)
PROCEDURE TPtr(elt: T): T;
PROCEDURE TGcRef(elt: T): T;
PROCEDURE TGcSlot(elt: T): T;
PROCEDURE TStruct(name: TEXT;  READONLY fields: ARRAY OF Field): T;
PROCEDURE TObject(name: TEXT;
                  super: T;                      (* NIL for root *)
                  READONLY fields:  ARRAY OF Field): T;
(* An object's data fields; methods are reached through `method` (D36),
   which needs no method records on the type. *)
PROCEDURE TOpenArray(rank: INTEGER;  elt: T): T;
PROCEDURE TFixedArray(len: INTEGER;  elt: T): T;
PROCEDURE TEnum(name: TEXT;  bits: INTEGER;  READONLY labels: ARRAY OF TEXT): T;
(* Enum: lowers to iN in LLVM IR; carries label names for DW_TAG_enumeration_type. *)

PROCEDURE EnumLabelCount(t: T): INTEGER;
PROCEDURE EnumLabel(t: T;  i: INTEGER): TEXT;

(* Landing-pad aggregate: { ptr, i32 } — the LLVM EH landingpad result type. *)
PROCEDURE TLandingPad(): T;

PROCEDURE Kind(t: T): TypeKind;
PROCEDURE Equal(a, b: T): BOOLEAN;
PROCEDURE EltType(t: T): T;           (* for Ptr / GcRef / GcSlot *)
PROCEDURE StructName(t: T): TEXT;
PROCEDURE StructFieldCount(t: T): INTEGER;
PROCEDURE StructField(t: T; i: INTEGER): Field;
PROCEDURE BitWidth(t: T): INTEGER;    (* for scalar kinds; -1 otherwise *)
PROCEDURE IsFloat(k: TypeKind): BOOLEAN;  (* F32, F64 or F128 *)

(* Type UID — the CM3 GlobalUID fingerprint, stored here so the lowering
   pass can deduplicate composite DWARF nodes across procs without pulling
   in m3front's Type module.  0 means "no UID assigned". *)
PROCEDURE SetTypeUID(t: T; uid: INTEGER);
PROCEDURE SetTypeAlign(t: T; bits: INTEGER);
PROCEDURE TypeAlign(t: T): INTEGER;
(* M3's alignment of a record or array type, in bits (0 if not stated).
   It can exceed what the type's representation implies: a packed array is
   [N x i8] but M3 may align it to its size. *)
PROCEDURE SetRecordBytes(t: T;  READONLY held: ARRAY OF Field);
PROCEDURE RecordBytes(t: T): REF ARRAY OF Field;
PROCEDURE IsRecord(t: T): BOOLEAN;
(* A record whose layout no struct states (it has fields that are not whole
   bytes, or are not aligned) is bytes, [N x i8].  SetRecordBytes says that
   t is one, and what C's calling conventions need to know of it: which of
   its bytes hold floating-point values, and which hold anything else.  held
   is F32, F64 and F128 values, and runs of bytes, at their offsets; bytes
   it leaves out are padding.  RecordBytes is NIL of any other type.
   IsRecord: t is a struct, or such bytes. *)
PROCEDURE SetTypeWhole(t: T; whole: BOOLEAN);
PROCEDURE TypeWhole(t: T): BOOLEAN;
(* Must a copy of a value of record or array type t move the scalars in it
   whole, as another thread may be writing them (O28)?  So if it holds a
   reference or an address; the front end says so (SetTypeWhole) of one that
   holds a subrange a mixture could spoil, or whose fields t does not show.
   MSIRWhole makes the copies. *)
PROCEDURE TypeUID(t: T): INTEGER;

PROCEDURE ObjectName(t: T): TEXT;
PROCEDURE ObjectSuper(t: T): T;       (* NIL if root *)
PROCEDURE ObjectFieldCount(t: T): INTEGER;
PROCEDURE ObjectField(t: T;  i: INTEGER): Field;
PROCEDURE SetObjectDataOffset(t: T;  bits: INTEGER);
PROCEDURE ObjectDataOffset(t: T): INTEGER;
(* Bits from the start of an object of type t to the fields t declares;
   -1 if unknown, below an opaque supertype, where only the typecell knows
   (OTC_dataOffset).  An object type's field offsets are from the start of
   the object, or, where its data offset is unknown, from its data.  An
   object type with no supertype and an unknown data offset is opaque: the
   table knows only its name and GlobalUID. *)

PROCEDURE OpenArrayRank(t: T): INTEGER;
PROCEDURE OpenArrayElt(t: T): T;


PROCEDURE FixedArrayLen(t: T): INTEGER;
PROCEDURE FixedArrayElt(t: T): T;
PROCEDURE FixedArrayLo(t: T): INTEGER;       (* lower bound of index type; 0 if zero-based *)
PROCEDURE SetFixedArrayLo(t: T; lo: INTEGER);
PROCEDURE SetArrayStride(t: T;  bits: INTEGER);
PROCEDURE ArrayStride(t: T): INTEGER;
(* Bits from one element of a FixedArray or OpenArray to the next, where
   MSIR's element type does not say it (elements packed under a byte, or
   off a byte); 0 if it does: the element type's size. *)



(*----------------------------------------------------------------- Values *)

TYPE Value <: REFANY;

TYPE ValueKind = {ConstInt, ConstFloat, ConstNil, ConstProc, ConstTextLit, ConstStruct, ConstAggArray, Param, BlockParam, InsnResult, GlobalRef,
                  StructFieldRef (* GEP into module's @Mod_M3_info struct *) };

PROCEDURE ConstInt(t: T;  v: INTEGER): Value;
PROCEDURE ConstIntT(t: T;  READONLY v: Target.Int): Value;
(* An integer constant's value is a Target.Int, as M3CG's load_integer and
   init_int take it, so a constant wider than the host's INTEGER (a LONGINT
   on a 32-bit host) is exact.  ConstInt is the shorthand for a value that
   fits a host INTEGER. *)
PROCEDURE IntExtreme(w: [1..64];  lo, unsigned: BOOLEAN): Target.Int;
(* The least (lo) or greatest value of w bits, unsigned or two's
   complement. *)
PROCEDURE ConstFloat(t: T;  READONLY v: Target.Float): Value;
PROCEDURE GetFloatVal(v: Value;  VAR f: Target.Float);  (* ConstFloat only *)
PROCEDURE ConstBool(v: BOOLEAN): Value;
PROCEDURE ConstNil(t: T): Value;      (* t must be Ptr / GcRef *)
PROCEDURE ConstZero(t: T): Value;    (* zero / NIL / FALSE for scalars; NIL for unsupported types *)
PROCEDURE ConstProcRef(p: Proc): Value;
(* A pointer constant that represents the address of procedure p.
   Type is TPtr(TVoid()); in LLVM this lowers to ptr @procname. *)
PROCEDURE GetConstProc(v: Value): Proc;   (* ConstProc only *)
PROCEDURE RetypeValue(v: Value; t: T): Value;
PROCEDURE StructFieldRef(infoName: TEXT;  byteOffset: INTEGER;  t: T): Value;
(* A ptr/GcSlot value computed as getelementptr i8, ptr @infoName, i64 byteOffset.
   Used for module globals embedded in the @Mod_M3_info struct. *)
PROCEDURE GetStructFieldOffset(v: Value): INTEGER;
(* Return a new Value with the same name/kind as v but type t.
   Used to recast a GEP ptr result as GcSlot when the target field is traced. *)
PROCEDURE ConstStruct(t: T; READONLY fields: ARRAY OF Value): Value;
(* A compile-time constant struct value, used in global constant array initializers.
   t must be a Struct type; fields must all be constant-kind Values. *)
PROCEDURE GetConstStructField(v: Value; i: INTEGER): Value;
PROCEDURE GetConstStructFieldCount(v: Value): INTEGER;

(* Inline constant array literal (e.g. a nested fixed array used as an element
   of an outer CONST array).  Rendered as LLVM '[ <typedval>, ... ]'.  Shares
   the ConstStruct element accessors above. *)
PROCEDURE ConstAggArray(t: T; READONLY elts: ARRAY OF Value): Value;

PROCEDURE ConstTextLit(uid: INTEGER; chars: TEXT; cnt: INTEGER): Value;
(* A TEXT literal value. uid indexes @textlit_<uid> for LLVM lowering;
   chars/cnt are the string content for readable MSIR text output. *)
PROCEDURE GetTextLitUID  (v: Value): INTEGER;
PROCEDURE GetTextLitChars(v: Value): TEXT;
PROCEDURE GetTextLitCnt  (v: Value): INTEGER;

PROCEDURE ValueType(v: Value): T;
PROCEDURE ValueName(v: Value): TEXT;  (* SSA name, e.g. "%5" or "a" *)
PROCEDURE GetValueKind(v: Value): ValueKind;
PROCEDURE GetIntVal(v: Value): INTEGER;            (* for ConstInt only *)
(* The value as a host INTEGER; it must fit (IntValFits).  For a constant
   that may be wider, GetTIntVal. *)
PROCEDURE GetTIntVal(v: Value): Target.Int;        (* for ConstInt only *)
PROCEDURE IntValFits(v: Value): BOOLEAN;           (* fits a host INTEGER *)

(*------------------------------------------------------- Parameters / modes *)

(* How a parameter is passed.  ByValue, Var and Readonly are the source
   modes.  The other two are the calling convention for large values,
   which MSIR fixes before any lowering, so every back end on a target
   passes them alike:
   - Result: the hidden result pointer of a procedure whose result IsLarge.
     It is parameter 0, before captures, a closure's environment and a
     method's self; its type is ptr R for the result type R; the
     procedure returns void.  The caller passes a fresh temporary and the
     callee stores the result through it.
   - Copied: a VALUE formal whose type IsLarge, passed by the address of
     the actual; its type is ptr T, and the callee copies T on entry.
   An <*EXTERNAL*> procedure (a C function) uses neither: its large
   formals are ByValue and its result is R, which a back end passes as
   the target's C ABI does. *)
TYPE ParamMode = {ByValue, Var, Readonly, Result, Copied};
TYPE Param      = RECORD name: TEXT;  type: T;  mode: ParamMode  END;

(* Whether a value of type t is large: a record, a fixed array, or a set
   wider than a word.  Passed as a Copied parameter and returned through a
   Result one. *)
PROCEDURE IsLarge(t: T): BOOLEAN;

(*------------------------------------------------------------ Debug types *)

(* A variable's type as a debugger should show it.  Several source types
   share one MSIR type (BOOLEAN, CHAR and an enumeration are all integers),
   so the front end describes the source type separately, DWARF-shaped but
   language-neutral, and attaches it to the variable's storage.  Debug
   types are debugger metadata only: they change no semantics, and only
   the LLVM lowering reads them. *)
TYPE DbgT <: REFANY;
TYPE DbgKind = {Basic, Enum, Alias, Pointer, Struct, Array, Proc, FromType};
TYPE DbgEncoding = {Signed, Unsigned, Boolean, Float, Char, Address};
TYPE DbgField = RECORD name: TEXT;  type: DbgT;  bitOffset, bitSize: INTEGER END;

PROCEDURE DbgBasic   (name: TEXT;  enc: DbgEncoding;  bits: INTEGER): DbgT;
PROCEDURE DbgEnum    (name: TEXT;  bits: INTEGER;  READONLY labels: ARRAY OF TEXT): DbgT;
PROCEDURE DbgAlias   (name: TEXT;  base: DbgT): DbgT;    (* a named type, a subrange *)
PROCEDURE DbgPointer (name: TEXT;  target: DbgT): DbgT;  (* target NIL: untyped *)
PROCEDURE DbgStruct  (name: TEXT;  bits: INTEGER): DbgT; (* fields set next *)
PROCEDURE DbgStructSetFields (d: DbgT;  READONLY fields: ARRAY OF DbgField);
PROCEDURE DbgSetBase (d: DbgT;  base: DbgT);  (* a Pointer's target, set late *)
PROCEDURE DbgSetName (d: DbgT;  name: TEXT);  (* a name learned late *)
PROCEDURE DbgSetUID (d: DbgT;  uid: INTEGER);  (* the source type's UID, 0: none *)
PROCEDURE DbgUID (d: DbgT): INTEGER;
PROCEDURE DbgArray   (elt: DbgT;  lo, count: INTEGER): DbgT;
PROCEDURE DbgProc    (name: TEXT): DbgT;                 (* a procedure value *)
PROCEDURE DbgFromType (t: T): DbgT;  (* as the lowering derives it from t *)

PROCEDURE DbgKindOf (d: DbgT): DbgKind;
PROCEDURE DbgName (d: DbgT): TEXT;
PROCEDURE DbgEnc (d: DbgT): DbgEncoding;
PROCEDURE DbgBits (d: DbgT): INTEGER;
PROCEDURE DbgBase (d: DbgT): DbgT;             (* Alias, Pointer, Array *)
PROCEDURE DbgLabelCount (d: DbgT): INTEGER;
PROCEDURE DbgLabel (d: DbgT;  i: INTEGER): TEXT;
PROCEDURE DbgFieldCount (d: DbgT): INTEGER;
PROCEDURE DbgFieldAt (d: DbgT;  i: INTEGER): DbgField;
PROCEDURE DbgArrayLo (d: DbgT): INTEGER;
PROCEDURE DbgArrayCount (d: DbgT): INTEGER;
(* A fixed array's element stride in bits, where it differs from the
   element type's size (an ARRAY OF BITS 4 FOR [0..15]); 0 otherwise. *)
PROCEDURE DbgSetArrayStride (d: DbgT;  bits: INTEGER);
PROCEDURE DbgArrayStride (d: DbgT): INTEGER;
PROCEDURE DbgMSIRType (d: DbgT): T;            (* FromType *)

(* What M3CG's type declarations need beyond the debug description (B52):
   a subrange's bounds and the UID of its base type, and whether a REF is
   traced, and its brand.  DbgSubrange and DbgRef are FALSE where unset. *)
PROCEDURE DbgSeq (d: DbgT): INTEGER;  (* a number unique to d, > 0 *)
PROCEDURE DbgSetSubrange (d: DbgT;  READONLY lo, hi: Target.Int;  domain: INTEGER);
PROCEDURE DbgSubrange (d: DbgT;  VAR lo, hi: Target.Int;  VAR domain: INTEGER): BOOLEAN;
PROCEDURE DbgSetRef (d: DbgT;  traced: BOOLEAN;  brand: TEXT);
PROCEDURE DbgRef (d: DbgT;  VAR traced: BOOLEAN;  VAR brand: TEXT): BOOLEAN;
(* A set type: the debug type of its domain; DbgSetOf is NIL for any
   other type. *)
PROCEDURE DbgSetSetOf (d: DbgT;  domain: DbgT);
PROCEDURE DbgSetOf (d: DbgT): DbgT;
(* An open array type: the debug type of its element (itself an open
   array if the type has more than one open dimension); NIL for any other
   type.  As M3CG's declare_open_array describes it. *)
(* A procedure type's signature, as M3CG's declare_proctype describes it:
   its result (NIL: none, or one returned through a hidden argument), its
   formals (byRef: VAR, READONLY or an open array, passed by reference),
   its raises set by the exceptions' qualified names (raisesAny: RAISES
   ANY), and its calling convention (Target.CallingConvention.m3cg_id). *)
TYPE DbgFormal = RECORD name: TEXT;  type: DbgT;  byRef: BOOLEAN END;
TYPE DbgProcSig = REF RECORD
  result: DbgT := NIL;
  formals: REF ARRAY OF DbgFormal := NIL;
  raisesAny := FALSE;
  raises: REF ARRAY OF TEXT := NIL;
  callConv := 0;
END;
PROCEDURE DbgSetProcSig (d: DbgT;  sig: DbgProcSig);
PROCEDURE DbgProcSigOf (d: DbgT): DbgProcSig;
PROCEDURE DbgSetOpenOf (d: DbgT;  elt: DbgT);
PROCEDURE DbgOpenOf (d: DbgT): DbgT;

(* An object type, as M3CG's declare_object describes it: its supertype
   (NIL for ROOT or UNTRACED ROOT), brand and tracedness, and its own fields,
   at bit offsets within its own field area of fieldSize bits, which starts
   fieldOffset bits into the object (-1 if an opaque supertype hides it).
   Set by the front end on the debug type of a reference to the object. *)
TYPE DbgObj = REF RECORD
  super       : DbgT := NIL;
  superUID    : INTEGER := 0;
  brand       : TEXT := NIL;
  traced      := TRUE;
  fieldSize   := 0;
  fieldOffset := -1;
  methodOffset := -1;
  fields      : REF ARRAY OF DbgField := NIL;
  methods     : REF ARRAY OF DbgMethod := NIL;  (* its own new methods, not overrides *)
  name        : TEXT := NIL;     (* its qualified name, Module.T; NIL if none *)
END;
(* A method an object type declares: its name and the type of its signature
   (a procedure type).  Debug information only: the gcc back end names an
   object's methods in its stabs (declare_method). *)
TYPE DbgMethod = RECORD name: TEXT;  sig: DbgT END;
PROCEDURE DbgSetObject (d: DbgT;  o: DbgObj);
PROCEDURE DbgObject (d: DbgT): DbgObj;    (* NIL: not an object type *)

(* The variable an alloca holds: its debug type, and its parameter number
   (1-based) when it is a VALUE formal's copy, 0 for a local. *)
PROCEDURE SetAllocaDbg (alloca: Value;  d: DbgT;  argNo: INTEGER := 0;
                        line: INTEGER := 0;  indirect := FALSE);
(* line: where the variable is declared (0: unknown, its procedure's).
   indirect: the alloca holds the variable's address, not the variable
   (a WITH alias of a designator), as a VAR formal's parameter does. *)
PROCEDURE AllocaDbgIndirect (i: Insn): BOOLEAN;
PROCEDURE AllocaDbgType (i: Insn): DbgT;
PROCEDURE AllocaDbgArg (i: Insn): INTEGER;
PROCEDURE AllocaDbgLine (i: Insn): INTEGER;
(* A formal passed by reference (VAR, READONLY): the type of the variable
   the parameter points to. *)
PROCEDURE SetParamDbgType (p: Proc;  i: INTEGER;  d: DbgT;  line: INTEGER := 0);
PROCEDURE ParamDbgType (p: Proc;  i: INTEGER): DbgT;
PROCEDURE ParamDbgLine (p: Proc;  i: INTEGER): INTEGER;
(* A variable of an enclosing procedure, passed to p by value: its type. *)
PROCEDURE SetParamDbgValue (p: Proc;  i: INTEGER;  d: DbgT);
PROCEDURE ParamDbgValue (p: Proc;  i: INTEGER): DbgT;
TYPE BlockParam = RECORD name: TEXT;  type: T  END;

(*-------------------------------------------------------------- Procedure *)

TYPE Proc <: REFANY;

PROCEDURE NewProc(name: TEXT;
                  READONLY params: ARRAY OF Param;
                  result: T): Proc;

(* Replace p's parameter list and rebuild its param Values.  Used when a
   bodyless forward stub (built from source formals only) is reused as the real
   definition that also has lambda-lifted capture params. *)
PROCEDURE ProcSetParams(p: Proc;  READONLY params: ARRAY OF Param);

(*------------------------------------------------- procedure attributes *)

TYPE CallingConvention = {M3, C, WinAPI};
TYPE Linkage           = {External, Internal};

(* Default attributes after NewProc: no RAISES check, not noreturn,
   External linkage, M3 calling convention. *)

(* The procedure's RAISES clause, to be enforced (D10): an exception that
   would escape p and is not one of excs becomes a BlockedException runtime
   error.  The front end decides when a check is needed, as for CG (not for
   RAISES ANY, nor when no other exception can escape the body); if it is
   never called, p has no check.  Each lowering generates what its EH scheme
   needs. *)
PROCEDURE ProcSetRaises(p: Proc;  READONLY excs: ARRAY OF ExcDesc);
PROCEDURE ProcChecksRaises(p: Proc): BOOLEAN;
PROCEDURE ProcRaisesCount(p: Proc): INTEGER;
PROCEDURE ProcRaises(p: Proc;  i: INTEGER): ExcDesc;

PROCEDURE ProcSetNoReturn(p: Proc;  v: BOOLEAN);
PROCEDURE ProcIsNoReturn(p: Proc): BOOLEAN;

PROCEDURE ProcSetLinkage(p: Proc;  l: Linkage);
PROCEDURE ProcGetLinkage(p: Proc): Linkage;

PROCEDURE ProcSetCallingConvention(p: Proc;  cc: CallingConvention);
PROCEDURE ProcGetCallingConvention(p: Proc): CallingConvention;

(* An <*EXTERNAL*> procedure is a C function: a back end passes its record
   VALUE parameters and returns its record result as C does (#1539, #1218),
   not by address as a Modula-3 procedure's.  Its stub carries the debug
   types of those records: SetParamDbgType for a record VALUE parameter
   (only on an external stub, which has no body), and ProcSetResultDbg for
   a record result.  A Modula-3 procedure with a hidden Result parameter
   has the debug type of its result too, for a debugger's "_result". *)
PROCEDURE ProcSetExternal(p: Proc;  v: BOOLEAN);
PROCEDURE ProcIsExternal(p: Proc): BOOLEAN;
PROCEDURE ProcSetResultDbg(p: Proc;  d: DbgT);
PROCEDURE ProcResultDbg(p: Proc): DbgT;     (* NIL if none recorded *)

PROCEDURE ProcSetSrcLoc(p: Proc;  file: TEXT;  line: INTEGER);
PROCEDURE ProcSrcFile(p: Proc): TEXT;      (* NIL if no location recorded *)
PROCEDURE ProcSrcLine(p: Proc): INTEGER;   (* 0 if no location recorded *)

(* Set the module-global current source line; all subsequent addInsn calls
   stamp this line on the instruction.  Call before each statement. *)
PROCEDURE SetCurrentSrcLine(line: INTEGER);

(* Return the source line recorded on instruction i; 0 if unknown. *)
PROCEDURE InsnSrcLine(i: Insn): INTEGER;
PROCEDURE InsnUnbarriered(i: Insn): BOOLEAN;
(* TRUE for a load built by BuildUnbarrieredLoad. *)

PROCEDURE HoldsGcRef(t: T): BOOLEAN;
(* TRUE iff t is a gc_ref, or a struct or fixed array with one inside. *)

PROCEDURE InsnCheckCode(i: Insn): INTEGER;
PROCEDURE InsnCheckUnsigned(i: Insn): BOOLEAN;  (* range_check *)
(* nil_check, range_check, subscript_check: the M3CG.RuntimeError code
   reported when the check fails (D32); InsnSrcLine is its line. *)

PROCEDURE InsnBlockMap(i: Insn): GcMapBytes;
PROCEDURE InsnBlockStride(i: Insn): INTEGER;
(* gc.load_block: the gc map of one element, and the bytes between
   elements; see BuildGcLoadBlock. *)

PROCEDURE ProcName(p: Proc): TEXT;
PROCEDURE ProcParamCount(p: Proc): INTEGER;
PROCEDURE ProcParam    (p: Proc;  i: INTEGER): Value;
PROCEDURE ProcParamName(p: Proc;  i: INTEGER): TEXT;
PROCEDURE ProcParamMode(p: Proc;  i: INTEGER): ParamMode;
PROCEDURE ProcResultType(p: Proc): T;
PROCEDURE ProcEntry(p: Proc): Block;               (* the first block *)
PROCEDURE ProcBlockCount(p: Proc): INTEGER;
PROCEDURE ProcBlock(p: Proc;  i: INTEGER): Block;
PROCEDURE ProcAddBlock(p: Proc;  b: Block);

(*------------------------------------------------------------------ Block *)

TYPE Block <: REFANY;

PROCEDURE NewBlock(label: TEXT;
                   READONLY params: ARRAY OF BlockParam): Block;
PROCEDURE BlockLabel(b: Block): TEXT;
PROCEDURE BlockParamCount(b: Block): INTEGER;
PROCEDURE BlockParamValue(b: Block;  i: INTEGER): Value;
PROCEDURE BlockInsnCount(b: Block): INTEGER;
PROCEDURE BlockInsn(b: Block;  i: INTEGER): Insn;
PROCEDURE BlockIsTerminated(b: Block): BOOLEAN;
                                             (* TRUE if last insn is a terminator *)

(* The EH scope b belongs to; a block not given one is in its procedure's
   root scope. *)
PROCEDURE BlockScope(b: Block): Scope;
PROCEDURE BlockSetScope(b: Block;  s: Scope);

(*-------------------------------------------------------------- EH scopes *)

(* D26.  The blocks of a procedure stay a flat list; each belongs to one EH
   scope, and the scopes form a tree rooted at the procedure's scope.
   - An Except scope (TRY/EXCEPT) protects its blocks; it has handlers, each
     an exception (NIL: ELSE) and the entry block of the handler's code,
     which takes the exception's argument as its one parameter if the
     handler uses it.
   - A Finally scope (TRY/FINALLY, LOCK) protects its blocks; it has the
     entry block of its FINALLY code.
   - A Handler or FinallyCode scope holds one handler's or the FINALLY's
     code.  Its parent is its TRY scope's parent (it is not protected by its
     own TRY), and the TRY scope is its owner.  It is entered only by the EH
     mechanism.  FINALLY code finishes with end_finally, which resumes the
     outcome that entered it; leaving it otherwise replaces that outcome.
   Control enters an Except or Finally scope by a branch from its parent to
   its entry block; any other edge between scopes leaves scopes and must be
   unwind_to or ret_through_envelope (D8). *)

TYPE Scope <: REFANY;
TYPE ScopeKind = {Proc, Except, Finally, Handler, FinallyCode};
TYPE Handler = RECORD
  exc:   ExcDesc;   (* NIL: the ELSE handler *)
  entry: Block;
END;

PROCEDURE ProcScope(p: Proc): Scope;                (* the root, kind Proc *)
PROCEDURE NewScope(p: Proc;  kind: ScopeKind;  parent: Scope;
                   owner: Scope := NIL): Scope;
                                             (* not Proc; owner: the TRY scope,
                                                for Handler and FinallyCode *)
PROCEDURE ProcScopeCount(p: Proc): INTEGER;         (* including the root *)
PROCEDURE ProcMayReraise(p: Proc): BOOLEAN;
(* p can re-raise an exception through the module's re-raise hook: it has a
   Finally scope (TRY FINALLY, LOCK), or an Except scope with no ELSE
   handler.  A TRY EXCEPT ELSE never re-raises. *)
PROCEDURE ProcScopeAt(p: Proc;  i: INTEGER): Scope; (* 0 is the root *)

PROCEDURE ScopeKindOf(s: Scope): ScopeKind;
PROCEDURE ScopeParent(s: Scope): Scope;             (* NIL for the root *)
PROCEDURE ScopeOwner(s: Scope): Scope;              (* Handler, FinallyCode *)
PROCEDURE ScopeIndex(s: Scope): INTEGER;            (* its ProcScopeAt index *)
PROCEDURE ScopeSetEntry(s: Scope;  b: Block);       (* the first protected block *)
PROCEDURE ScopeEntry(s: Scope): Block;
PROCEDURE ScopeAddHandler(s: Scope;  exc: ExcDesc;  entry: Block);
PROCEDURE ScopeHandlerCount(s: Scope): INTEGER;
PROCEDURE ScopeHandler(s: Scope;  i: INTEGER): Handler;
PROCEDURE ScopeSetFinally(s: Scope;  entry: Block);
PROCEDURE ScopeFinally(s: Scope): Block;            (* NIL unless Finally *)
PROCEDURE ScopeIsAncestor(a, s: Scope): BOOLEAN;    (* a = s or encloses s *)

PROCEDURE ScopeSetLock(s: Scope);
PROCEDURE ScopeIsLock(s: Scope): BOOLEAN;
(* Finally scope s is a LOCK's: its FINALLY code calls the mutex's release
   method, and does nothing else. *)

(* How a Finally scope's FINALLY code runs for an exception under ex_frame,
   if it needs no setjmp (MSIROutline.ForFrames sets these, for the
   lowerings; the other exits run the FINALLY code in the procedure). *)
PROCEDURE ScopeSetCleanup(s: Scope;  q: Proc;  env: Value);
PROCEDURE ScopeCleanup(s: Scope): Proc;             (* the runtime calls it... *)
PROCEDURE ScopeCleanupEnv(s: Scope): Value;         (* with this argument *)
PROCEDURE ScopeSetMutex(s: Scope;  mu: Value);
PROCEDURE ScopeMutex(s: Scope): Value;              (* the runtime releases it *)

(*--------------------------------------------------------------- Module *)

TYPE Module <: REFANY;

PROCEDURE NewModule(name: TEXT): Module;
PROCEDURE ModuleName(m: Module): TEXT;

PROCEDURE ModuleInfoName(m: Module): TEXT;
(* The RT0 ModuleInfo struct symbol: <Name>_I3_info for interfaces, <Name>_M3_info
   for modules — distinct so a MODULE Z EXPORTS Z pair does not collide. *)
PROCEDURE ModuleSrcFile(m: Module): TEXT;             (* RT0.ModuleInfo.file; NIL if unset *)
PROCEDURE ModuleSetSrcFile(m: Module;  f: TEXT);      (* records once (first non-NIL wins) *)
PROCEDURE ModuleSetIsInterface(m: Module;  isInterface: BOOLEAN);
PROCEDURE ModuleIsInterface(m: Module): BOOLEAN;
PROCEDURE SetModuleTarget(m: Module;  triple, datalayout: TEXT);

(* Modula-3's typing of memory (O25), for a back end's alias information.
   In a module whose memory is typed, a field reached through a field.addr
   is reached through no field.addr of another field, in any module, unless
   the field's container type is punned: the module views memory of that
   type as another type too (LOOPHOLE, ADR, an ADDRESS converted to a
   reference, or a record or object holding one).  So two accesses through
   field.addrs of different fields, neither of a punned container, touch
   different memory.  Accesses through a punned container's field.addr, and
   every other access, promise nothing.  A safe module's memory is typed
   and it puns nothing; the guarantee also rests on every unsafe module
   handing other modules no memory under two types (O25).  A module's
   memory is untyped (the default) when the front end does not vouch for
   it. *)
PROCEDURE ModuleSetTypedMemory(m: Module;  typed: BOOLEAN);
PROCEDURE ModuleTypedMemory(m: Module): BOOLEAN;
PROCEDURE ModuleAddPunned(m: Module;  uid: INTEGER);
(* the type whose GlobalUID is uid is punned in m *)
PROCEDURE ModuleIsPunned(m: Module;  uid: INTEGER): BOOLEAN;
PROCEDURE ModulePunnedCount(m: Module): INTEGER;
PROCEDURE ModulePunned(m: Module;  i: INTEGER): INTEGER;
(* the punned types' GlobalUIDs, in increasing order *)

(* The module's type table (O24, MSIRToC step 1): an index from GlobalUID
   to the MSIR types of the Modula-3 record, object, array and open array
   types the module names, as the front end built them (TStruct, TObject,
   TFixedArray, TOpenArray, each with its TypeUID).  It holds every
   container a field.addr names, every such type an MSIR type in the
   module carries the GlobalUID of, and, closed over containment, the types
   those hold inline and the supertypes of its object types.  A back end
   that names fields (MSIRToC's member access) finds a field.addr's
   container here by its uid, and the field by its index: an object type's
   own field of that index, or a struct's field of that index among its
   named fields (a field named "" is padding).  The other lowerings do not
   read it, and it changes no code.

   Where a type's code is not its own MSIR type (a packed record or array,
   which MSIR types as bytes; an object type below an opaque supertype,
   which MSIR types as a reference to void) the front end builds one for
   the table, used by no code: a struct whose fields may be off a byte
   (bitSize), an array of a stride under a byte (ArrayStride), an object
   whose data offset is unknown (ObjectDataOffset). *)
PROCEDURE ModuleAddType(m: Module;  t: T);
(* Index t, of kind Struct, Object, FixedArray or OpenArray, by its TypeUID
   (not 0), unless m indexes a type of that uid already. *)
PROCEDURE ModuleType(m: Module;  uid: INTEGER): T;
(* The type indexed by uid, or NIL. *)
PROCEDURE ModuleTypeCount(m: Module): INTEGER;
PROCEDURE ModuleTypeAt(m: Module;  i: INTEGER): T;
(* in increasing GlobalUID *)

PROCEDURE ModuleTriple(m: Module): TEXT;
PROCEDURE ModuleDataLayout(m: Module): TEXT;

(* Every runtime (RTHooks) procedure the lowered module calls, bound per
   module (D34): the check fault (ReportFault, D32), type tests (D33), RAISE
   (D35), the allocators (D34), the GC barriers (D30), TYPECASE, the EH
   lowerings' re-raise, ex_frame and ex_stack RAISES hooks, and the TEXT
   literal methods.
   MSIRRuntime.Hooks says which a module needs; the front end binds each to
   its RTHooks procedure, so the names come from the compiler's view of
   RTHooks.  A NIL hook is one the module does not use. *)
(* The allocators, NewTracedRef to NewUntracedArray, return memory that
   nothing else reaches (O25), and the back ends may take it so. *)
TYPE RtHook = {ReportFault, CheckIsType, RaiseEx,
               NewTracedRef, NewUntracedRef, NewTracedObj, NewUntracedObj,
               NewTracedArray, NewUntracedArray,
               CheckLoadTracedRef, CheckStoreTraced, CheckLoadTracedBlock,
               ScanTypecase, ResumeRaiseEx, PushEFrame, PopEFrame, CheckRaises,
               TextLitInfo, TextLitGetChar, TextLitGetWideChar,
               TextLitGetChars, TextLitGetWideChars, RegisterCoverage};
PROCEDURE SetModuleRtHook(m: Module;  h: RtHook;  p: Proc);
PROCEDURE ModuleRtHook(m: Module;  h: RtHook): Proc;
PROCEDURE ModuleAddProc(m: Module;  p: Proc);
PROCEDURE ModuleProcCount(m: Module): INTEGER;
PROCEDURE ModuleProc(m: Module;  i: INTEGER): Proc;

(*-------------------------------------------------- exception descriptors *)

(* A per-exception static descriptor: { uid: i64, name: ptr, implicit: i64 }.
   Created by NewExcDesc; emitted as a module-level internal global.
   implicit: the exception was declared <*IMPLICIT*> (RuntimeError.E), so
   under ex_frame it passes a RAISES frame that does not list it.
   uid = M3FP.ToInt(fingerprint of exception global name) — 32-bit hash.
   The Value returned by ExcDescValue has ptr type; MSIRRuntime passes it
   as RTHooks.RaiseEx's exception argument when it expands raise (D35). *)
TYPE ExcDesc <: REFANY;

PROCEDURE NewExcDesc(name: TEXT;  uid: INTEGER;  display: TEXT := NIL;
                     argType: T := NIL;  argByRef := FALSE;
                     implicit := FALSE): ExcDesc;
PROCEDURE ExcDescArgType (d: ExcDesc): T;    (* the argument's type; NIL if none *)
(* TRUE if the raise passes the argument's address rather than its value in
   the activation's argument word (the front end's convention). *)
PROCEDURE ExcDescArgByRef (d: ExcDesc): BOOLEAN;
PROCEDURE SetExcDescArg (d: ExcDesc;  argType: T;  argByRef: BOOLEAN);
(* For an argument passed by reference: the typecell of a REF to the
   argument's type, for the heap box a RAISE copies it into (D35).  Set by
   the front end when it first raises the exception in a module.  The
   descriptor is the module's, so cell is a module-level value, never a
   procedure's: the typecell's address or, if linked, the address of the
   type link whose first word the linker sets to the typecell (another
   unit's cell), which the lowering loads at each raise. *)
PROCEDURE SetExcDescBoxCell (d: ExcDesc;  cell: Value;  linked: BOOLEAN);
PROCEDURE ExcDescBoxCell (d: ExcDesc): Value;
PROCEDURE ExcDescBoxLinked (d: ExcDesc): BOOLEAN;
PROCEDURE ExcDescName (d: ExcDesc): TEXT;    (* LLVM global symbol *)
PROCEDURE ExcDescUID  (d: ExcDesc): INTEGER;
PROCEDURE ExcDescDisplay (d: ExcDesc): TEXT; (* qualified name, e.g. "Main.a"; NIL if none *)
PROCEDURE ExcDescImplicit (d: ExcDesc): BOOLEAN;
PROCEDURE ExcDescValue(d: ExcDesc): Value;   (* ptr to descriptor *)

PROCEDURE ModuleAddExcDesc  (m: Module;  d: ExcDesc);
PROCEDURE ModuleExcDescCount(m: Module): INTEGER;
PROCEDURE ModuleExcDesc     (m: Module;  i: INTEGER): ExcDesc;

(*----------------------------------------------- type descriptors (type_cells) *)

(* A TypeCell or ObjectTypeCell static global, emitted into the .ll and
   linked into the RT0.ModuleInfo.type_cells list for RTLinker.FixTypes.
   For REF types: a base TypeCell (96 bytes on 64-bit).
   For OBJECT types: an ObjectTypeCell (152 bytes) with defaultMethods set
   so AllocateTracedObj -> InitObj stores the vtable without needing linkProc. *)
TYPE TypeDesc <: REFANY;

(* uid = Type.GlobalUID = M3FP.ToInt(fp), a 32-bit hash of the 64-bit fingerprint.
   kind: ORD(M3RT.TypeKind) — Ref=1, Obj=2, Array=3.
   dataSize and dataAlignment in bytes (TC_dataSize, TC_dataAlignment).
   methods: names of vtable function symbols, one per slot (OBJECT only).
   methodBytes: total vtable byte size; -1 means compute from methods array. *)
PROCEDURE NewTypeDesc(name: TEXT; uid: INTEGER; isTraced: BOOLEAN;
                      kind: INTEGER; dataSize: INTEGER;
                      dataAlignment: INTEGER;
                      parentUID: INTEGER := 0;
                      READONLY methods: ARRAY OF TEXT := ARRAY OF TEXT{};
                      methodBytes: INTEGER := -1): TypeDesc;
PROCEDURE TypeDescName        (d: TypeDesc): TEXT;
PROCEDURE TypeDescValue       (d: TypeDesc): Value;   (* ptr to the TypeCell global *)
PROCEDURE TypeDescUID         (d: TypeDesc): INTEGER;
(* Set / get the fingerprint's eight bytes (a Fingerprint.T's, in memory order).
   SetTypeDescFP must be called after NewTypeDesc with the actual fingerprint
   so that TC_fp in the emitted TypeCell matches the real backend. *)
PROCEDURE SetTypeDescFP(d: TypeDesc; READONLY b: ARRAY OF [0..255]);
PROCEDURE TypeDescFPByte(d: TypeDesc; i: INTEGER): INTEGER;
PROCEDURE TypeDescTraced      (d: TypeDesc): BOOLEAN;
PROCEDURE TypeDescKind        (d: TypeDesc): INTEGER; (* ORD(M3RT.TypeKind) *)
PROCEDURE TypeDescSize        (d: TypeDesc): INTEGER; (* dataSize in bytes *)
PROCEDURE TypeDescAlign       (d: TypeDesc): INTEGER; (* dataAlignment in bytes *)
PROCEDURE TypeDescParentUID   (d: TypeDesc): INTEGER; (* OBJ: parent fingerprint *)
PROCEDURE SetTypeDescUserName (d: TypeDesc; name: TEXT); (* user-visible name for TC_name *)
PROCEDURE SetTypeDescInitProc (d: TypeDesc; procName: TEXT); (* OBJ: field-default init proc *)
PROCEDURE TypeDescInitProcName(d: TypeDesc): TEXT;           (* NIL if none *)
PROCEDURE TypeDescUserName    (d: TypeDesc): TEXT;       (* user-visible name or NIL *)
PROCEDURE TypeDescMethodBytes (d: TypeDesc): INTEGER; (* OBJ: vtable byte size *)
PROCEDURE TypeDescMethodCount (d: TypeDesc): INTEGER;
PROCEDURE TypeDescMethod      (d: TypeDesc;  i: INTEGER): TEXT;
(* Method initialisers: one per method (own or override) with a proc
   default.  When useLinkProc is set the emitter produces defaultMethods=NIL
   + a linkProc that stores each proc at declBase+offBytes (declBase const
   if known, else runtime OTC_methodOffset of declUID's cell). *)
PROCEDURE AddTypeDescMethodInit(d: TypeDesc;  proc: TEXT;  offBytes: INTEGER;
                                declBaseKnown: BOOLEAN;  declBase: INTEGER;
                                declUID: INTEGER);
PROCEDURE TypeDescMethodInitCount   (d: TypeDesc): INTEGER;
PROCEDURE TypeDescMethodInitProc    (d: TypeDesc;  i: INTEGER): TEXT;
PROCEDURE TypeDescMethodInitOff     (d: TypeDesc;  i: INTEGER): INTEGER;
PROCEDURE TypeDescMethodInitBaseKnown(d: TypeDesc;  i: INTEGER): BOOLEAN;
PROCEDURE TypeDescMethodInitBase    (d: TypeDesc;  i: INTEGER): INTEGER;
PROCEDURE TypeDescMethodInitDeclUID (d: TypeDesc;  i: INTEGER): INTEGER;
PROCEDURE SetTypeDescUseLinkProc(d: TypeDesc; b: BOOLEAN);
PROCEDURE TypeDescUseLinkProc   (d: TypeDesc): BOOLEAN;
(* Array TypeCell extensions (kind = ORD(M3RT.TypeKind.Array)). *)
PROCEDURE TypeDescSetArrayInfo(d: TypeDesc; nDimensions, elementSize: INTEGER);
PROCEDURE TypeDescNDimensions (d: TypeDesc): INTEGER;
PROCEDURE TypeDescElementSize (d: TypeDesc): INTEGER;

(* Runtime type maps, built by the front end (TipeMap / TipeDesc) exactly as
   for the C backend, attached here as raw bytes and emitted verbatim into
   the TypeCell.  NIL/empty => the corresponding TypeCell field is NIL.
   - gc_map (TC_gc_map): refs-only RTMapOp program the collector interprets
     to trace/fix up references inside the referent during a moving GC.
   - type_map (TC_type_map): full RTMapOp program (every field, not just
     refs) interpreted by RTTypeMap.WalkRef — the pickle ver1 machinery.
   - type_desc (TC_type_desc): RTTipe type description (op count + preorder
     type AST) — the pickle ver2 / ConvertPacking machinery. *)
TYPE GcMapBytes = REF ARRAY OF [0..255];
(* Front-end TipeMap bytes covering the module's traced globals (RT0.ModuleInfo
   gc_map/var_map).  Offsets are module-segment-relative (t.offset). *)
PROCEDURE SetModuleGcMap (m: Module;  bytes: GcMapBytes);
PROCEDURE ModuleGcMap    (m: Module): GcMapBytes;
PROCEDURE SetModuleGcFlags (m: Module;  flags: INTEGER);
PROCEDURE ModuleGcFlags    (m: Module): INTEGER;
(* RT0.ModuleInfo.gc_flags: which barriers the module's code carries, set by
   the front end as for the C payload (Module.m3): GC_gen (1) for the write
   barriers, GC_inc (2) for the read barriers.  Default 3 (both). *)
PROCEDURE SetTypeDescGcMap    (d: TypeDesc;  bytes: GcMapBytes);
PROCEDURE TypeDescGcMap       (d: TypeDesc): GcMapBytes;
PROCEDURE SetTypeDescTypeMap  (d: TypeDesc;  bytes: GcMapBytes);
PROCEDURE TypeDescTypeMap     (d: TypeDesc): GcMapBytes;
PROCEDURE SetTypeDescPickleDesc (d: TypeDesc;  bytes: GcMapBytes);
PROCEDURE TypeDescPickleDesc    (d: TypeDesc): GcMapBytes;
(* BRANDED types: the brand's characters (target byte order, no terminating
   NUL) and the size of one character.  Lowered to the RT0 brand record
   (an INTEGER byte count, then the characters and a NUL) for TC_brand. *)
PROCEDURE SetTypeDescBrand (d: TypeDesc;  chars: GcMapBytes;  charBytes: INTEGER);
PROCEDURE TypeDescBrand    (d: TypeDesc;  VAR charBytes: INTEGER): GcMapBytes;

PROCEDURE ModuleAddTypeDesc  (m: Module;  d: TypeDesc);

(* Debug types the module's debug info must keep though no variable uses
   them (DICompileUnit retainedTypes): an object type with a typecell here,
   so a debugger can show an object under its dynamic type. *)
PROCEDURE ModuleRetainDbgType      (m: Module;  d: DbgT);

(* A global variable's debug info: its source name (without the module,
   which is its DWARF scope), its type and declaration line, and where it
   lives: byteOff bytes into the LLVM global sym. *)
PROCEDURE ModuleAddDbgGlobal (m: Module;  name: TEXT;  d: DbgT;
                              line: INTEGER;  sym: TEXT;  byteOff: INTEGER);
PROCEDURE ModuleDbgGlobalCount (m: Module): INTEGER;
PROCEDURE ModuleDbgGlobal (m: Module;  i: INTEGER;
                           VAR name: TEXT;  VAR d: DbgT;  VAR line: INTEGER;
                           VAR sym: TEXT;  VAR byteOff: INTEGER);
PROCEDURE ModuleRetainedDbgTypeCount(m: Module): INTEGER;

(* The unit's opaque types and full revelations, by type UID, as the CG
   walk declares them to M3CG (declare_opaque, reveal_opaque): a debugger
   (m3gdb) finds what an opaque type such as Text.T is through them. *)
PROCEDURE ModuleAddOpaque (m: Module;  uid, superUID: INTEGER);
PROCEDURE ModuleAddReveal (m: Module;  lhsUID, rhsUID: INTEGER);
PROCEDURE ModuleTypeRelCount (m: Module): INTEGER;
PROCEDURE ModuleTypeRel (m: Module;  i: INTEGER;
                         VAR isReveal: BOOLEAN;  VAR a, b: INTEGER);
PROCEDURE ModuleRetainedDbgType    (m: Module;  i: INTEGER): DbgT;
PROCEDURE ModuleTypeDescCount(m: Module): INTEGER;
PROCEDURE ModuleTypeDesc     (m: Module;  i: INTEGER): TypeDesc;

(* Create a ptr-typed value that refers to the TypeCell global named 'name'.
   Used in proc bodies before the TypeCell global is registered (forward ref). *)
PROCEDURE TypeCellRef (name: TEXT): Value;

(*----------------------------------------------- type cell references (cell_ptrs) *)

(* Analog of RT0.TypeLink / CG cell_ptrs.  Each entry is a { ptr defn, i64 uid }
   global added to MI_type_cell_ptrs.  RTLinker.ResolveTypeLinks fills defn with
   the actual TypeCell pointer at module-init time.
   uid = Type.GlobalUID (32-bit hash of 64-bit FP); stored as i64 in LLVM IR.
   Loading defn at runtime (after RTLinker) gives the TypeCell pointer. *)
TYPE TypeLink <: REFANY;

PROCEDURE NewTypeLink (name: TEXT;  uid: INTEGER): TypeLink;
PROCEDURE TypeLinkName (tl: TypeLink): TEXT;
PROCEDURE TypeLinkUID  (tl: TypeLink): INTEGER;

PROCEDURE ModuleAddTypeLink  (m: Module;  tl: TypeLink);
PROCEDURE ModuleTypeLinkCount(m: Module): INTEGER;
PROCEDURE ModuleTypeLink     (m: Module;  i: INTEGER): TypeLink;

(* REVEAL records — analog of RT0.Revelation, the module's full_rev and
   partial_rev arrays.  Each entry records (lhs_id = opaque UID, rhs_id =
   revealed UID).  A full revelation (T = U) lets
   RTLinker.NoteFullRevelation map opaque TypeLinks to revealed TypeCells;
   a partial one (T <: U) is checked at startup by
   RTLinker.VerifyModuleTypes.  Each kind is in the order the front end
   adds it. *)
TYPE Revelation <: REFANY;

PROCEDURE NewRevelation (lhsUID, rhsUID: INTEGER;  partial := FALSE): Revelation;
PROCEDURE RevelationLhsUID (r: Revelation): INTEGER;
PROCEDURE RevelationRhsUID (r: Revelation): INTEGER;
PROCEDURE RevelationIsPartial (r: Revelation): BOOLEAN;

PROCEDURE ModuleAddRevelation  (m: Module;  r: Revelation);
PROCEDURE ModuleRevelationCount(m: Module): INTEGER;
PROCEDURE ModuleRevelation     (m: Module;  i: INTEGER): Revelation;

(* TEXT literals, added by the front end as it compiles them.  chars holds the
   characters (for a wide literal, cnt < 0 and chars holds each WIDECHAR as
   its bytes in the target's byte order); cnt is the length.  ModuleAddTextLit returns the
   literal's uid, its index here; an equal literal added again gets the same
   uid. *)
PROCEDURE ModuleAddTextLit  (m: Module;  chars: TEXT;  cnt: INTEGER): INTEGER;
PROCEDURE ModuleTextLitCount(m: Module): INTEGER;
PROCEDURE ModuleTextLitChars(m: Module;  uid: INTEGER): TEXT;
PROCEDURE ModuleTextLitCnt  (m: Module;  uid: INTEGER): INTEGER;




(*----------------------------------------------- import binders *)

(* Register an imported module's binder function name (e.g. "Fmt_M3").
   The emitter builds the RT0.ImportInfo chain from these. *)
PROCEDURE ModuleAddImportBinder  (m: Module;  binder: TEXT);
PROCEDURE ModuleImportBinderCount(m: Module): INTEGER;
PROCEDURE ModuleImportBinder     (m: Module;  i: INTEGER): TEXT;

(*------------------------------------------------- exported interfaces *)

(* The interfaces the unit exports, by name, in the order the front end
   notes them, each once; an interface exports itself.  Debug information
   only: the gcc back end lists them in the unit's stabs (export_unit). *)
PROCEDURE ModuleAddExport  (m: Module;  name: TEXT);
PROCEDURE ModuleExportCount(m: Module): INTEGER;
PROCEDURE ModuleExport     (m: Module;  i: INTEGER): TEXT;

(*-------------------------------------------------------- module globals *)

TYPE Global <: REFANY;

(* A module-level global. If isTraced, the slot must be registered as a
   GC root in the module descriptor (D14) and stores go through
   gc.store; loads go through gc.load. Otherwise plain load/store. *)
PROCEDURE NewGlobal(name: TEXT;  type: T;  isTraced: BOOLEAN;
                    isExternal: BOOLEAN := FALSE): Global;
PROCEDURE GlobalName       (g: Global): TEXT;
PROCEDURE GlobalType       (g: Global): T;
PROCEDURE GlobalSetWeak    (g: Global);          (* mark weak linkage *)
PROCEDURE GlobalIsWeak     (g: Global): BOOLEAN;
PROCEDURE GlobalSetPrivate (g: Global);          (* mark internal linkage *)
PROCEDURE GlobalIsPrivate  (g: Global): BOOLEAN;
PROCEDURE GlobalIsTraced   (g: Global): BOOLEAN;
PROCEDURE GlobalIsExternal    (g: Global): BOOLEAN;
PROCEDURE GlobalByteOffset    (g: Global): INTEGER; (* -1 for external/standalone *)

PROCEDURE GlobalSetStructField(g: Global;  byteOff: INTEGER;  ref: Value);
PROCEDURE GlobalValue(g: Global): Value;
PROCEDURE GlobalSetBackingBytes(g: Global;  n: INTEGER); (* indirect: set [n x i8] backing size *)
PROCEDURE GlobalBackingBytes   (g: Global): INTEGER;     (* 0 if not a backing-storage global *)
PROCEDURE GlobalAddrValue      (g: Global): Value;       (* @Name as a ptr constant *)
                                             (* an addressable Value:
                                                gc_slot type if traced,
                                                ptr type otherwise *)

PROCEDURE ModuleAddGlobal(m: Module;  g: Global);

(* Record a compile-time-constant initial value for an embedded user global at
   byteOff within @Mod_M3_info.  Emitted by an early global constructor (before
   any module body runs) because the user region is otherwise a zero blob and
   some globals (RTType's InfoMap tables) are read during RTLinker startup. *)
PROCEDURE ModuleAddGlobalInit(m: Module;  byteOff: INTEGER;  val: Value);
PROCEDURE ModuleGlobalInitCount(m: Module): INTEGER;
PROCEDURE ModuleGlobalInitOffset(m: Module;  i: INTEGER): INTEGER;
PROCEDURE ModuleGlobalInitValue(m: Module;  i: INTEGER): Value;

(* Number of fields in RT0.ModuleInfo.  Its byte size is M3RT.MI_SIZE;
   MSIRToLLVM checks its field table against M3RT's MI_* offsets (D24). *)
CONST MI_nFields = 13;

(* Record that a user global extends to endByteOff in the module struct (used
   when placing globals at the front-end's canonical Variable offset rather than
   MSIR's dense packing, so cross-module importers agree). *)
PROCEDURE ModuleNoteGlobal(m: Module;  endByteOff: INTEGER);
PROCEDURE ModuleGlobalStructSize(m: Module): INTEGER;

(* Mark m as not describing all of its unit's data: some part the unit
   lays out (for other units to read) has no MSIR form yet.  A backend that
   must reproduce the unit's data exactly (MSIRToM3CG) then declines it.
   The first reason is kept; NIL from ModuleIncomplete means complete. *)
PROCEDURE ModuleSetIncomplete(m: Module;  reason: TEXT);
PROCEDURE ModuleIncomplete(m: Module): TEXT;
(* Total byte size of the module struct = MI_SIZE + embedded user globals. *)
PROCEDURE ModuleGlobalCount(m: Module): INTEGER;
PROCEDURE ModuleGlobal(m: Module;  i: INTEGER): Global;

(*---------------------------------------------- constant array globals *)

(* A private constant [N x eltType] global, used to materialise
   CONST ARRAY OF T values for subscript LValue operations.
   Emitted as: @constarray_K = private constant [N x eltType] [...] *)
TYPE ConstArray <: REFANY;

PROCEDURE NewConstArray(name: TEXT; eltType: T;
                        READONLY elts: ARRAY OF Value): ConstArray;
PROCEDURE ConstArrayName    (ca: ConstArray): TEXT;
PROCEDURE ConstArrayEltType (ca: ConstArray): T;
PROCEDURE ConstArrayEltCount(ca: ConstArray): INTEGER;
PROCEDURE ConstArrayElt     (ca: ConstArray; i: INTEGER): Value;
PROCEDURE ConstArrayValue   (ca: ConstArray): Value;  (* ptr to the global *)
(* A writable array: initialized like the others, but in writable storage
   (a unit's coverage table, D38). *)
PROCEDURE ConstArraySetWritable(ca: ConstArray);
PROCEDURE ConstArrayIsWritable (ca: ConstArray): BOOLEAN;

PROCEDURE ModuleAddConstArray  (m: Module; ca: ConstArray);
PROCEDURE ModuleConstArrayCount(m: Module): INTEGER;
PROCEDURE ModuleConstArray     (m: Module; i: INTEGER): ConstArray;

(*------------------------------------------------------------------- Insn *)

TYPE Insn <: REFANY;

TYPE Op = {
  (* memory *)
  Alloca,    (* static-count stack alloc: alloca T, i64 N    *)
  AllocaDyn, (* dynamic-count stack alloc: alloca i8, i64 %n — byteCount is operand 0 *)
  Load, Store, GcLoad, GcStore, GcDirty, GcLoadBlock,
  (* integer arithmetic *)
  IAdd, ISub, IMul, IDiv, IMod,
  IUDiv, IUMod,                          (* Word.Divide / Word.Mod *)
  IAnd, IOr, IXor, IShl, ILShr, IAShr,  (* bitwise / shift *)
  IRotL, IRotR,                          (* rotate left/right → llvm.fshl/fshr *)
  Select,                                (* conditional select: select i1, T, T → T *)
  (* float arithmetic *)
  FAdd, FSub, FMul, FDiv, FNeg,
  (* compare *)
  ICmp, FCmp,
  (* control *)
  Br, CondBr, Ret, Unreachable,
  UnwindTo, RetThroughEnvelope,        (* cross-envelope exits *)
  EndFinally,                          (* FINALLY code done: resume (D26) *)
  HandlerActivation,                   (* the handled exception's activation *)
  (* call / alloc *)
  Call, Invoke, New,
  (* M3 object/RTTI intrinsics *)
  Method, Narrow, Istype, Typecase,
  Case,         (* CASE: a multi-way branch on an integer (terminator) *)
  (* exception *)
  Raise,
  LandingPad,   (* LLVM landingpad instruction; cleanup or catch _ZTI6_M3Exc *)
  ExtractValue, (* extract field from a struct aggregate by index *)
  Resume,       (* LLVM resume — re-throw after landingpad (terminator) *)
  (* open arrays *)
  OpenArraySize, OpenArrayElemAddr,
  OpenArrayNew,
  (* fixed arrays *)
  ArrayElemAddr,
  (* records and objects (O25) *)
  FieldAddr,    (* the address of a named field: base plus its offset *)
  (* runtime checks *)
  SubscriptCheck, NilCheck, RangeCheck,
  Fault,        (* a runtime error known to be inevitable (terminator) *)
  ShapeCheck,   (* two array dimension counts must be equal *)
  (* coverage (-Z, D38) *)
  CovCount,     (* add 1 to a counter in the unit's coverage table *)
  CovRegister,  (* register the unit's coverage table with the runtime *)
  (* type conversion / casting *)
  Convert,
  SIToFP,     (* signed integer → float *)
  FPToSI,     (* float → signed integer *)
  FPExt,      (* float extension (narrower → wider) *)
  FPTrunc,    (* float truncation (wider → narrower) *)
  ZExt,       (* zero-extend integer *)
  SExt,       (* sign-extend integer *)
  INarrow,    (* integer narrowing to a smaller width (VAL, stores, results) *)
  FPFloor,    (* floor(x): round toward -inf; lowers to llvm.floor.* *)
  FPCeil,     (* ceil(x):  round toward +inf; lowers to llvm.ceil.* *)
  FPRound,    (* round-half-to-even (FloatMode.RoundDefault=NearestElseEven); lowers to llvm.roundeven.* *)
              (* These three give a floating-point integer of any magnitude;
                 infinities and NaNs give themselves.  Where the result is
                 zero its sign may differ between lowerings. *)
  FPAbs,      (* fabs(x): floating-point absolute value; lowers to llvm.fabs.* *)
  (* sets (D19), on multi-word sets typed iN *)
  SetUnion, SetIntersect, SetDifference, SetMember,
  SetSymDifference, SetSingleton, SetRange,
  (* indirect dispatch *)
  PtrAdd,         (* getelementptr ptr, ptr %base, i64 N  — vtable slot address *)
  PtrAddDyn,      (* ADDRESS + INTEGER: base plus a run-time byte offset *)
  CallIndirect,   (* call via function-pointer value (no static Proc target) *)
  InvokeIndirect, (* invoke via function-pointer value, with normal/unwind targets *)
  (* atomic memory operations *)
  AtomicFence,    (* fence <ordering> *)
  AtomicLoad,     (* %v = load atomic T, ptr %p <ordering>, align N; targetType = elem type *)
  AtomicStore,    (* store atomic T %v, ptr %p <ordering>, align N; no result *)
  AtomicRMW,      (* %old = atomicrmw <op> ptr %p, T %v <ordering>; targetType = elem type *)
  AtomicCmpXchg,  (* %ok = cmpxchg expanded (load exp, cmpxchg, store back); result = i1 *)
  (* checked integer arithmetic (-OverflowChk): the result, or the fault
     checkCode (RuntimeError.IntegerOverflow) at srcLine if the signed
     operation overflows.  Check ops: MSIRRuntime.Expand replaces each with
     the flag below, a branch to the fault, and the plain operation. *)
  IAddOvf, ISubOvf, IMulOvf,
  (* pure, i1: does the signed operation on its two operands overflow?
     MSIRToLLVM lowers them to llvm.s{add,sub,mul}.with.overflow *)
  IAddOverflows, ISubOverflows, IMulOverflows
};

TYPE CmpPred = {
  Eq, Ne,
  Slt, Sle, Sgt, Sge,
  Ult, Ule, Ugt, Uge
};

TYPE FCmpPred = {
  OEq, ONe,   (* ordered: both not NaN *)
  OLt, OLe, OGt, OGe,
  ORd,        (* ordered: neither NaN *)
  UNe,        (* unordered or not equal *)
  ULt, ULe, UGt, UGe
};

TYPE MemOrder = { Relaxed, Release, Acquire, AcqRel, SeqCst };

(* The front end's read-barrier decision (D30) for an atomic op that reads a
   traced reference (atomic.load, atomic.rmw xchg): Read, the result gets
   the read barrier; None, it needs none (a load from the frame).  The
   front end records one of the two for every such op; Undecided, the
   default, on a gc_ref result is a verifier error, and the lowerings
   assert it never reaches them. *)
TYPE BarrierDecision = { Undecided, None, Read };
CONST Decided = ARRAY BOOLEAN OF BarrierDecision {
  BarrierDecision.None, BarrierDecision.Read };
  (* Decided[needsBarrier]: the decision for a front-end predicate's answer *)

TYPE AtomicRMWOp = { Xchg, Add, Sub, And, Or, Xor };

PROCEDURE InsnOp(i: Insn): Op;
PROCEDURE InsnResult(i: Insn): Value;        (* NIL if Void-typed *)
PROCEDURE ValueDefInsn(v: Value): Insn;      (* defining insn for InsnResult
   values (survives RetypeValue); NIL for params/consts/globals.  Used by the
   verifier's read-barrier audit to walk address provenance. *)
PROCEDURE InsnOperandCount(i: Insn): INTEGER;
PROCEDURE InsnOperand(i: Insn;  k: INTEGER): Value;

(* Some opcodes carry extra data that isn't an SSA operand: *)
PROCEDURE InsnCmpPred(i: Insn): CmpPred;     (* ICmp only *)
PROCEDURE InsnFCmpPred(i: Insn): FCmpPred;   (* FCmp only *)
PROCEDURE InsnBrTarget(i: Insn;  k: INTEGER): Block;
                                             (* k=0 for Br, k∈{0,1} for CondBr *)
PROCEDURE InsnBrArgCount(i: Insn;  k: INTEGER): INTEGER;
PROCEDURE InsnBrArg(i: Insn;  k, j: INTEGER): Value;
PROCEDURE InsnCallee(i: Insn): Proc;         (* Call only *)
PROCEDURE InsnTargetType(i: Insn): T;        (* Alloca, New, Narrow, Istype, AtomicLoad/RMW/CmpXchg *)
PROCEDURE InsnSelector(i: Insn): TEXT;       (* method: the method's name *)
PROCEDURE InsnExtractIdx(i: Insn): INTEGER;  (* ExtractValue: field index *)
PROCEDURE InsnIsCleanup(i: Insn): BOOLEAN;   (* LandingPad: TRUE=cleanup, FALSE=catch *)

PROCEDURE MarkCopy(alloca: Value);
(* alloca (a BuildAlloca result) holds a copy of the value of a designator
   that has no address (an array packed at a bit offset in a record), made
   to read from.  A store to an address derived from it would be lost, so
   the verifier rejects one.  Mark it after the store that fills it. *)
PROCEDURE InsnIsCopy(i: Insn): BOOLEAN;      (* Alloca: marked by MarkCopy *)
PROCEDURE InsnMemOrder(i: Insn): MemOrder;   (* Atomic ops *)
PROCEDURE InsnMemOrder2(i: Insn): MemOrder;  (* AtomicCmpXchg failure ordering *)
PROCEDURE InsnAtomicOp(i: Insn): AtomicRMWOp; (* AtomicRMW op code *)
PROCEDURE InsnAtomicBarrier(i: Insn): BarrierDecision;
(* AtomicLoad, AtomicRMW: the front end's read-barrier decision (D30) for
   the traced reference read, the result (BarrierDecision).  The lowerings
   carry out Read and decide nothing. *)

(*---------------------------------------------------------------- Builders *)

PROCEDURE BuildIAdd(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildISub(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIMul(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIDiv(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIMod(b: Block;  name: TEXT;  x, y: Value): Value;

(* `iadd.ovf x, y` (op IAddOvf, ISubOvf or IMulOvf): x op y, faulting with
   code at line if the signed operation overflows (-OverflowChk). *)
PROCEDURE BuildCheckedArith(b: Block;  name: TEXT;  op: Op;  x, y: Value;
                            code, line: INTEGER): Value;

(* `iadd.overflows x, y` (op IAddOverflows, ISubOverflows or
   IMulOverflows): i1, whether the signed operation overflows. *)
PROCEDURE BuildOverflows(b: Block;  name: TEXT;  op: Op;  x, y: Value): Value;
PROCEDURE BuildIAnd(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIOr (b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIXor(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIShl(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildILShr(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIAShr(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIUDiv(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIUMod(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIRotL(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildIRotR(b: Block; name: TEXT;  x, y: Value): Value;
PROCEDURE BuildSelect(b: Block; name: TEXT;  cond, ifTrue, ifFalse: Value): Value;
PROCEDURE BuildICmp(b: Block;  name: TEXT;  pred: CmpPred;  x, y: Value): Value;

PROCEDURE BuildFAdd(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildFSub(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildFMul(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildFDiv(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildFNeg(b: Block;  name: TEXT;  x: Value): Value;
PROCEDURE BuildFCmp(b: Block;  name: TEXT;  pred: FCmpPred;  x, y: Value): Value;

PROCEDURE BuildAtomicFence(b: Block; order: MemOrder);
(* barrier: the front end's decision (Expr.LoadNeedsBarrier, D30) whether
   the result, a gc_ref read from global, heap or indirect storage, gets the
   read barrier; see BarrierDecision and InsnAtomicBarrier.  Read only for
   a gc_ref result, and for AtomicRMW only with op Xchg.  container: the heap
   object that holds *ptr, for a traced store's write barrier (NIL for
   none). *)
PROCEDURE BuildAtomicLoad(b: Block; name: TEXT; elemType: T; ptr: Value;
                          order: MemOrder;
                          barrier := BarrierDecision.Undecided): Value;
PROCEDURE BuildAtomicStore(b: Block; value: Value; ptr: Value; order: MemOrder;
                            container: Value := NIL);
PROCEDURE BuildAtomicRMW(b: Block; name: TEXT; op: AtomicRMWOp; ptr: Value;
                          val: Value; order: MemOrder;
                          container: Value := NIL;
                          barrier := BarrierDecision.Undecided): Value;
PROCEDURE BuildAtomicCmpXchg(b: Block; name: TEXT; elemType: T; varPtr: Value;
                              expectedPtr: Value; desired: Value;
                              succOrder: MemOrder; failOrder: MemOrder;
                              container: Value := NIL): Value;

(* Type-converting casts — result type is supplied explicitly. *)
PROCEDURE BuildSIToFP (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildFPToSI (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildFPExt  (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildFPTrunc(b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildZExt       (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildSExt       (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
PROCEDURE BuildINarrow    (b: Block;  name: TEXT;  x: Value;  dstType: T): Value;
(* Float rounding — result type = input type; lower to llvm.floor/ceil/roundeven *)
PROCEDURE BuildFPFloor    (b: Block;  name: TEXT;  x: Value): Value;
PROCEDURE BuildFPCeil     (b: Block;  name: TEXT;  x: Value): Value;
PROCEDURE BuildFPRound    (b: Block;  name: TEXT;  x: Value): Value;
PROCEDURE BuildFPAbs      (b: Block;  name: TEXT;  x: Value): Value;

PROCEDURE BuildLoad (b: Block;  name: TEXT;  type: T;  addr: Value): Value;
PROCEDURE BuildUnbarrieredLoad (b: Block;  name: TEXT;  type: T;  addr: Value)
  : Value;
(* A load of the traced reference of type `type' (a gc_ref) that the front
   end decided needs no read barrier (D30: Expr.LoadNeedsBarrier): a plain
   load that records the decision, for AuditReadBarriers and the printer.
   Where the front end decides a barrier is needed, it builds BuildGcLoad. *)
PROCEDURE BuildStore(b: Block;  value: Value;  addr: Value);

PROCEDURE BuildBr(b: Block;  target: Block;
                  READONLY args: ARRAY OF Value);
(* Which way a branch usually goes, where its builder knows.  The lowerings
   pass it on, so that the usual way falls through and the other's code is
   out of line. *)
TYPE Usual = {Unknown, True, False};

PROCEDURE BuildCondBr(b: Block;  cond: Value;
                      ifTrue: Block;   READONLY trueArgs:  ARRAY OF Value;
                      ifFalse: Block;  READONLY falseArgs: ARRAY OF Value;
                      usual := Usual.Unknown);
PROCEDURE InsnUsual(i: Insn): Usual;

PROCEDURE BuildRet(b: Block;  value: Value);  (* pass NIL for void return *)
PROCEDURE BuildUnreachable(b: Block);

PROCEDURE BuildCall(b: Block;  name: TEXT;  callee: Proc;
                    READONLY args: ARRAY OF Value): Value;

(*-------------------------------------------------- Object / RTTI builders *)

PROCEDURE BuildAlloca(b: Block;  name: TEXT;  type: T): Value;

(* Dynamic stack alloc: alloca i8, i64 byteCount.  Returns ptr void.
   Used for runtime-sized copies of open-array VALUE formals. *)
PROCEDURE BuildAllocaDyn(b: Block;  name: TEXT;  byteCount: Value): Value;

                                             (* result: ptr type *)
(* Change an existing alloca's element count (for frame-size fixup).
   count >= 1; when count > 1 emits "alloca T, i64 count". *)
PROCEDURE AllocaSetCount(v: Value;  count: INTEGER);

PROCEDURE BuildGcLoad(b: Block;  name: TEXT;  slot: Value): Value;
                                             (* slot must have type gc_slot T *)
(* Store a traced reference into a gc_slot.
   container: the heap object that owns the slot; pass NIL for module globals
   (which are GC roots and don't need a write barrier).  When non-NIL, the
   lowering emits the CM3 dirty-bit check and a conditional call to
   RTHooks__CheckStoreTraced before the actual store. *)
(* Write-barrier ONLY (no store): mark `container` (a heap object) dirty so
   the incremental/generational collector re-scans it.  Used before AGGREGATE
   copies into heap objects (memcpy/array stores), which cannot go through
   BuildGcStore's single-slot barrier+store. *)
PROCEDURE BuildGcDirty(b: Block;  container: Value);

(* Read barrier on a block copy (D30, #1388): a copy of a record or array
   from global, heap or indirect storage has just stored traced references
   at dst (a ptr); give each of them the read barrier, as gc.load does for
   one.  The front end decides where it is needed (Expr.CopyNeedsBarrier)
   and places it after the copy.  'map' is the garbage collector's map of
   one element (TipeMap, refs only), and the block holds 'n' elements
   (an integer Value; NIL means 1), 'stride' bytes apart.  The lowerings
   call RTHooks.CheckLoadTracedBlock (dst, map, n, stride). *)
PROCEDURE BuildGcLoadBlock(b: Block;  dst: Value;  n: Value;
                           map: GcMapBytes;  stride: INTEGER);

PROCEDURE BuildGcStore(b: Block;  slot: Value;  value: Value;
                        container: Value := NIL);


(* `array.elem_addr arr, idx` — pointer arithmetic on a fixed array.
   arr must be ptr FixedArray (i.e. an alloca or by-ref).
   Result: ptr (element type). *)
PROCEDURE BuildArrayElemAddr(b: Block;  name: TEXT;
                             arr: Value;  idx: Value): Value;

(* `field.addr base, +off, uid.name#index` (O25) is the address of a field
   of a record or object: the field index (counting from 0 in its type's
   own fields) named fieldName of the record or object type whose GlobalUID
   is uid, off bytes from base.  in says what base is: the record, the
   object, or (ObjectData) the region of the fields an object type adds to
   an opaque supertype, whose place in the object is known only at run time
   (the object plus its typecell's dataOffset).  fieldT is the field's MSIR
   type, or NIL if it has none.  The lowerings compute base + off, as for
   ptr.add; the field's identity is there for alias information and for
   C's member access.  The instruction's result is a ptr, as ptr.add's is;
   the value returned is typed ptr (fieldT) when fieldT is not NIL. *)
TYPE FieldIn = {Record, Object, ObjectData};
PROCEDURE BuildFieldAddr(b: Block;  name: TEXT;  base: Value;  off: INTEGER;
                         in: FieldIn;  uid, index: INTEGER;  fieldName: TEXT;
                         fieldT: T): Value;
PROCEDURE InsnFieldIn(i: Insn): FieldIn;
PROCEDURE InsnFieldIndex(i: Insn): INTEGER;
PROCEDURE InsnFieldName(i: Insn): TEXT;
(* and InsnTypeUid (uid), InsnExtractIdx (off), InsnTargetType (fieldT) *)

(* The slot an address reaches (O25): what kind of value it holds, for the
   back ends' alias information.  Set on a field.addr, array.elem_addr or
   openarray.elem_addr's result; None (the default) says nothing.  AnyRef:
   a reference, of a type that names no class of its own; Ref: a
   reference of the type whose GlobalUID is uid.  Slots of different
   reference types never hold the same memory, and a reference type's
   class depends on the type alone, the same in every module.  A slot of
   a type parameter's type, in code compiled once for every instance (not
   yet in MSIR), would be AnyRef.  For a field.addr the class is the
   field's type's whatever the module puns; the container's pun decides
   whether the field promises anything (ModuleIsPunned). *)
TYPE SlotKind = {None, AnyRef, Ref};
PROCEDURE SetAddrSlot(addr: Value;  kind: SlotKind;  uid: INTEGER);
PROCEDURE InsnSlotKind(i: Insn): SlotKind;
PROCEDURE InsnSlotUid(i: Insn): INTEGER;

(* Allocation (D34).  `new cell` allocates a reference or object of the
   type whose typecell is cell, by kind; the result has type t.  The
   lowerings call the module's allocator hook (an RTHooks.New proc); the typecell's
   initProc applies field defaults, as in the C backend.  uid is the type's
   GlobalUID, for reading the IR. *)
TYPE AllocKind = {TracedRef, UntracedRef, TracedObj, UntracedObj,
                  TracedArray, UntracedArray};
PROCEDURE BuildNew(b: Block;  name: TEXT;  cell: Value;  kind: AllocKind;
                   uid: INTEGER;  t: T): Value;
PROCEDURE InsnAllocKind(i: Insn): AllocKind;

(* `method obj, +off` (D36) is the procedure in the method suite of the
   object obj at byte offset off: the method-suite pointer is obj's first
   word.  With a holder typecell (`method obj, cell, +off`), the suite
   offset is cell's OTC_methodOffset plus off, for a method declared under
   an opaque supertype, whose offset is known only at run time.  The result
   is a ptr; the call is an ordinary call_indirect with obj first.  selector
   names the method, for reading the IR; uid is the GlobalUID of obj's
   static type, for analyses (the possible targets are its subtypes'
   overrides).  MSIRRuntime expands it into the
   loads; a pass that knows obj's exact type can replace it by the
   procedure (devirtualisation). *)
PROCEDURE BuildMethod(b: Block;  name: TEXT;  obj, holder: Value;
                      off: INTEGER;  selector: TEXT;  uid: INTEGER): Value;
PROCEDURE InsnMethodOffset(i: Insn): INTEGER;

(* Type tests (D33).  `istype v, cell` is TRUE if the reference v is of
   the type whose typecell is cell; `narrow v, cell` is v at type t, and
   faults with code (NarrowFailed) at line unless v is of the type.  NIL is of every reference type.
   Exact: a REF type, tested by its typecode (a tagged v has REFANY's).
   Subtype: an object or opaque type, tested by the typecode first, then by
   RTHooks.CheckIsType (the module's type-test hook).  Null: the type NULL,
   only NIL; cell is NIL.  uid is the type's Type.GlobalUID, for reading
   the IR.  MSIRRuntime expands both before lowering. *)
TYPE TypeTest = {Exact, Subtype, Null};
PROCEDURE BuildIstype(b: Block;  name: TEXT;  v, cell: Value;
                      test: TypeTest;  uid: INTEGER): Value;
PROCEDURE BuildNarrow(b: Block;  name: TEXT;  v, cell: Value;
                      test: TypeTest;  uid, code, line: INTEGER;  t: T): Value;
PROCEDURE InsnTypeTest(i: Insn): TypeTest;
PROCEDURE InsnTypeUid(i: Insn): INTEGER;

(* TYPECASE is a structured terminator op.  Each clause names a target type
   (or ELSE) and a parameterized block.  ELSE is mandatory at MSIR level.
   uid  = Type.GlobalUID (32-bit hash of the 64-bit FP) used to build the
          RTHooks__ScanTypecase type table; 0 for the ELSE terminator.
   targetType = MSIR type of the narrowed value (NIL if isElse). *)
TYPE TypecaseClause = RECORD
  isElse:     BOOLEAN;
  uid:        INTEGER;  (* M3 type UID; 0 for ELSE *)
  targetType: T;        (* NIL if isElse *)
  block:      Block;
END;

PROCEDURE BuildTypecase(b: Block;  value: Value;
                        clauses: REF ARRAY OF TypecaseClause);

PROCEDURE InsnTypecaseClauseCount(i: Insn): INTEGER;
PROCEDURE InsnTypecaseClause(i: Insn;  k: INTEGER): TypecaseClause;

(* CASE is a structured terminator op: a branch on an integer value to the
   block of the case whose range [lo..hi] holds it, or to the default block
   when none does.  The cases are in increasing order of lo and do not
   overlap; they are the CASE's labels as written, adjacent ranges with the
   same block not merged, so a lowering can decide as the CG walk's
   CaseStmt.ShouldBeIndexed does.  line is the label's source line, where
   a chain of compares tests it.  selMin and selMax are the selector's
   static bounds (Expr.GetBounds), so a lowering need not test what the
   type rules out.  None of the blocks takes parameters.  MSIRToM3CG
   lowers it to a jump table (case_jump) or a chain of compares, as the CG
   walk would; MSIRToLLVM to LLVM's switch, which chooses for itself. *)
TYPE CaseLabel = RECORD
  lo, hi: INTEGER;
  block:  Block;
  line:   INTEGER;
END;

PROCEDURE BuildCase(b: Block;  value: Value;  selMin, selMax: INTEGER;
                    default: Block;  cases: REF ARRAY OF CaseLabel);

PROCEDURE InsnCaseDefault(i: Insn): Block;
PROCEDURE InsnCaseLabelCount(i: Insn): INTEGER;
PROCEDURE InsnCaseLabel(i: Insn;  k: INTEGER): CaseLabel;
PROCEDURE InsnCaseBounds(i: Insn;  VAR selMin, selMax: INTEGER);

(*--------------------------------------------------- EH builders / control *)

(* `invoke` is `call` that can unwind.  normalBlock is the block entered
   on normal return; unwindBlock is the landingpad block entered on exception.
   Both blocks must belong to the same proc as b. *)
PROCEDURE BuildInvoke(b: Block;  name: TEXT;  callee: Proc;
                      READONLY args: ARRAY OF Value;
                      normalBlock: Block;  unwindBlock: Block): Value;

(* `landingpad` begins the exception-handling preamble of an unwind block.
   Must be the first instruction in the block.
   isCleanup = TRUE  → `cleanup` clause (for TRY/FINALLY)
   isCleanup = FALSE → `catch ptr @_ZTI6_M3Exc` (for TRY/EXCEPT)
   Result type: TLandingPad() = { ptr, i32 }. *)
PROCEDURE BuildLandingPad(b: Block;  name: TEXT;  isCleanup: BOOLEAN): Value;

(* `extractvalue` — extract field idx from a struct aggregate.
   Result type = type of field idx in aggregate's struct type. *)
PROCEDURE BuildExtractValue(b: Block;  name: TEXT;
                             aggregate: Value;  idx: INTEGER): Value;

(* `resume` — re-throw the in-flight exception.  lp must have type
   TLandingPad().  Terminator. *)
PROCEDURE BuildResume(b: Block;  lp: Value);

(* `raise exc, arg` raises the exception exc at line (terminator, D35).
   arg is NIL for an exception without an argument.  For an argument
   passed by value, arg is the value (of ExcDescArgType); for one passed by
   reference, arg is the argument's address, and the lowering copies it to
   a heap box of the type ExcDescBoxCell names (the frame does not survive
   the unwinding).  MSIRRuntime expands it into RTHooks.RaiseEx (exc, arg,
   module, line). *)
PROCEDURE BuildRaise(b: Block;  exc: ExcDesc;  arg: Value;  line: INTEGER);
PROCEDURE InsnExcDesc(i: Insn): ExcDesc;     (* Raise only *)

(* `unwind_to target(args)` leaves one or more EH scopes for target, in an
   enclosing scope, running the FINALLY code of every Finally scope left
   (D8, D26).  The only way out of a scope other than ret_through_envelope
   and raising. *)
PROCEDURE BuildUnwindTo(b: Block;  target: Block;
                        READONLY args: ARRAY OF Value);

(* `ret_through_envelope v` returns from inside EH scopes, running the
   FINALLY code of every Finally scope left (D8, D26). *)
PROCEDURE BuildRetThroughEnvelope(b: Block;  value: Value);

(* `end_finally` ends FINALLY code (in a FinallyCode scope), resuming the
   outcome that entered it: the exit continues, the RETURN returns, or the
   exception is re-raised (D26).  Terminator. *)
PROCEDURE BuildEndFinally(b: Block);

(* `handler.activation` is the activation record (RT0.RaiseActivation, as an
   address) of the exception being handled by the nearest enclosing Handler
   or FinallyCode scope: for FINALLY code, the exception that entered it,
   or NIL if it was entered otherwise (normal completion, EXIT, RETURN).
   Valid only in blocks with such a scope (Compiler.ThisException). *)
PROCEDURE BuildHandlerActivation(b: Block;  name: TEXT): Value;

(*-------------------------------------------------- rewriting (passes) *)

(* Primitives for passes that rewrite a procedure in place (MSIREH).
   BlockTakeInsns empties b and returns its instructions in order;
   BlockAppendInsn appends an existing instruction (one taken from a block)
   to b.  InsnMakeInvoke turns a call or call_indirect into an invoke with
   the given successors.  ProcClearScopes puts every block back in the
   root scope and forgets the others. *)
PROCEDURE BlockTakeInsns(b: Block): REF ARRAY OF Insn;
PROCEDURE BlockAppendInsn(b: Block;  i: Insn);
PROCEDURE InsnMakeInvoke(i: Insn;  normal, unwind: Block);
(* Turn i, whose result has v's type, into a copy of v (a no-op convert). *)
PROCEDURE InsnMakeCopy(i: Insn;  v: Value);
(* Take the read barrier off i, a gc.load or an atomic read that has one:
   a gc.load becomes a load, and both record that no barrier is needed. *)
PROCEDURE InsnDropReadBarrier(i: Insn);
(* Does i give the traced reference it reads the read barrier? *)
PROCEDURE InsnHasReadBarrier(i: Insn): BOOLEAN;
(* A load whose value is tested and then used, or a store or a call of memcpy
   or memmove that copies such a value: a lowering must see that the test and
   the use have one value, not one loaded twice (MSIROnce, which sets it). *)
PROCEDURE InsnSetOnce(i: Insn);
PROCEDURE InsnOnce(i: Insn): BOOLEAN;
PROCEDURE ProcClearScopes(p: Proc);
(* Turn b's parameters into loads from slots[k] at the head of b, for
   lowerings that do not pass block arguments: the parameter Values become
   the loads' results, and b takes no parameters. *)
PROCEDURE BlockParamsToLoads(b: Block;  READONLY slots: ARRAY OF Value);

(* For passes that move code from one procedure into another (MSIROutline).
   ValueBlock is the block that defines v: its instruction's, or for a
   block parameter its own; NIL for a procedure's parameters, constants and
   globals.  An instruction's uses are its operands, then its branches'
   arguments (the first target's, then the second's), numbered from 0;
   InsnSetUse replaces one.  ProcRemoveBlock takes b out of p (ProcAddBlock
   puts it in another).  ProcMoveScope takes s out of from's scopes and
   appends it to to's, renumbering both (ScopeIndex); its parent, owner,
   entry and handlers are unchanged, and ScopeSetParent changes the
   parent.  ProcInheritNames makes q's fresh value names (an instruction
   built with the name "") continue after p's, so that they do not repeat
   the names of values moved from p into q. *)
PROCEDURE ValueBlock(v: Value): Block;
PROCEDURE ValueProc(v: Value): Proc;         (* Param only: its procedure *)
PROCEDURE ValueParam(v: Value): INTEGER;     (* Param only: its index *)
PROCEDURE ValueOrigin(v: Value): Value;
(* The value that v's instruction, procedure or block has as its result or
   parameter, of which v may be a RetypeValue; v itself for any other. *)
PROCEDURE ValueNote(v: Value): REFANY;
PROCEDURE SetValueNote(v: Value;  note: REFANY);
(* What a pass notes of v, for itself; NIL at first. *)
PROCEDURE InsnUseCount(i: Insn): INTEGER;
PROCEDURE InsnUse(i: Insn;  k: INTEGER): Value;
PROCEDURE InsnSetUse(i: Insn;  k: INTEGER;  v: Value);
(* The blocks that b's last instruction may go to, one for each edge.  Not
   those an exception, or leaving a FINALLY's code, may. *)
PROCEDURE BlockTargets(b: Block): REF ARRAY OF Block;
(* Are u and v, of one kind (ConstInt, or GlobalRef or StructFieldRef), the
   same constant? *)
PROCEDURE SameConst(u, v: Value): BOOLEAN;
PROCEDURE ProcRemoveBlock(p: Proc;  b: Block);
(* Put p's blocks in a new order: order[k] is the present index of the block
   to go k-th.  The entry stays first. *)
PROCEDURE ProcOrderBlocks(p: Proc;  READONLY order: ARRAY OF INTEGER);
PROCEDURE ProcMoveScope(s: Scope;  from, to: Proc);
PROCEDURE ScopeSetParent(s, parent: Scope);
PROCEDURE ProcInheritNames(q, p: Proc);

(*-------------------------------------- Open arrays / runtime-check builders *)

(* `openarray.size oa, k` — extract size at dimension k. Result: i64.
   k must be a non-negative integer constant; the verifier will check
   0 <= k < rank when added. *)
PROCEDURE BuildOpenArraySize(b: Block;  name: TEXT;
                             oa: Value;  dim: INTEGER): Value;

(* ptr is the address of a dope that is never stored to again, and its
   contents are {data, n0, n1, ...}, the sizes constants.  The size and
   elem_addr of an open array loaded through ptr are then made of those, as
   a fixed array's are, with no op that reads the dope.  KnownDope: what was
   noted of ptr, or NIL. *)
PROCEDURE NoteDope(ptr: Value;  READONLY contents: ARRAY OF Value);
PROCEDURE KnownDope(ptr: Value): REF ARRAY OF Value;

(* `openarray.elem_addr oa, idx0[, idx1...]` — pointer arithmetic.
   Result: ptr (element type).  Number of indices must equal rank. *)
PROCEDURE BuildOpenArrayElemAddr(b: Block;  name: TEXT;
                                 oa: Value;
                                 READONLY indices: ARRAY OF Value): Value;


(* `subscript_check idx, bound` — faults unless idx < bound, compared
   unsigned (so a negative idx faults too); idx and bound have one type. *)
PROCEDURE BuildSubscriptCheck(b: Block;  idx, bound: Value;
                              code, line: INTEGER);

(* `shape_check n, m` — faults unless dimension counts n and m (one
   integer type) are equal, as when an open array meets a fixed one. *)
PROCEDURE BuildShapeCheck(b: Block;  n, m: Value;  code, line: INTEGER);

(* `fault code` — the runtime error code (M3CG.RuntimeError) at line,
   statically inevitable; terminates b. *)
PROCEDURE BuildFault(b: Block;  code, line: INTEGER);

(* `cov_count table, off` — adds 1 to the integer at byte offset off of the
   unit's coverage table (a ptr to it), which counts a line or a procedure
   of a unit compiled with -Z (D38).  MSIRRuntime.Expand makes it a load,
   an add and a store.  InsnCheckCode gives off. *)
PROCEDURE BuildCovCount(b: Block;  table: Value;  off: INTEGER);

(* `cov_register table` — RTHooks.RegisterCoverage (table), which reports
   the table's counts at exit; in the unit's initialization (D38). *)
PROCEDURE BuildCovRegister(b: Block;  table: Value);

(* `nil_check ref` — raises if ref is nil.  need: what the check needs to
   be sure of that.  Always: a test.  Deref: ref is dereferenced, and an
   access that follows faults by itself if ref is nil; the test is needed
   only if none is sure to be made.  Access: as Deref, but if no access
   follows there is no error (an address that a LOOPHOLE made a reference,
   whose dereference only passes it on).  MSIRNil.Resolve removes those that
   need no test, for all the lowerings, which test every one left. *)
TYPE NilNeed = {Always, Deref, Access};
PROCEDURE BuildNilCheck(b: Block;  ref: Value;  code, line: INTEGER;
                        need := NilNeed.Always);
PROCEDURE InsnNilNeed(i: Insn): NilNeed;

(* `range_check value, lo, hi` — faults if value not in [lo..hi],
   compared unsigned if `unsigned`.  lo and hi have value's type and are
   typically constants; a one-sided check passes the type's extreme for
   the other bound, which the expansion omits. *)
PROCEDURE BuildRangeCheck(b: Block;  value, lo, hi: Value;
                          code, line: INTEGER;  unsigned := FALSE);

(*--------------------------------------------- Conversion / set builders *)

(* `convert value to targetType` — pure representation change (truncate,
   widen, bit copy, pointer to word, type-system narrowing, etc.). m3front
   emits a preceding range_check or other guard when narrowing semantics
   demand it.  Between integers (decided, Tony, 2026-12-19): to a wider
   type, the value is extended by the SOURCE type's signedness, i1 and the
   unsigned kinds (W8 .. W64, Enum, an odd width TI made) by zero, the
   signed kinds (IsSignedInt: I8 .. I64, an odd width TIS made) by sign; to
   a narrower one it is truncated; to one of the same width its bits are
   kept.  An integer narrower than an address converts to one extended by
   the same rule (Tony, 2026-12-20).  ZExt and SExt state the extension
   explicitly. *)
PROCEDURE BuildConvert(b: Block;  name: TEXT;
                       value: Value;  targetType: T): Value;

(* Set intrinsics (D19).  m3front uses them for sets wider than a word,
   whose type is an integer iN (bit i is element FIRST + i).  An element
   operand is a bit index of the target's INTEGER width (Target.Integer.size,
   as M3CG's set operations take), already biased by FIRST and checked by the
   front end: 0 <= i < N.  A set_range is empty when lo > hi; otherwise
   0 <= lo <= hi < N. *)
PROCEDURE BuildSetUnion     (b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildSetIntersect (b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildSetDifference(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildSetSymDifference(b: Block;  name: TEXT;  x, y: Value): Value;
PROCEDURE BuildSetMember    (b: Block;  name: TEXT;
                             set: Value;  elt: Value): Value;
                             (* result: i1 *)
PROCEDURE BuildSetSingleton (b: Block;  name: TEXT;  t: T;  elt: Value): Value;
                             (* {elt}, of set type t *)
PROCEDURE BuildSetRange     (b: Block;  name: TEXT;  t: T;  lo, hi: Value): Value;
                             (* {lo..hi}, of set type t *)

(*----------------------------------------------- indirect dispatch *)

(* Advance a pointer by idx BYTES: `getelementptr i8, ptr %base, i64 idx`.
   General byte-offset GEP; result type = same as base.
   Used for vtable slot indexing (pass idx = method_slot * sizeof(ptr))
   and for heap object field access (pass idx = total byte offset). *)
PROCEDURE BuildPtrAdd(b: Block;  name: TEXT;  base: Value;  idx: INTEGER): Value;

(* ADDRESS + INTEGER: base plus a run-time byte offset; result type = same
   as base.  Used for ADDRESS arithmetic (+, -, INC/DEC on ADDRESS).  Lowers
   to getelementptr inbounds i8, ptr %base, i64 %offset. *)
PROCEDURE BuildPtrAddDyn(b: Block;  name: TEXT;  base, offset: Value): Value;

(* Call through a function-pointer value.  fn must have ptr type.
   rtype is the MSIR return type (NIL for void).  Like BuildCall but the
   callee is a runtime value rather than a statically known Proc. *)
PROCEDURE BuildCallIndirect(b: Block;  name: TEXT;  fn: Value;  rtype: T;
                             READONLY args: ARRAY OF Value;
                             cc := CallingConvention.M3;
                             modes: REF ARRAY OF ParamMode := NIL): Value;
(* modes, if given, is the mode of each of args, as a direct call has its
   callee's parameters' (ByValue if NIL): it says which argument is a
   Result pointer and which are Copied. *)

(* The mode of argument k (0 = the first after the function pointer) of
   an indirect call; ByValue if its builder gave none. *)
PROCEDURE InsnArgMode(i: Insn;  k: INTEGER): ParamMode;

(* The calling convention of an indirect call's callee (B58): a procedure
   variable of a <*WINAPI*> type is called __stdcall on 32-bit Windows. *)
PROCEDURE InsnCallConv(i: Insn): CallingConvention;


(*------------------------------------------------- heap-array builders *)

(* `openarray.new cell, n0, n1, ...` allocates a REF to an open array
   (D34) with the given dimension sizes (integers), traced or not, of the
   type whose typecell is cell; the result has type t.  The lowerings pass
   the sizes in an open-array shape (M3RT.OA_) to RTHooks.NewTracedArray
   or NewUntracedArray. *)
PROCEDURE BuildOpenArrayNew(b: Block;  name: TEXT;  cell: Value;
                            traced: BOOLEAN;  uid: INTEGER;
                            READONLY sizes: ARRAY OF Value;  t: T): Value;


END MSIR.
