(* MSIRBuilder -- the front end's cursor for building MSIR: the
   counterpart of the CG interface for the MSIR walk.

   Per-procedure state: the current procedure, block and EH scope (D26),
   and the context the variables' local bindings (Var: an alloca, a
   parameter, a WITH alias, a bit location or a capture) count in.
   BeginProc, BeginModuleInit and the closure-shim builder start it;
   EndProc ends it.  A nested BeginProc, and BeginHelperProc (typecell init
   procedures), save the outer context and their end restores it, with the
   bindings the inner one replaced.

   Per-unit state: the unit's procedures (definitions and the stubs of
   ImportProc) for BeginProc's names, the closure shims, the memcpy,
   memset and memcmp stubs and the constant-array counter.  BeginModule
   resets it, and MSIRType's (MSIRType.Reset); MSIREmit.BeginUnit calls
   BeginModule.  A variable's Var (Variable.T's cg_var) and a procedure's
   MSIR.Proc (Procedure.T's cg_proc) are the nodes', as master's CG.Var
   and CG.Proc; Variable.Reset and Procedure.Reset drop them with the
   unit.

   Procedure, Module and Variable open and close bodies and register slots
   through it; expression and statement nodes take the current block, make
   blocks, emit calls and the runtime ops (D32-D36), and read and write
   variables and bit fields.

   Invariants callers must respect:
   (a) Take the block from CurrentBlock (), which never returns a
       terminated block; do not keep a block across a call that may branch.
   (b) Test InProc () before emitting.  Abandon is final: it marks the
       module incomplete, which in MSIRObj mode is a compile error.
   (c) The builder builds IR (D23): as master's CG, it imports no
       front-end node module (no Value, Expr or Type module).  Front-end
       policy (barriers, D30; check placement; layout) and every fact
       about a Modula-3 type are the caller's, passed in as MSIR-level
       facts: an MSIR.T, a GlobalUID, a GC map (MSIRType.BlockMap), the
       value packed bits are (MSIRBitLoc.Bits), a capture's record
       (Capture), an exception's descriptor (Exceptionz.Desc).
   (d) The builder holds the nodes' handles (Var, MSIR.Proc) and the
       bindings it makes in them, but reads no node. *)

INTERFACE MSIRBuilder;

IMPORT MSIR, MSIRBitLoc, MSIRType, MSIRWhole, Target;

(* BeginProc: create a fresh MSIR.Proc with the given name and signature,
   or fill in the bodyless stub of that name (ImportProc).
   The procedure's formals and locals are bound by their declarations
   (Procedure.DeferDeclaration), after it returns.
   Returns FALSE if the signature is outside the supported subset
   (e.g. has an unsupported parameter or result type); the caller should
   then suppress all subsequent MSIR calls for this procedure. *)
PROCEDURE BeginProc(name: TEXT;
                    resultT: MSIR.T;
                    resultDbg: MSIR.DbgT;
                    capParams: REF ARRAY OF MSIR.Param;
                    READONLY formals: ARRAY OF MSIR.Param;
                    isExternal: BOOLEAN;
                    caps: REF ARRAY OF Capture := NIL): BOOLEAN;
(* resultT is the result's type (MSIRType.TranslateResult), resultDbg its
   debug type if it goes through the hidden Result parameter, formals the
   formals' parameters (MSIRType.Params).  When caps is non-NIL (nested
   proc): lambda-lift by generating one param per captured variable,
   capParams (CaptureParams (caps)), instead of a single %__env frame
   pointer, and bind each capture to its parameter.  Call sites get the
   same list from Procedure.CapturesMSIR to build the capture args. *)

(* A capture of a nested procedure (Procedure.CapturesMSIR): its variable,
   whether it is written (passed by reference), the MSIR type of its
   storage (NIL if none), its value's ZType if it is a read-only scalar
   passed by value (else NIL), its parameter's name, and, for BeginProc,
   the variable's debug type. *)
TYPE
  Capture = RECORD
    var:     Var;
    written: BOOLEAN;
    storage: MSIR.T;
    value:   MSIR.T;
    name:    TEXT;
    dbg:     MSIR.DbgT := NIL;
  END;

PROCEDURE CaptureParams(caps: REF ARRAY OF Capture): REF ARRAY OF MSIR.Param;
(* The capture parameters of a nested procedure with the captures caps,
   for BeginProc. *)

PROCEDURE IsScalarType(mt: MSIR.T): BOOLEAN;
(* TRUE if a read-only capture of storage type mt passes by value. *)

(*------------------------------------------------------------------ Variables *)

(* A variable's binding, as master's CG.Var: Variable.T's cg_var, made by
   NewVar once per unit.  It has a local binding in the procedure context
   it was bound in (BindSlot, BindAddr, BindBitField, a nested procedure's
   capture), and a global one (BindGlobal, BindGlobalStruct, BindImport).
   name is the variable's, for an abandon. *)
TYPE Var <: REFANY;
PROCEDURE NewVar(name: TEXT): Var;

(* v's current SSA value.
   For formals: returns the MSIR Param value directly.
   For locals:  emits a Load from the variable's alloca and returns
                the loaded value.
   An ordinal is loaded at its storage width, which Variable.Load widens.
   A traced reference is loaded with no read barrier: the expression that
   reads a global or indirect variable decides one, as master's Prep does,
   and loads it through LoadAddr and LoadTracedRef.
   Returns NIL if not bound; callers should treat NIL as Abandon. *)
PROCEDURE Load(v: Var): MSIR.Value;

(* Load the record or array value of MSIR type ty stored at addr, as the
   front end decided (Expr.CopyNeedsBarrier, #1388): with the barrier (map,
   its traced references, not NIL: MSIRType.LoadBarrier), the bytes of the
   block are copied into a frame temporary, gc.load_block is applied to the
   temporary, and the value is loaded from it, so whatever consumes the
   value holds only barriered references; without, a plain load.  Decides
   nothing itself. *)
PROCEDURE LoadBlock(addr: MSIR.Value;  ty: MSIR.T;  map: MSIR.GcMapBytes;
                    bytes: INTEGER): MSIR.Value;

(* Load the aggregate of MSIR type ty at addr for a copy whose block read
   barrier the caller applies to the destination after the store
   (EmitLoadBlock): a load that records the front end's decision. *)
PROCEDURE LoadCopied(addr: MSIR.Value;  ty: MSIR.T): MSIR.Value;

(* Load the traced reference of MSIR type refT (a gc_ref) stored at addr, in
   the current block, as the front end decided (D30: Expr.LoadNeedsBarrier):
   gc.load if barrier, else a plain load that records the decision
   (MSIR.BuildUnbarrieredLoad).  Decides nothing itself. *)
PROCEDURE LoadTracedRef(addr: MSIR.Value;  refT: MSIR.T;
                        barrier: BOOLEAN): MSIR.Value;

(* v's alloca address (for store targets).
   Returns NIL for formals (cannot store to by-value formal in v0)
   and for unbound variables. *)
PROCEDURE LoadAddr(v: Var): MSIR.Value;

(* Bind v to an existing address (no alloca emitted).
   Load(v) will emit a load through addr; LoadAddr(v) returns addr.
   Used for WITH designator variables, where addr is the target's address. *)
PROCEDURE BindAddr(v: Var; addr: MSIR.Value; elemType: MSIR.T;
                   container: MSIR.Value := NIL);
(* container: for a WITH alias over a heap designator, the containing heap
   object (the designator's Expr.HeapLValue container); Container
   returns it, so stores through the alias carry the write barrier. *)

(* Bind a local variable or formal v to its slot val, of the narrow MType
   storageType; a read widens it to wideType (ZType), by SExt if
   signedWiden, else by ZExt (Variable.BindSlot computes them). *)
PROCEDURE BindSlot(v: Var;  val: MSIR.Value;  storageType, wideType: MSIR.T;
                   signedWiden: BOOLEAN);

(* Has v a local binding in the current procedure context? *)
PROCEDURE IsBound(v: Var): BOOLEAN;

(* Bind a WITH alias over a designator with no byte address (`WITH s =
   rec.bitf`, `WITH e = packed[i]`) to its bit location, whose base was
   evaluated once at WITH entry.  BitLoc gives the location, which
   Variable.Load reads through ExtractBitLoc, and writes go through;
   Load(v) abandons and LoadAddr(v) returns NIL.
   Matches the C backend's by-reference alias (writes reach the field). *)
PROCEDURE BindBitField(v: Var; READONLY loc: MSIRBitLoc.T;
                       captured := FALSE);
(* Bind the WITH alias v to the bit location loc.  If captured (a nested
   procedure uses v), also store loc's base and idx in a view slot, whose
   address the nested procedure receives as v's capture (B50). *)
PROCEDURE IsBitField(v: Var): BOOLEAN;
PROCEDURE BitLoc(v: Var; VAR loc: MSIRBitLoc.T): BOOLEAN;
(* TRUE, with v's location in loc, if v is bound by BindBitField. *)

(* Is v a bit-field WITH alias that nested procedures capture through a
   view (B50)? *)
PROCEDURE CapturedBitField(v: Var): BOOLEAN;

(* EndProc finalizes the current proc. If unsupported was ever
   asserted, the proc is dropped; otherwise it is appended to the
   current MSIREmit module. *)
PROCEDURE EndProc();

(* Mark the in-progress proc unsupported. EndProc will drop it. *)
PROCEDURE Abandon(reason: TEXT);

(* A context for a generated helper proc (a typecell's init proc), so
   Expr.Compile works inside it.  BeginHelperProc saves the whole
   current context (proc, block, EH scope, abandoned flag, variable map) and
   starts a fresh one in p at entry; EndHelperProc restores the saved one.
   The proc and entry block must be pre-built with the raw MSIR API. *)
PROCEDURE BeginHelperProc(p: MSIR.Proc;  entry: MSIR.Block);
PROCEDURE EndHelperProc();

(* Are we currently inside a BeginProc/EndProc bracket and still
   supported? Body translators check this gate before doing anything. *)
PROCEDURE InProc(): BOOLEAN;

(* Has the current procedure been abandoned?  An abandon is final: the
   module is marked incomplete (see Abandon), so there is no clearing it. *)
PROCEDURE IsAbandoned(): BOOLEAN;

(* The heap object holding the designator a WITH alias v is bound to (see
   BindAddr), which a store through v must dirty; NIL if none. *)
PROCEDURE Container(v: Var): MSIR.Value;

(* Accessors for body translators. NIL outside a supported in-progress proc. *)
PROCEDURE CurrentProc(): MSIR.Proc;
PROCEDURE CurrentBlock(): MSIR.Block;

(*-------------------------------------------------------------- Control flow *)

(* Create a new block, add it to curProc, return it.
   Does NOT switch curBlock; use SetCurrentBlock for that. *)
PROCEDURE NewBlock(label: TEXT): MSIR.Block;

(* Switch curBlock to b.  b must belong to curProc. *)
PROCEDURE SetCurrentBlock(b: MSIR.Block);

(* TRUE if curBlock has a terminator as its last instruction. *)
PROCEDURE CurrentBlockTerminated(): BOOLEAN;

(* EH scopes (D26).  New blocks go in the current scope; TryStmt,
   TryFinStmt and LockStmt switch it around a TRY's parts and restore it. *)
PROCEDURE CurrentScope(): MSIR.Scope;        (* the proc's root if none *)
PROCEDURE SetScope(s: MSIR.Scope): MSIR.Scope;  (* returns the previous *)
PROCEDURE NewScope(kind: MSIR.ScopeKind;  parent: MSIR.Scope;
                   owner: MSIR.Scope := NIL): MSIR.Scope;

(* Branch from the current block to target, with unwind_to if that leaves
   EH scopes (D8). *)
PROCEDURE EmitGoto(target: MSIR.Block;
                   READONLY args: ARRAY OF MSIR.Value);

(* Return v (NIL for none) from the current procedure: ret, or
   ret_through_envelope inside EH scopes.  Marker.EmitReturn decides
   where a RETURN goes.  A large result is stored through the hidden
   Result parameter, and the procedure returns void. *)
PROCEDURE EmitRet(v: MSIR.Value);

(* The current procedure's result type as the source has it (Void for a
   proper procedure): for a large result, the type its hidden Result
   parameter points to, not the void the procedure returns. *)
PROCEDURE ResultType(): MSIR.T;

(*-------------------------------------------------------------- Proc registry *)

(* A stub for a procedure called or named before its body is compiled, or
   compiled elsewhere, as master's Import_procedure: [result,] formals,
   with calling convention cc, a C function's if cabi.  Procedure.CGName
   makes it, once, for a Procedure.T (its cg_proc).  A definition of the
   same name, compiled later in the unit, fills it in (BeginProc). *)
PROCEDURE ImportProc(name: TEXT;  resultT: MSIR.T;
                     READONLY formals: ARRAY OF MSIR.Param;
                     cc: MSIR.CallingConvention;  cabi: BOOLEAN): MSIR.Proc;

(* TRUE if p has a compiled body (>= 1 block).  A bodyless forward stub,
   made for a call that precedes the definition, returns FALSE: capture
   pre-registration may still set the captures of the nested procedure it
   stands for, which its definition will take. *)
PROCEDURE HasBody(p: MSIR.Proc): BOOLEAN;

(* The number of the unit being compiled (BeginModule counts them), with
   which a node's cg_proc is stamped: a handle of another unit must not be
   used (Procedure.CGName asserts it). *)
PROCEDURE Unit(): INTEGER;

(* Give the procedure being compiled calling convention cc
   (MSIRType.CallConv; B58). *)
PROCEDURE SetCallConv(cc: MSIR.CallingConvention);


(*------------------------------------------------------ Exception handling *)

(* Emit a call in the current block.  Calls inside EH scopes stay plain
   calls; EH lowering (MSIREH) decides which unwind (D26).

   The call emitters make MSIR's convention for large values
   (MSIR.ParamMode): args are the explicit arguments, an aggregate value
   among them is passed by the address of a fresh temporary (an address
   is passed as it is), and a large result goes to a fresh temporary of
   its own, passed first, from which the call's value is loaded.  A C
   function's arguments and result are passed as they are. *)
PROCEDURE EmitCall(name: TEXT;  callee: MSIR.Proc;
                   READONLY args: ARRAY OF MSIR.Value): MSIR.Value;

(* Like EmitCall but dispatches through a runtime function-pointer value.
   fn is the ptr-typed callee value; rtype is the source's result type
   (NIL for void).  modes, if not NIL, are the arguments' (MSIRType.ArgModes).
   Always a call; inside a TRY the EH lowering makes it an invoke. *)
PROCEDURE EmitCallIndirect(name: TEXT;  fn: MSIR.Value;  rtype: MSIR.T;
                            READONLY args: ARRAY OF MSIR.Value;
                            cc := MSIR.CallingConvention.M3;
                            modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value;

(* If v is the value of a call with a large result, the address of the
   temporary that holds it; else NIL. *)
PROCEDURE CallResultAddr(v: MSIR.Value): MSIR.Value;


(* For <*ASSERT expr*> with a message: when faultCond is TRUE, calls
   RTHooks__AssertFailed(@<curMod>_M3_info, line, msgVal), which raises
   RuntimeError.AssertFailed carrying msgVal as info0 so the backstop prints
   `<*ASSERT*> failed: <msg>` (a `fault` only yields the generic
   `<*ASSERT*> failed.`).  msgVal is the already-compiled TEXT message value.
   No-op outside a proc or if faultCond/msgVal is NIL. *)
PROCEDURE EmitAssertFail(faultCond: MSIR.Value;  msgVal: MSIR.Value);

(* Returns a ptr to the current module's descriptor — &@<curMod>_M3_info at
   offset 0.  Callers use this to pass the module to runtime hooks (e.g.
   DebugMsg) WITHOUT importing MSIREmit directly: a direct client->MSIREmit
   import edge perturbs m3front's module-initialization order and corrupts MSIR
   emission of the first compiled unit (observed as an EndProc/BlockInsnCount
   crash on RTHooks.i3).  MSIRBuilder already imports MSIREmit, so routing
   through here is safe.  NIL if there is no current module. *)
PROCEDURE CurrentModuleInfoRef(): MSIR.Value;

(* Like EmitCall but prepends the capture arguments for a lambda-lifted nested
   proc.  caps is the callee's capture list (Procedure.CapturesMSIR).  For
   each capture, passes its value or its address, from the current (outer)
   proc's bindings.  A large result as EmitCall's. *)
PROCEDURE EmitNestedCall(name: TEXT;  callee: MSIR.Proc;
                         caps: REF ARRAY OF Capture;
                         READONLY args: ARRAY OF MSIR.Value): MSIR.Value;

(* Emit a virtual method dispatch on a CM3 object reference.
   obj:  the receiver (gc_ref void or ptr — first word is the vtable pointer)
   midx: vtable slot index (= Method.Info.offset / Target.Address.size)
   rtype: MSIR return type of the method (NIL for void)
   args:  explicit arguments (NOT including the implicit self/obj first arg)
   Prepends obj as the first argument. *)
PROCEDURE EmitMethodCall(name: TEXT;  obj: MSIR.Value;  midx: INTEGER;
                          rtype: MSIR.T;
                          READONLY args: ARRAY OF MSIR.Value;
                          selector: TEXT := NIL;  uid := 0;
                          modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value;
(* rtype is the source's result type; a large one as EmitCall's, passed
   before obj.  modes, if not NIL, are args' (ArgModes).  The lookup is a
   `method` op (D36) naming selector, with uid the GlobalUID of obj's
   static type. *)

PROCEDURE ProcIdentity(v: MSIR.Value;  VAR code, frame: MSIR.Value);
(* What a procedure value is compared by.  For a closure, code is the
   procedure's (its shim) and frame the address that stands for the
   activation the closure is of (slot 0 of its environment); for any other
   value, code is the value and frame NIL.  Two procedure values are equal
   if both are.  v may be NIL at run time, and is then its own code. *)

PROCEDURE EmitClosureCall(name: TEXT;  fn: MSIR.Value;  rtype: MSIR.T;
                           READONLY args: ARRAY OF MSIR.Value;
                           cc := MSIR.CallingConvention.M3;
                           modes: REF ARRAY OF MSIR.ParamMode := NIL): MSIR.Value;
(* Like EmitCallIndirect but emits a run-time closure test so the call
   works whether fn is a plain function pointer or a closure.  The test is
   by Target.Closure_encoding (O18): a tag bit of fn as an integer, or on
   the marker targets fn aligned, not NIL, and its first word
   M3RT.CL_marker_value.  For a closure, the closure path loads CL_frame
   (env) and CL_proc (shim) from its record and calls
   shim([result,] env, args…).  Otherwise calls fn([result,] args…)
   directly.  Used for calls through a procedure-typed formal, or a
   LOOPHOLE of one (UserProc.CouldBeClosure). *)

(* Construct a stack-allocated fat-pointer closure for a nested procedure
   value.  msirProc is its MSIR procedure (Procedure.CGName), resultT and
   formals its result's type and its formals' parameters
   (MSIRType.TranslateResult, MSIRType.Params), for its closure shim, made
   once per msirProc.  Returns a ptr-typed MSIR.Value, the closure
   record {CL_marker=-1, CL_proc=shim, CL_frame=env}'s address encoded by
   Target.Closure_encoding (plus 1, the top bit set, or as it is).  caps is its
   capture list (Procedure.CapturesMSIR); frame the frame variable of the
   scope it is declared in (its frameVar), whose address is the
   environment's first word, or NIL if it has none (NIL is that word).  Abandons and returns NIL if
   captures are unsupported. *)
PROCEDURE BuildClosureValue(msirProc: MSIR.Proc;
                            resultT: MSIR.T;
                            READONLY formals: ARRAY OF MSIR.Param;
                            caps: REF ARRAY OF Capture;
                            frame: Var): MSIR.Value;


(* The module's descriptor of an exception, as master's Declare_exception:
   the one called name if the module has it (given argType if it had
   none), else a new one, registered with the current module, with uid,
   the display name ("Module.Exc") RTException prints, its argument's type
   (NIL if none), whether that is passed by reference, and whether the
   exception is implicit.  NIL if there is no current module.
   Exceptionz.Desc computes these. *)
PROCEDURE ExcDesc (name: TEXT;  uid: INTEGER;  display: TEXT;
                   argType: MSIR.T;  argByRef, implicit: BOOLEAN): MSIR.ExcDesc;

(* The current procedure's RAISES clause is to be enforced, and excs are the
   descriptors of the exceptions it allows (MSIR.ProcSetRaises). *)
PROCEDURE SetProcRaises (READONLY excs: ARRAY OF MSIR.ExcDesc);

(* Analog of Type.LoadInfo: create a TypeLink entry in MI_type_cell_ptrs and
   emit a load of TypeLink.defn in the current block.  After RTLinker resolves
   the TypeLink, the loaded value is the TypeCell pointer.  uid is the
   type's GlobalUID; a REF type's is its revealed REF type's
   (RefType.CellUID).  A unit's own typecells are RefType.TypecellAddr
   / InitTypecell and ObjectType.InitTypecell. *)
PROCEDURE TypeLinkValueForRef      (uid: INTEGER): MSIR.Value;
PROCEDURE TypeLinkValueForRefArray (uid: INTEGER): MSIR.Value;
PROCEDURE TypeLinkValueForObject   (uid: INTEGER): MSIR.Value;

(* The TypeLink entry for the REF type whose typecell's UID is uid
   (RefType.CellUID), created on first use: its address, a module-level
   value that any procedure can load the TypeCell pointer from
   (TypeLinkValueForRef is that load, in the current block). *)
PROCEDURE TypeLinkForRef           (uid: INTEGER): MSIR.Value;

(* Record a REVEAL entry (lhs=opaque UID, rhs=revealed UID) for this module,
   a full one (T = U) or a partial one (T <: U).  Called from
   Revelation.GenList, for the module's full_rev and partial_rev arrays. *)
PROCEDURE AddRevelation (lhsUID, rhsUID: INTEGER;  partial := FALSE);

(*----------------------------------------------- Bitfield read/write helpers *)

(* The bitWidth bits at bit offset bitOff from base (bitOff MOD 8 + bitWidth
   <= 72, bitWidth <= 64), zero-extended in an integer of wordBits bits (8, 16,
   32 or 64), with no conversion to an M3 type.  bitOff is a logical bit
   number, the same on every target; the target's byte order says which of
   the bits is the value's most significant (MSIRBuilder.m3, "the byte order
   of packed bits"). *)
PROCEDURE ExtractRawBits (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                          VAR wordBits: INTEGER): MSIR.Value;

(* The first bits bits (1 .. 8) of byte, an i8 that is one of the bytes of
   a record or array value, as an integer whose low bits they are, for
   InsertBitField: byte itself if bits is 8 or the target is little-endian,
   else its top bits. *)
PROCEDURE ByteHead (byte: MSIR.Value;  bits: INTEGER): MSIR.Value;

(* Read-modify-write: store rhs into bitWidth bits at bit offset bitOff
   in the byte array at base.  Single-byte or two-byte depending on span. *)
PROCEDURE InsertBitField (base: MSIR.Value;  bitOff, bitWidth: INTEGER;
                           rhs: MSIR.Value);

(* The dynamic (runtime index) variant for packed-element arrays.  When
   eltPack divides 8 the byte holding the element is written; otherwise an
   element may cross a byte, and the whole containerBits container (a
   multiple of 8, at most 64) is.  Outside that, it abandons.  idx is the
   element index (biased to 0); base points to the ByteArrayFallback.
   (ExtractBitLoc reads one.) *)
PROCEDURE InsertBitFieldDyn  (base: MSIR.Value;  eltPack: INTEGER;
                               containerBits: INTEGER := 0;
                               idx: MSIR.Value;  rhs: MSIR.Value);

(* Read or write the designator at loc (static or packed-array element).
   InsertBitLoc abandons for a read-only location. *)
(* The representation of a floating-point value, as an integer of its
   width; and the floating-point value of type fT that the low bits of an
   integer represent.  (Through a temporary: MSIR has no cast between
   them.) *)
PROCEDURE FloatAsBits (f: MSIR.Value): MSIR.Value;
PROCEDURE BitsAsFloat (bits: MSIR.Value;  fT: MSIR.T): MSIR.Value;

PROCEDURE NarrowUnit (VAR loc: MSIRBitLoc.T);
(* loc has become the location of a part of what it located: make its unit
   the smallest that holds the part. *)

PROCEDURE Spill(v: MSIR.Value): MSIR.Value;
(* v, at the address of a fresh temporary. *)

PROCEDURE ExtractBitLoc (READONLY loc: MSIRBitLoc.T;
                         READONLY v: MSIRBitLoc.Bits): MSIR.Value;
(* ... ExtractBitLoc gives the value v that the bits are, MSIRType.BitsOf
   (loc.type), which its caller translates as it reads. *)
PROCEDURE InsertBitLoc  (READONLY loc: MSIRBitLoc.T;  rhs: MSIR.Value);

(* The width bits (64 at most) at bit position pos from base, as a 64-bit
   integer, the rest of it zero.  pos is of the target's INTEGER type and
   is not known until run time.  Only the bytes the bits lie in are read. *)
PROCEDURE ExtractRawAt (base, pos: MSIR.Value;  width: INTEGER): MSIR.Value;

(* Store the low width bits (64 at most) of rhs at bit position pos from
   base, leaving the other bits of the bytes they lie in as they are.  pos
   is of the target's INTEGER type and is not known until run time. *)
PROCEDURE InsertBitsAt (base, pos: MSIR.Value;  width: INTEGER;
                        rhs: MSIR.Value);

(* The address of the byte loc starts at (ADR of a designator that has a
   bit location).  NIL if its position is known not to be at a whole byte,
   or if it is in a copy of a value that has no address.  If the position
   is not known until run time, a fault with errCode at the current line
   unless it is at a whole byte, as CG.Check_byte_aligned does. *)
PROCEDURE BitLocAddr (READONLY loc: MSIRBitLoc.T;  errCode: INTEGER): MSIR.Value;

(*------------------------------------------------------------- Module globals *)

(* A private constant global holding elts, each of type eltT, registered with
   the current module.  Returns a ptr-typed Value pointing to it. *)
PROCEDURE ConstArrayGlobal(eltT: MSIR.T;
                           READONLY elts: ARRAY OF MSIR.Value): MSIR.Value;

(* Pointer to element [0,0,...,0] of an open array = the flat data pointer.
   Emits BuildOpenArrayElemAddr with one zero index per dope rank, so it is
   correct for any rank (a bare single-zero index asserts on rank>1). *)
PROCEDURE OpenArrayDataPtr(blk: MSIR.Block;  oa: MSIR.Value): MSIR.Value;

(* Copy byteCount bytes from src to dst in the current block.  No-op when not
   inside a proc or already abandoned.
   unit: MSIRType.CopyUnit of the type copied.  If 0, by the C library's
   memcpy, which promises nothing of how it moves the bytes; else each
   scalar whole, as another thread may be writing it (MSIRWhole.Copy). *)
PROCEDURE CopyProcs(): MSIRWhole.Procs;
(* The current module's declarations of what MSIRWhole calls. *)

PROCEDURE EmitMemcpy(dst, src: MSIR.Value; byteCount, unit: INTEGER);

(* nil_check ref (D32): fault with errCode (M3CG.RuntimeError) at the
   current line if ref is NIL. *)
PROCEDURE EmitNilCheck(ref: MSIR.Value;  errCode: INTEGER;
                       need := MSIR.NilNeed.Always);

(* narrow v, cell (D33): v at type t, faulting with errCode at the current
   line unless the reference v passes the type test. *)
PROCEDURE EmitNarrow(v, cell: MSIR.Value;  test: MSIR.TypeTest;
                     uid, errCode: INTEGER;  t: MSIR.T): MSIR.Value;

(* shape_check n, m (D32): fault with errCode unless the dimension counts
   n and m are equal, at the current line. *)
PROCEDURE EmitShapeCheck(n, m: MSIR.Value;  errCode: INTEGER);

(* fault (D32): the runtime error errCode, known to be inevitable, at the
   current line.  Ends the current block. *)
PROCEDURE EmitFault(errCode: INTEGER);

(* As CG.If_closure followed by CG.Abort: fault with errCode, at the
   current line, if the procedure value fn is a closure, that is, a nested
   procedure.  NIL is not one.  The test is EmitClosureCall's. *)
PROCEDURE EmitClosureFault(fn: MSIR.Value;  errCode: INTEGER);

(* subscript_check idx, bound (D32): fault with errCode unless
   idx < bound, unsigned, at the current line. *)
PROCEDURE EmitSubscriptCheck(idx, bound: MSIR.Value;  errCode: INTEGER);

(* checked arithmetic (-OverflowChk): op (IAddOvf, ISubOvf or IMulOvf) on a
   and b, faulting with errCode at the current line on signed overflow.
   Outside a procedure, the plain operation. *)
PROCEDURE EmitCheckedArith(op: MSIR.Op;  a, b: MSIR.Value;
                           errCode: INTEGER): MSIR.Value;

(* range_check v, lo, hi (D32), at the current line. *)
PROCEDURE EmitRangeCheck(v, lo, hi: MSIR.Value;  unsigned: BOOLEAN;
                         errCode: INTEGER);

(* Dynamic variant: byteCount is a runtime MSIR.Value (i64). *)
PROCEDURE EmitMemcpyDyn(dst, src, byteCount: MSIR.Value;  unit: INTEGER);

(* As EmitMemcpyDyn, where the source and the destination may overlap (an
   assignment between open arrays, which may be parts of one array):
   CG's copies with overlap := TRUE. *)
PROCEDURE EmitMemmoveDyn(dst, src, byteCount: MSIR.Value;  unit: INTEGER);

(* The read barrier on a block copy (#1388): after a copy whose source needs
   it (Expr.CopyNeedsBarrier, the front end's decision), gc.load_block on
   the destination 'dst' for 'n' values (n = NIL: one) whose traced
   references 'map' gives (MSIRType.BlockMap), 'stride' bytes apart.  No-op
   when 'map' is NIL, the values holding no traced references. *)
PROCEDURE EmitLoadBlock(dst: MSIR.Value;  map: MSIR.GcMapBytes;
                        n: MSIR.Value := NIL;  stride: INTEGER := 0);

(* Emit memset(dst, 0, byteCount) in the current block. *)
PROCEDURE EmitZeroBytes(dst: MSIR.Value;  byteCount: INTEGER);

(* A counted loop over idx in [0, count).  BeginCountedLoop branches from the
   current block, leaves the current block in the loop body and returns idx;
   EndCountedLoop closes the body and leaves the current block after the loop.
   Returns NIL, and
   EndCountedLoop does nothing, when there is no current block.  The
   counter is an alloca (MSIRToLLVM hoists allocas to the entry block, and
   does not lower block parameters), so loops nest. *)
TYPE CountedLoop = RECORD
    hdr, exit : MSIR.Block := NIL;
    idxA, idx : MSIR.Value := NIL;
  END;
PROCEDURE BeginCountedLoop(count: MSIR.Value;  VAR l: CountedLoop): MSIR.Value;
PROCEDURE EndCountedLoop(READONLY l: CountedLoop);

PROCEDURE BuildMemcmp(b: MSIR.Block;  a, bb: MSIR.Value;
                       byteCount: INTEGER): MSIR.Value;
(* memcmp(a, bb, byteCount) -> i32 (0 iff equal).  For byte-wise comparison of
   aggregate values where LLVM icmp does not apply. *)

(* If rhsVal is an OpenArray value and lhsPtr is a pointer to a FixedArray,
   emit the appropriate element copy (typed load+store for rank-1 matching
   elements, memcpy otherwise) and return TRUE.
   Returns FALSE when no special handling is needed (types compatible for
   a plain BuildStore).  lhsBytes is the destination's size in bytes (for
   the memcpy branch), lhsUnit its MSIRType.CopyUnit, lhsMap its traced references (MSIRType.BlockMap,
   for the block read barrier). *)
PROCEDURE OpenArrayToFixedStore(lhsPtr, rhsVal: MSIR.Value;
                                lhsBytes, lhsUnit: INTEGER;
                                lhsMap: MSIR.GcMapBytes): BOOLEAN;

(* TRUE if t, a set's MSIR type, is wider than a word.  Such sets use the
   D19 set intrinsics (MSIR.BuildSetUnion etc.); a single-word set uses
   integer operations. *)
PROCEDURE IsWideSet(t: MSIR.T): BOOLEAN;

(* v, an element of a set, as the i64 bit index of a set intrinsic: v
   widened to INTEGER, less the set's first element minOrd. *)
PROCEDURE SetIndex(blk: MSIR.Block;  v: MSIR.Value;  minOrd: INTEGER): MSIR.Value;

(* Sign-aware integer extension/truncation used by arithmetic operators.
   Widens v from its current bit-width to rt's bit-width (SExt for I-kind
   signed types, ZExt for W-kind unsigned types) or truncates if narrower.
   Returns v unchanged if bit-widths are identical or either is unknown. *)
PROCEDURE CoerceToMSIR(blk: MSIR.Block;  v: MSIR.Value;  rt: MSIR.T): MSIR.Value;

PROCEDURE ShiftCount(blk: MSIR.Block;  i: MSIR.Value;  w: INTEGER): MSIR.Value;
(* Word.Insert's and Word.Extract's offset i (0 <= i <= w, a w-bit word) as
   a shift count: i MOD w.  i = w only when the field is empty, where the
   shift does not matter; a shift by w is poison in MSIR, as in LLVM (and
   undefined in C).  A constant offset below w is returned as it is. *)

(* v as a value of slotT, the element type of a variable's slot: an integer
   extended or truncated to slotT's width (by v's own sign), then retyped
   if slotT is an enumeration or BOOLEAN.  Any other v is returned as is.
   A variable's slot has its declared width (Variable.Declare), which
   for an ordinal may be narrower than the value stored in it. *)
PROCEDURE FitToSlot(blk: MSIR.Block;  v: MSIR.Value;  slotT: MSIR.T): MSIR.Value;

(* Widen a procedure-call result from its MType (natural width, per
   MSIRType.TranslateResult) up to the ZType computation width, SExt/ZExt per the
   MType kind (the load-side of the MType<->ZType discipline for proc results).
   No-op for NIL / void / already-ZType-width results.  Call it on EVERY
   small-result call return in UserProc so callers see machine-width values —
   required for <*EXTERNAL*> C functions returning sub-word ints (p228). *)
PROCEDURE WidenCallResult(v: MSIR.Value;  zt: MSIR.T): MSIR.Value;
(* zt is the result type's computation type (MSIRType.ComputeType). *)

(* The image, as bits, of a constant laid out as bytes because something in
   it is packed (BITS n FOR ...), built up field by field (Expr.PackConst).
   It starts as zeros. *)
TYPE ConstImage <: REFANY;

PROCEDURE NewConstImage (nBytes: INTEGER;  addrs: BOOLEAN): ConstImage;
(* A new image.  A byte cannot hold an address that the linker fills in (a
   text, a procedure, a global): with addrs, the image keeps those apart
   (PackConstAddr) and its value is a struct; without, it has none. *)

PROCEDURE PackConstBits (image: ConstImage;  bitOff, bitWidth, value: INTEGER);
(* OR the low bitWidth bits of value into the image as a field at logical bit
   offset bitOff, matching InsertBitField's layout (byte = bit DIV 8; the bit
   in the byte, and which of the value's bits comes first, as the target's
   byte order puts them), so that the constant is what the runtime
   constructor (InsertBitField) would build and the readers
   (ExtractBitField) expect.  Fields don't overlap, so bits are only ever
   set. *)

PROCEDURE PackConstByte (image: ConstImage;  bitOff, bitWidth, k, byte: INTEGER);
(* PackConstBits for byte k (0 the least significant) of a value of
   bitWidth bits at bitOff, given as its bytes (a Target.Int, a
   TFloat.ToBytes image): the byte's bits that are within bitWidth, at their
   place in the field.  Nothing if 8 * k >= bitWidth. *)

PROCEDURE PackConstAddr (image: ConstImage;  bitOff, size: INTEGER;
                         type: MSIR.T;  val: MSIR.Value): BOOLEAN;
(* Put the pointer val, or NIL if val is NIL, in the image.  NIL gets its
   place too, so that every constant of one type has the same struct.  FALSE,
   doing nothing, if the image keeps no addresses, or this is not a whole
   pointer where a pointer is aligned (the struct lays its members out by
   their own alignment). *)

PROCEDURE ConstImageBytes (image: ConstImage): REF ARRAY OF MSIR.Value;
(* The image's bytes, as constants. *)

PROCEDURE ConstImageValue (image: ConstImage;  t: MSIR.T): MSIR.Value;
(* The constant: the bytes as t, an [N x i8]; or, if it holds addresses, a
   struct of the same size and layout, the bytes up to an address, the
   address, and so on.  NIL if two addresses overlap or one lies outside. *)

(* Front-end INTEGER helpers — avoid LONGINT in m3front source files. *)
PROCEDURE ConstInt       (t: MSIR.T;  READONLY v: Target.Int): MSIR.Value;
PROCEDURE BuildPtrByteOff(b: MSIR.Block;  name: TEXT;  base: MSIR.Value;  off: INTEGER): MSIR.Value;

PROCEDURE BuildFieldAddr (b: MSIR.Block;  base: MSIR.Value;  off: INTEGER;
                          in: MSIR.FieldIn;  index: INTEGER;  fieldT: MSIR.T;
                          READONLY f: MSIRType.FieldFacts): MSIR.Value;
(* The address of field index of a record or object, off bytes from base,
   whose container and field f describes (MSIRType.FieldOf):
   MSIR.BuildFieldAddr, with the container's UID and the field's name;
   the container recorded as punned if f says the module puns it; and the
   reference class of the field's slot.  (O25: a field access names its
   field.) *)


PROCEDURE BuildAddrAdd (b: MSIR.Block;  a, n: MSIR.Value): MSIR.Value;
(* ADDRESS + n as Modula-3 defines it: the address's bits plus n, modulo
   the word.  Not a pointer sum (PtrAddDyn): C and LLVM take a pointer sum
   not to wrap, and gcc folds "a + n < a" to FALSE on that ground. *)
PROCEDURE TFixedArrayI   (len: INTEGER;  elt: MSIR.T): MSIR.T;

(* Reset the global map.  Call once at the start of each new module
   (from MSIREmit.BeginUnit). *)
PROCEDURE BeginModule();

(* Return rawName if unused by the current proc's bindings; otherwise return
   rawName & "." & N for the smallest N >= 1 that is free.
   M3 identifiers cannot contain '.', so any .<digits> suffix is unambiguous.
   Must only be called inside a BeginProc/EndProc bracket. *)
PROCEDURE UniqueLocalName(rawName: TEXT): TEXT;

(* Like NewBlock but creates the block with a single block parameter.
   Returns the block; the parameter value is retrievable via
   MSIR.BlockParamValue(blk, 0). *)
PROCEDURE NewBlockWithParam(label: TEXT;  paramName: TEXT;  paramType: MSIR.T): MSIR.Block;


(* Global bindings, which Variable.m3 makes after doing its own type
   translation and condition checks; a variable's first one stays.
   BindGlobal adds g to module m. *)
PROCEDURE BindGlobal(v: Var;  g: MSIR.Global;  m: MSIR.Module);

(* Like BindGlobal but for globals embedded in the @Mod_M3_info struct.
   Sets the global's byteOffset and refValue to a StructFieldRef GEP. *)
PROCEDURE BindGlobalStruct(v: Var;  g: MSIR.Global;  m: MSIR.Module;
                           infoName: TEXT;  byteOff: INTEGER;
                           fieldType: MSIR.T;  needsLoad: BOOLEAN := FALSE;
                           dataType: MSIR.T := NIL);

(* Bind an imported (non-external) M3 variable for access via the RT0
   import-chain mechanism.  At code-generation time, Load/LoadAddr
   loads the II_import pointer from @<curMod>_M3_imp.k (where k is the index
   of ownerBinder in the current module's import binder list) and advances by
   varByteOff bytes to reach the variable's storage in the imported module's
   interface struct.  varMSIRType is the MSIR element type of the stored value
   (use TPtr(TVoid()) for traced GcRef types). *)
PROCEDURE BindImport(v: Var;
                     ownerBinder: TEXT;  varByteOff: INTEGER;
                     varMSIRType: MSIR.T;
                     needsLoad: BOOLEAN := FALSE;
                     dataType: MSIR.T := NIL);

(* Has v a global binding? *)
PROCEDURE IsGlobal(v: Var): BOOLEAN;

(* Start the module initialisation procedure.  Sets up curProc/curBlock
   for the init body without walking any scope (globals are already
   bound).  Returns FALSE when MSIR is not enabled. *)
PROCEDURE BeginModuleInit(name: TEXT): BOOLEAN;

(* Record the current unit's source file (from the Scanner's current position)
   as RT0.ModuleInfo.file, so the unhandled-exception backstop can print
   `file "..." line N`.  Call ONCE per unit, from Module.EmitBody after
   Scanner.offset has been set to the body origin — the MSIR analogue of the
   front-end's single CG.set_source_file call.  No-op when MSIR is disabled. *)
PROCEDURE NoteModuleSrcFile();

(* Update the MSIR current-source-line from Scanner.offset.
   Call once per statement at the top of Compile statement loops,
   after setting Scanner.offset := t.origin.  No-op outside a proc. *)
PROCEDURE GenLocation();

(* An atomic operation on a variable of type elemT (Rep.T of an Atomic
   instance) operates on a value of the type AtomicWordType gives: a byte
   for an element under a byte (BOOLEAN), and for arithmetic (FetchInc,
   FetchDec, FetchOr, FetchXor, FetchAnd) a word for an address, as the CG
   walk and M3C do (LLVM's atomicrmw takes a pointer only for xchg); elemT
   otherwise.  (AtomicRefany's arithmetic faults instead: see FetchInc.mg.)  AtomicWord converts an operand, of
   elemT or a computation type, to that type, and AtomicUnword the value
   the operation returns to what a call returning Rep.T gives: an
   ordinal widened to its computation type (WidenCallResult), an address
   as itself. *)
PROCEDURE AtomicWordType (elemT: MSIR.T;  arith: BOOLEAN): MSIR.T;
(* elemT is MSIRType.TranslateResult (Rep.T): an ordinal at its natural
   width and signedness, as a procedure's result. *)
PROCEDURE AtomicWord (b: MSIR.Block;  v: MSIR.Value;  wordT: MSIR.T): MSIR.Value;
PROCEDURE AtomicUnword (b: MSIR.Block;  old: MSIR.Value;
                        elemT, zt: MSIR.T): MSIR.Value;
(* zt is repT's computation type (MSIRType.ComputeType (Rep.T)). *)

END MSIRBuilder.
