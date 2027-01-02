(* MSIRType — translation of m3front Type.T into MSIR.T.

   Covers scalar types (INTEGER, LONGINT, BOOLEAN, CHAR, WIDECHAR,
   REAL, LONGREAL, EXTENDED, ADDRESS, REFANY), enumerations, record
   types (recursively), and opaque REF/traced-ref types.
   Returns NIL for any type not yet supported — callers treat that as
   "this proc is outside the MSIR-supported subset" and bail. *)

INTERFACE MSIRType;

IMPORT MSIR, MSIRBitLoc, Type, Value, M3ID;

PROCEDURE Translate(t: Type.T): MSIR.T;
(* Returns NIL if t is not yet supported. *)

PROCEDURE TranslateVar(t: Type.T): MSIR.T;
(* The type a variable, a formal or a referent of type t is stored as.  A
   scalar outside a record or an array is represented as its type less any
   BITS FOR (Expr.RepTypeOf), and Variable.Check sizes a variable so: this
   is Translate of that type.  For a structure it is Translate (t).  (A
   field or an element of a packed type keeps its bits: Translate.) *)

PROCEDURE FieldType(t: Type.T): MSIR.T;
(* The type a field of type t is stored as, for its field.addr: Translate,
   or the integer of the field's own size where that differs from the
   translation's width ([0..255] in a byte, which Translate gives as the
   word it is computed at). *)

PROCEDURE TranslateResult(t: Type.T): MSIR.T;
(* Like Translate, but maps NIL (no result) to MSIR.TVoid(). *)

PROCEDURE IsPointer (mt: MSIR.T): BOOLEAN;
(* mt is a pointer type: an address, a traced reference or a slot that holds
   one. *)

PROCEDURE ComputeType(t: Type.T): MSIR.T;
(* The ZType (computation width) of t: the width at which values of t live in
   registers, as opposed to Translate's MType (memory/storage width).  For an
   ordinal this is ZWidth(t): the machine INTEGER width, or the LONGINT width
   for a LONGINT-based type, matching the CG stack model where ordinals are
   computed at stack width and only trimmed in memory.
   For non-ordinals it equals Translate(t).  Used so that every ordinal VALUE
   produced by a memory read (deref/field/subscript/global) or literal is
   uniform machine width, eliminating per-operation operand-width coercions. *)

PROCEDURE SetT(size: INTEGER): MSIR.T;
(* The MSIR type of a set of "size" bits: an integer, MSIR.TWideSet if it
   is wider than the target's word (a multi-word set), else MSIR.TI. *)

PROCEDURE ZWidth(t: Type.T): INTEGER;
(* The computation width, in bits, of the ordinal type t: Target.Longint.size
   if t is LONGINT-based (LONGINT, its subranges, packed or named forms),
   Target.Integer.size otherwise.  As CG's StackType, which computes types
   wider than INTEGER at Target.Longint.cg_type. *)

PROCEDURE DbgType(t: Type.T): MSIR.DbgT;
(* t as a debugger should show it (MSIR.DbgT): its name, enumeration
   labels, record fields, referent, and so on, which the MSIR type alone
   does not carry.  Reads the type system only: objects and open arrays
   reuse a translation already made, and are otherwise described as
   untyped pointers. *)

PROCEDURE DbgObject(t: Type.T): MSIR.DbgT;
(* The structure of object type t, from its translation, for its typecell:
   a debugger can then show an object's fields under its dynamic type even
   when no variable is declared with that type.  NIL if t does not
   translate to an object. *)

PROCEDURE OpaqueObject(t: Type.T;  name: TEXT): MSIR.T;
(* An MSIR object type for t, an opaque object type whose fields are not
   visible here: named name (or t's own name if name is empty), with t's
   GlobalUID, no fields, no supertype and an unknown data offset.  The
   supertype of a translated object type below it, and t's entry in the
   type table (O24). *)

PROCEDURE Reset();
(* Clear the per-module type-translation cache and block maps.  Must be
   called at the start of each module so stale MSIR.T pointers from a
   prior module are not confused with new ones. *)

(*-------------------------------------------------------- block barriers *)

PROCEDURE BlockMap(t: Type.T): MSIR.GcMapBytes;
(* The garbage collector's map of t (refs only), as RunTyme makes for the C
   payload's block barrier (#1388), made once per module; NIL if t holds
   no traced references. *)

PROCEDURE ByteSize(t: Type.T): INTEGER;
(* t's size in bytes, rounded down. *)

PROCEDURE CanMix(t: Type.T): BOOLEAN;
(* Whether some of the bytes of one value of a scalar in t, with the rest of
   another's, can make a value it may not have: a reference or a procedure,
   or an enumeration or subrange of more than a byte whose values are not
   all those of its bits.  A copy of a t that another thread may write must
   then move each scalar whole (O28).  An INTEGER or a REAL has no such
   mixture: a race gives it a wrong value, as it may. *)

PROCEDURE CopyUnit(t: Type.T): INTEGER;
(* How a copy of a t, or of an open array t's elements, must be made
   (MSIRBuilder.EmitMemcpy): 0, in any way, or if CanMix (t), t's alignment,
   1, 2, 4 or a word's bytes. *)

PROCEDURE LoadBarrier(t: Type.T;  VAR bytes: INTEGER): MSIR.GcMapBytes;
(* For a load of a t value with the block read barrier: BlockMap (t), and
   t's size in bytes.  NIL, for a load with none, if t is an open array (its
   value is its dope, not its elements), is not of whole bytes, or holds no
   traced references. *)

(*------------------------------------------------- procedure signatures *)

PROCEDURE Params(formals: Value.T;  cabi := FALSE): REF ARRAY OF MSIR.Param;
(* The MSIR parameters of the formals of a procedure type (ProcType.Formals),
   a C function's if cabi; NIL if a formal's type has no translation.  VAR
   and READONLY formals are passed by reference, a VALUE open array by the
   address of its dope, and a large VALUE formal Copied, by the address of
   its actual, unless it is a record and the procedure a C function, which
   takes it by value as C does. *)

PROCEDURE ArgModes(formals: Value.T;  n: INTEGER): REF ARRAY OF MSIR.ParamMode;
(* The modes of n arguments to formals (ProcType.Formals), ByValue for any
   argument past the last formal. *)

PROCEDURE CallConv(procType: Type.T): MSIR.CallingConvention;
(* The calling convention of a procedure type. *)

PROCEDURE ResultByRef(resultT: MSIR.T;  cabi := FALSE): BOOLEAN;
(* Whether a procedure with result type resultT, a C function if cabi,
   returns it through a hidden Result parameter. *)

PROCEDURE CRecord(t: MSIR.T): BOOLEAN;
(* Whether a C function takes and returns a value of type t as C does, by
   value: a record (#1655). *)

PROCEDURE MarkExternal(p: MSIR.Proc;  procType: Type.T);
(* p is an <*EXTERNAL*> procedure of type procType, a C function: say so,
   with the debug types of the records it takes by value and returns,
   which a back end needs to pass and return them as C does. *)

(*----------------------------------------------------------- bit fields *)

PROCEDURE BitsOf(t: Type.T): MSIRBitLoc.Bits;
(* The value that bits holding a t are, for MSIRBuilder.ExtractBitLoc,
   translated in the order a read of them needs. *)

PROCEDURE LoadBitLoc(READONLY loc: MSIRBitLoc.T): MSIR.Value;
(* Load the value at loc.  Without a unit, bits in more than one byte are
   loaded and stored a byte at a time, so check that the value is one of its type
   (Type.CheckTorn). *)

(*------------------------------------------------------ field addresses *)

TYPE
  FieldFacts = RECORD
    uid    : INTEGER;        (* the container's GlobalUID, or 0 *)
    punned : BOOLEAN;        (* the module puns the container (O25) *)
    name   : TEXT;           (* the field's name, or NIL *)
    slot   : MSIR.SlotKind;  (* the reference class of its slot (O25) *)
    slotUID: INTEGER;        (*   and its UID *)
  END;

PROCEDURE FieldOf (container: Type.T;  name: M3ID.T): FieldFacts;
(* The MSIR facts of the field named name of the record or object type
   container (NIL for none, M3ID.NoID for no name), for
   MSIRBuilder.BuildFieldAddr: container's GlobalUID, whether the module
   puns it, the field's name, and the reference class of its slot, by
   the field's type alone.  Notes container for the type table
   (NoteType). *)

(*----------------------------------------------------------- type table *)

PROCEDURE NoteType (t: Type.T);
(* t, a record, object or array type, is to be in the current module's
   type table (MSIR.ModuleAddType, O24): FieldOf notes its
   container, and Translate each type it gives a GlobalUID. *)

PROCEDURE DescribeTypes ();
(* Describe the noted types in the module's type table (Type.Describe),
   once its code is built: MSIREmit.EndUnit. *)

END MSIRType.
