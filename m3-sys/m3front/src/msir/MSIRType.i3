(* MSIRType — translation of m3front Type.T into MSIR.T.

   Covers scalar types (INTEGER, LONGINT, BOOLEAN, CHAR, WIDECHAR,
   REAL, LONGREAL, EXTENDED, ADDRESS, REFANY), enumerations, record
   types (recursively), and opaque REF/traced-ref types.
   Returns NIL for any type not yet supported — callers treat that as
   "this proc is outside the MSIR-supported subset" and bail. *)

INTERFACE MSIRType;

IMPORT MSIR, Type;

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
(* Clear the per-module type-translation cache.  Must be called at the
   start of each module so stale MSIR.T pointers from a prior module
   are not confused with new ones. *)

END MSIRType.
