(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Type.i3                                               *)
(* Last Modified On Tue May 23 15:17:25 PDT 1995 by kalsow     *)
(*      Modified On Fri Dec 21 00:57:36 1990 by muller         *)

INTERFACE Type;

IMPORT M3, M3CG, Target, M3ID, MSIR;

TYPE
  T          = M3.Type;
  Assumption = M3.EqAssumption;
  ModuleInfo <: REFANY;
  BitAlignT = [0 .. 255]; 

TYPE
  Class = { Error, Named, Integer, Longint, Real, Longreal, Extended,
            Array, Enum, Object, Opaque, OpenArray, Packed,
            Procedure, Record, Ref, Set, Subrange };

VAR
  recursionDepth: INTEGER := 0;
  (* incremented(decremented) every time the type checker enters(leaves)
     one of the types that's allowed to introduce recursions.
     (ie. REF, OBJECT, PROC) *)

TYPE
  Info = RECORD
    size      : INTEGER;  (* size in bits, -1 if variable sized *)
    min_size  : INTEGER;  (* minimum size in bits. *)
    alignment : INTEGER;  (* minimum alignment in bits *)
    addr_align: INTEGER := Target.Word8.align;
    (* ^When stk_type = M3CG.Type.Addr, the alignment of dereferenced location. *)
    hash      : INTEGER;  (* internal hash code *)
    name      := M3ID.NoID;
    stk_type  : M3CG.Type;  (* code generator representation on operator stack *)
    mem_type  : M3CG.Type;  (* code generator representation as a variable *)
    class     : Class;
    isTraced  : M3.Flag;
    isEmpty   : M3.Flag;
    isSolid   : M3.Flag;
    (* ^Two values of the type are equal exactly when their bits are: the
       type has no padding, and no floating-point part. *)
  END;

(*** phase 0 ***)

PROCEDURE Initialize ();
PROCEDURE Reset ();
(* initializes the module and all other type modules. *)

(*** phase 1 ***)

PROCEDURE Parse (): T;
(* parse a type expression *)

PROCEDURE SetModule (x: ModuleInfo): ModuleInfo;
(* sets the current module's type info to 'x' and returns
   the previous module's type info.  This routine is only called
   when the "current" module changes. *)

(*** phase 2 ***)

PROCEDURE Check (t: T): T;
(* type check type 't'.   Return the underlying constructed
   (ie. class # Class.Named) type node. *)

PROCEDURE CheckInfo (t: T;  VAR(*OUT*) x: Info): T;
(* type check type 't'.  Return the underlying constructed
   (ie. class # Class.Named) type node and in 'x' its info. *)

PROCEDURE StraddleFreeScalars
  (t: T;  offs: INTEGER; IsEltOrField: BOOLEAN): BOOLEAN;
(* Returns TRUE iff no scalars within a value of type 't', located at
   a bit offset of 'offs' from a word boundary, cross word boundaries.  *)

PROCEDURE Strip (t: T): T;
(* return the constructed type of 't' (ie. strip renaming) *)

PROCEDURE StripPacked (t: T): T;
(* return the unpacked type of 't' (i.e., strip renaming and packing.) *)

PROCEDURE Base (t: T): T;
(* return the base type of 't' (strip renaming, packing & subranges) *)

PROCEDURE CGType (t: T;  in_memory: BOOLEAN := FALSE): M3CG.Type;
(* returns the code generator's representation for 't', either
   as a variable in memory or as an operand on the evaluation stack
   depending on 'in_memory' *)

PROCEDURE IsStructured (t: T): BOOLEAN;

PROCEDURE CheckTorn (t: T;  v: MSIR.Value;  inPieces := FALSE);
(* v was loaded as a 't' from memory that another thread may write.  If that
   may have taken several accesses, and the pieces of several values of 't'
   can make a value outside it, check v.  Later checks are dropped because
   't' is trusted.

   A LONGINT takes two accesses on a 32-bit target.  A packed type of an odd
   size, such as BITS 24, always takes several, as does anything that is not
   aligned to its size or that crosses a byte at a bit position: for those,
   pass inPieces. *)

PROCEDURE HasSpareBits (t: T): BOOLEAN;
(* 't' is an enumeration or a subrange, and some pattern of its bits is not
   one of its values.  If not, any mixture of the bits of its values is one
   of its values too. *)
(* Always represented as an address on the CG stack (record, array, or large set) *)
(* PRE: t need not be checked. *) 

PROCEDURE Typename (t: T; VAR typename: M3ID.T);

(*** phase 3 ***)

PROCEDURE BeginSetGlobals ();
(* Prepares the types of the current module for calls to SetGlobals *)

PROCEDURE SetGlobals (origin: INTEGER);
(* assign offsets to any needed global data for any types in the
   current module that occured lexically at or before 'origin'. *)

PROCEDURE IsOrdinal (t: T): BOOLEAN;
(* return TRUE if the type is an ordinal (Integer, Enum, Subrange) *)

PROCEDURE Number (t: T): Target.Int;
(* return the number of values of the type;  -1 if t is not an ordinal type *)

PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int): BOOLEAN;
(* return the bounds and true for ordinal types, 
   [0,-1] and FALSE for non-ordinal types *)

PROCEDURE IsEqual (a, b: T;  x: Assumption): BOOLEAN;
(* TRUE iff (a == b) given the assumptions x *)

PROCEDURE IsSubtype (a, b: T): BOOLEAN;
(* TRUE iff (a <: b) *)

PROCEDURE IsAssignable (a, b: T): BOOLEAN;
(* TRUE iff (a := b) typechecks *)

PROCEDURE Name (t: T): TEXT;
PROCEDURE GlobalUID (t: T): INTEGER;
(* return the unique id for the type in the generated code *)

(*** phase 4 ***)

PROCEDURE CompileAll ();
(* compile all the local types for the current module *)

PROCEDURE Compile (t: T);
(* generates the debugging declarations for 't' *)

PROCEDURE OwnsCell (t: T): BOOLEAN;
(* TRUE iff the module being compiled emits t's full typecell (t is on its
   full_cells list), as opposed to seeing it through an import.  The runtime
   rejects a second typecell for a branded type (DuplicateBrand), so only
   this module's copy may carry the brand. *)

PROCEDURE IsForeignCell (t: T): BOOLEAN;
(* TRUE iff t's typecell belongs to another unit: it is predefined or a full
   cell of an imported unit, so the module being compiled must not emit its
   own copy (cf. Module.SetGlobals).  MSIR reaches such a cell through a
   TypeLink, which RTLinker resolves by UID. *)

PROCEDURE AddCell (t: T);
(* Creates a typecell for t.  Normally, this done after Check
   time by Module.SetGlobals, but that only gets types created during
   the Check phase.  This is for types that can be only created later. *)

PROCEDURE InitValue (t: T;  base: MSIR.Value;  bitOff: INTEGER;
                     zeroed: BOOLEAN);
(* Initialize the storage of type t that starts bitOff bits past the
   pointer base to t's language-defined initial value.  If zeroed, the
   storage is known to be zero already.  Dispatches through t's
   initValue method (D22). *)

PROCEDURE Describe (t: T);
(* Enter t, if it is a record, object, opaque or array type, in the
   current module's MSIR type table (MSIR.ModuleAddType, O24), with the
   record and array types it holds inline and, for an object type, its
   supertypes.
   Nothing if the table has t already, or for any other type.  Dispatches
   through t's describe method. *)

PROCEDURE Zero (t: T;  base: MSIR.Value;  bitOff: INTEGER);
(* Store zero over the storage of type t at (base, bitOff). *)

PROCEDURE StoreScalar (t: T;  base: MSIR.Value;  bitOff: INTEGER;
                       v: MSIR.Value);
(* Store the scalar v into the storage of type t at (base, bitOff), converting
   it to the storage width (sign-extending for types with negative values).
   Sub-byte storage is written with a read-modify-write.  A value of a type
   not stored as one scalar (a wide set, an aggregate) is stored as it is. *)

PROCEDURE ByteAddr (b: MSIR.Block;  base: MSIR.Value;
                    bitOff: INTEGER): MSIR.Value;
(* The address bitOff bits (a whole number of bytes) past base: base itself
   when bitOff is 0, so that a field's own address (a field.addr, O25)
   stays the address its value is stored through. *)

PROCEDURE InitCost (t: T;  ifZeroed: BOOLEAN): INTEGER;
(* the cost of initializing a 't'.  (0 IFF no init required) *)

PROCEDURE GenMap (t: T;  offset, size: INTEGER;  refs_only: BOOLEAN);
(* emits the type map for type 't' occupying 'size' bits at 'offset'. *)

PROCEDURE GenDesc (t: T);
(* generate the runtime description for type 't' *)

PROCEDURE LinkName (t: T;  tag: TEXT): TEXT;
(* Return a name for "t" that includes "tag" and will be unique
   to this compilation unit. *)

(*** phase 5 ***)

PROCEDURE GenCells ();
(* generate the MSIR of the current module's typecells *)

END Type.

(*
  The following sets of procedures may be called during the
  various phases of the compilation:

   initialization:
     { Initialize* }
   parsing:
     { Parse, NoteDeclaration }
   type checking:
     { Check, Number, GetBounds, Base, IsEqual,
       IsSubtype, IsAssignable }
   code generation:
     { Name, Number, GetBounds, Base, IsEqual,
       IsSubtype, IsAssignable }

   ( * => may only be called once )
*)
