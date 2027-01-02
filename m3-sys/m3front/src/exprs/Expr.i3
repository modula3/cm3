(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Expr.i3                                               *)
(* Last Modified On Tue Jun 20 15:17:31 PDT 1995 By kalsow     *)

INTERFACE Expr;

IMPORT M3, M3Buf, M3ID, Target, Type, Value, MSIR, MSIRBitLoc, MSIRBuilder;
IMPORT CaptureAnalysis;

TYPE
  T    = M3.Expr;
  List = REF ARRAY OF T;
  CheckState = M3.CheckState;

(*** phase 1 ***)

PROCEDURE Parse (): T;
(* parses an expression *)

(*** phase 2 ***)

PROCEDURE TypeOf (t: T): M3.Type;
(* returns the type of the expression *)
(* Not reliable in general until t has been 'Check'ed. *)

PROCEDURE SemTypeOf (t: T): M3.Type;
(* returns the semantic type of the expression, as in source code. *)
(* Not reliable in general until t has been 'Check'ed. *)

PROCEDURE RepTypeOf (t: T): M3.Type;
(* returns the representation type of the expression, as in memory. *)
(* PRE: t is Checked. *)

PROCEDURE TypeCheck (t: T;  VAR cs: CheckState);
(* typechecks the expression. *)

TYPE lengthTyp = INTEGER;
(* NOTE: Modula3 uses "length" to mean an array element count. *)
CONST lengthNonStatic = -1;
CONST lengthNonArray = -2;
CONST lengthInvalid = -3;

PROCEDURE StaticLength (t: T): lengthTyp;

(*** phase 3 ***)

PROCEDURE ConstValue (t: T): T;
(* Returns NIL if t is not a constant, otherwise returns a simplified
   expression that denotes t.  May be called before the expression
   is typechecked. *)

PROCEDURE GetBounds (t: T;  VAR min, max: Target.Int);
(* returns upper and lower bounds for the value of the expression. *)

PROCEDURE IsDesignator (t: T): BOOLEAN;
(* TRUE iff t is a designator *)

PROCEDURE LoadNeedsBarrier (container: T;  loaded: Type.T): BOOLEAN;
(* TRUE iff loading a value of type 'loaded' from storage in 'container'
   needs a read barrier (RTHooks.CheckLoadTracedRef).  The barrier acts on
   the reference loaded: it is needed when that reference may be gray,
   i.e. for a traced reference loaded from a global, heap or indirect
   location, and not when 'container' is in a procedure's frame or is a
   constant.  'container' = NIL means heap storage (a dereference or an
   object field). *)

PROCEDURE CopyNeedsBarrier (src: T): BOOLEAN;
(* PRE: src is checked.  TRUE iff a block copy of the record or array value
   'src' must be followed by the read barrier on the references it copied
   (MSIRBuilder.EmitLoadBlock): the copy loads each of them, and 'src' may be
   global, heap or indirect storage.  FALSE when 'src' holds no traced
   references, when incremental collection is off, when 'src' is a
   constant or in a procedure's frame, which refers only to black objects
   because every reference that enters a frame has had its barrier, or
   when 'src' is not a designator (a call's result, a constructor), whose
   value was built by copies that had their barriers. *)

PROCEDURE IsWritable (t: T; traced: BOOLEAN): BOOLEAN;
(* TRUE iff t is a writable designator *)

PROCEDURE IsZeroes (t: T): BOOLEAN;
(* PRE: t is checked. *)
(* TRUE if t's binary representation is all zeroes *)

PROCEDURE NeedsAddress (t: T);
(* marks t as needing a memory address *)

(* mark "t" so that when compiled it will assume the code generator
   stack contains the address of a LHS that is to be assigned-to, and
   it will perform the assignment. *)

PROCEDURE IsAnonConstructor (t: T): BOOLEAN;
(* t is a non-named array, record, or set constructor. *)

PROCEDURE NameAnonConstr
  (VAR (*IN OUT*) Constr: T; unitId, constId: M3ID.T; VAR cs: Value.CheckState);
(* If Constr is an anonymous constructor expression, change it to a named
   expression, already resolved to a constant value.  This so it can be
   referenced from a different compilation unit.  Give it a concocted,
   non-Modula3 name, for IR information only. *)

PROCEDURE Alignment (t: T): Type.BitAlignT;
(* A bit alignment that t is guaranteed to have.  Hopefully maximum, or
   nearly so.  Always a true alignment, possibly as small as 1 bit. 
   Expression alignments are more precise than type alignments in that they
   can take into account properties of an expression that the expression's
   type does not necessarily have in general.  Particularly, if a value is
   a field or element, they can depend on its containing record, object,
   or array.  For an open array expression, this is the alignment of the
   elements, not the dope.
   Compare to Type.T.info.alignment. 
*)

PROCEDURE IsAligned (t: T): BOOLEAN;
(* The storage of the designator t is aligned to its size, or to a word if
   that is less, so that it takes no more loads than the size needs. *)

PROCEDURE IsMisaligned (t: T): BOOLEAN;
(* The storage of the designator t, not an open array, is less aligned than
   its type wants: part of a packed field at an odd offset.  It cannot be
   passed by reference, since the callee counts on its formal's type. *)


(*** phase 4 ****)

PROCEDURE Compile (t: T): MSIR.Value;
(* Emit MSIR for the expression and return its result Value.
   NIL on unsupported (the enclosing proc will be dropped). *)
PROCEDURE CompileLValue (t: T): MSIR.Value;
(* Return the address of the designator t, or of the storage that holds the
   value of a constructor or a named constant.  It is a pointer, so always a
   byte address, as master's CompileAddress gives, and not a location with a
   bit position, as master's CompileLValue may: for a designator without a
   byte address use BitLoc.  NIL if t has no address (a procedure's result),
   or on unsupported. *)
PROCEDURE HeapLValue (t: T;  VAR container: MSIR.Value): MSIR.Value;
(* CompileLValue, also returning the heap object that holds the lvalue (NIL if
   none): a store through the address must dirty it.  For assignments, VAR
   arguments, atomic stores and WITH bindings. *)
PROCEDURE BitLoc (t: T;  VAR loc: MSIRBitLoc.T;
                  wholeBytes := FALSE): BOOLEAN;
(* If designator t has no byte address (a sub-byte field or element, or a
   bit-field WITH alias), evaluate its base once, set loc, and return TRUE;
   reads and writes then go through MSIRBuilder.ExtractBitLoc/InsertBitLoc.
   Otherwise return FALSE having emitted nothing, unless the base could not
   be compiled, in which case MSIRBuilder.Abandon has been called.
   With wholeBytes, for a load or a store of t's value, t may also be a
   packed ordinal field of whole bytes that no one load or store of its own
   size does for (24 bits, or 16 at an odd byte) and that has a unit
   (MSIRBitLoc).  Such a field has a byte address too, which a VAR parameter
   can take. *)

PROCEDURE NoteWrite (t: T);
(* generates any tracing implied by a write to 't' *)

PROCEDURE IsEqual (a, b: T;  x: M3.EqAssumption): BOOLEAN;
(* TRUE iff (value(a) = value(b)), assuming a constant global store
   and the type equalities represented by 'x'.  *)

PROCEDURE GenLiteral (t: T;  ft: MSIR.T): MSIR.Value;
(* The constant t folds to (ConstValue), of the MSIR type ft (which may be
   NIL), for a global's initializer: emits no code.  NIL if t is not constant
   or has no such form. *)

PROCEDURE PackConst (t: T;  type: M3.Type;  bitOff: INTEGER;
                     image: MSIRBuilder.ConstImage): BOOLEAN;
(* Put the value of t, which is assigned to something of the given type, in
   the image from bit bitOff on.  t may be a record or array constructor, to
   any depth, or a scalar.  FALSE if t is not constant or has no image as
   bits (an address other than NIL, in an image that keeps none). *)

PROCEDURE GenFPLiteral (t: T;  mbuf: M3Buf.T);
(* add the string denoting the literal value of 't' to 'mbuf' *)

PROCEDURE BadOperands (op: TEXT;  a, b: M3.Type := NIL): M3.Type;
(* generate an "illegal operands" error message if neither 'a' nor 'b'
   is the contagious error type and return the error type *)

PROCEDURE StripNamedCons (expr: T): T;
(* Look through a NamedExpr and then a ConsExpr, for an Expr.T.  NIL if not. *)

PROCEDURE UseCanSucceed (t: T): BOOLEAN;
(* FALSE if a use of t is a statically detected runtime error; emits
   nothing. *)

PROCEDURE CheckUseFailure (t: T): BOOLEAN;
(* Generate runtime actions prior to a use of t that does not call Compile:
   if the use is a statically detected runtime error, emit the fault.
   Return TRUE IFF following code is reachable. *)

PROCEDURE Capture (t: T;  ca: CaptureAnalysis.T);
(* Walk t, recording up-level variable captures in ca as reads. *)

PROCEDURE CaptureLV (t: T;  ca: CaptureAnalysis.T);
(* Walk t in lvalue context: a VarExpr/NamedExpr at the root of a
   directly-assigned designator marks its variable as written in ca. *)

END Expr.
