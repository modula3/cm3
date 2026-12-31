(* MSIRBitLoc — the location of a designator that has no byte address.

   A sub-byte record or object field, or an element of a bit-packed array,
   cannot be named by a pointer.  Its location is the address of the storage
   that contains it plus a bit position.  Expr.BitLoc computes that
   location, evaluating the designator's base exactly once; reads and writes
   then go through MSIRBuilder.ExtractBitLoc and MSIRBuilder.InsertBitLoc, so
   an update such as INC (a[f()].bits) calls f once, as the C backend does.

   This is a separate interface (not part of MSIRBuilder) because Expr's
   interface needs the type, and MSIRBuilder's interface imports interfaces
   that import Expr. *)

INTERFACE MSIRBitLoc;

IMPORT MSIR, Type;

TYPE
  T = RECORD
    base    : MSIR.Value := NIL;
      (* the containing storage, evaluated once *)
    bitOff  : INTEGER    := 0;
      (* static bit offset from base *)
    width   : INTEGER    := 0;
      (* the bits of the field or element located *)
    type    : Type.T     := NIL;
      (* the field or element type: what a read gives (Bits) *)
    idx     : MSIR.Value := NIL;
      (* non-NIL: a run-time part of the position, in units of scale bits.
         The location is at bit  bitOff + idx * scale  from base. *)
    scale   : INTEGER    := 0;
      (* idx # NIL: the bits one unit of idx is; 0 means width (an element
         of a packed array at base, located by its index).  It differs
         from width for a field of such an element, and for an element of
         an array that is itself an element of a packed array, whose index
         is folded into idx with a scale that divides both packs. *)
    containerBits : INTEGER := 0;
      (* idx # NIL, bitOff = 0 and scale 0: the packed array's total bits
         (0 = power-of-two pack) *)
    unit    : INTEGER    := 0;
      (* idx = NIL: the bits of an integer that is aligned to its size,
         counted from base, and that holds the whole field.  The field is
         loaded with one load of it, and stored by storing it with the
         field's bits changed, so no other thread sees part of a store.
         0: there is none that will do, and the field is loaded and stored
         a byte at a time. *)
    readOnly : BOOLEAN   := FALSE;
      (* base is a copy of a value with no address (e.g. a function result),
         so writes would be lost *)
    view     : MSIR.Value := NIL;
      (* a WITH alias that a nested procedure captures (B50): a two-word
         slot holding base and idx, whose address is passed as the capture.
         The nested procedure rebinds the alias from it, with the static
         fields above. *)
  END;

  Bits = RECORD
    (* The value the bits at a location are, for a read (MSIRType.BitsOf
       the location's type): *)
    type    : MSIR.T  := NIL;
      (* the value's type, as translated *)
    bytes   : INTEGER := 0;
      (* type a record or an array: the bytes of the value itself, which a
         BITS n FOR it may exceed; 0 if unknown *)
    natural : MSIR.T  := NIL;
      (* otherwise: the unpacked type's translation (a REAL's or a
         LONGREAL's bits of its width are its representation) *)
    zt      : MSIR.T  := NIL;
      (* its computation type (NIL: INTEGER's) *)
    signed  : BOOLEAN := FALSE;
      (* sign-extended: its lower bound is negative *)
  END;

END MSIRBitLoc.
