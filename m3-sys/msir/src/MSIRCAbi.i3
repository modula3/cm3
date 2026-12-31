(* MSIRCAbi -- the C calling convention for a record passed by value to
   or returned from an EXTERNAL procedure (a C function), for the
   lowerings that must state it themselves (MSIR-design, contract item 4,
   G5).

   A Modula-3 procedure passes large values by address (MSIR.ParamMode
   Result and Copied), so this is only for a procedure MSIR.ProcIsExternal
   says is C's: its record parameters are ByValue and its result may be a
   record.  C has no array or set values (an array formal is a pointer),
   so a C function takes and returns those by address too (#1655), and
   they do not come here.

   The rules, keyed by the target (Target.System_name):
   - SysV64, the System V x86-64 psABI (AMD64 Linux, the BSDs, Darwin):
     the eightbyte classification of 3.2.3, with the register count
     (six integer, eight SSE) that sends an aggregate that no longer fits
     to the stack whole.
   - AAPCS64, the Arm 64-bit procedure call standard, and Apple64, Apple's
     arm64 variant of it, which differs from it for aggregates only for
     variadic procedures, which Modula-3 does not declare: homogeneous
     floating-point aggregates of one to four members in floating-point
     registers, others of up to 16 bytes in one or two general registers,
     larger ones by a pointer to a copy the caller makes.
   - S390X, the s390x ELF ABI supplement (IBM Z Linux): an aggregate of
     1, 2, 4 or 8 bytes goes in a general register as an integer of that
     size, unextended, unless its only member (at any depth of nested
     records, not through an array) is a float or a double, when it goes
     in a floating-point register as that; any other aggregate goes by
     reference to a copy the caller makes, and every aggregate result is
     returned through a hidden pointer.
   - None: any other target.  Classify says so; a lowering reports it.

   The classification reads the record's layout from its MSIR type: a
   struct's fields at their offsets (Field.offset), with the front end's
   unnamed padding fields as padding; a field's arrays element by
   element, and a wide set field as words.  A record that is bytes
   (MSIR.SetRecordBytes) says what they hold.  That layout is the natural one, the one C gives the same
   record, as MSIRType makes it.

   Extension says how C widens an integer argument or result narrower
   than a register: whether the caller (for an argument) or the callee
   (for a result) must sign- or zero-extend it, as the C compiler does for
   the same prototype (clang's signext and zeroext).  That is a property
   of every call, not only of one with a record, so a lowering asks it for
   every scalar a procedure takes or returns. *)

INTERFACE MSIRCAbi;

IMPORT MSIR;

TYPE
  ABI = {None, SysV64, AAPCS64, Apple64, S390X};

  (* A piece of the value as it goes in a register: an integer of
     `bytes` bytes, a float, a double, or two floats in one SSE register
     (<2 x float>), read from the value's bytes at `offset`. *)
  PartKind = {Int, F32, F64, F32x2};
  Part = RECORD
    kind := PartKind.Int;  bytes, offset: INTEGER := 0;
    ext  := Ext.None;   (* an Int part's register beyond its bytes *)
  END;

  (* How a value narrower than its register fills the rest of it:
     - None: the convention says nothing; the upper bits are unspecified.
     - Sign, Zero: sign- or zero-extended (LLVM's signext, zeroext).
     - NoExt: unspecified, and the convention says so explicitly (LLVM's
       noext, which the s390x lowering asks of a narrow integer that
       carries a record's bytes). *)
  Ext = {None, Sign, Zero, NoExt};

  (* How the value goes:
     - Direct: in registers, as its parts.  If `homogeneous`, the parts are
       one argument, an array of them ([n x double], [2 x i64]); otherwise
       each part is an argument of its own, and a result of two parts is
       the pair { p0, p1 }.
     - ByVal: on the stack, a copy the call makes (LLVM's byval).
     - Indirect: an argument is a pointer to a copy the caller makes; a
       result is written by the callee through a pointer the caller
       passes first (LLVM's sret). *)
  How = {Direct, ByVal, Indirect};
  Info = RECORD
    how         : How := How.Direct;
    nParts      : [0 .. 4] := 0;
    parts       := ARRAY [0 .. 3] OF Part {Part {}, ..};
    homogeneous : BOOLEAN := FALSE;
    extent      : INTEGER := 0;  (* bytes the parts read, from offset 0 *)
  END;

PROCEDURE ForTarget (): ABI;
(* The target's convention, from Target.System_name. *)

PROCEDURE Classify (abi: ABI;
                    READONLY params: ARRAY OF MSIR.T;
                    result: MSIR.T;
                    VAR pinfo: ARRAY OF Info;
                    VAR rinfo: Info): TEXT;
(* How each of params (the types of a C function's parameters, in order)
   and result (NIL or Void for none) go under abi.  pinfo[i] is set for
   each params[i] for which MSIR.IsLarge, rinfo if MSIR.IsLarge (result);
   a scalar parameter counts only towards the registers it takes.  NIL on
   success, otherwise why the value cannot be placed (the target's
   convention is not implemented, or the record has a member the
   classifier does not place). *)

PROCEDURE Extension (abi: ABI;  t: MSIR.T): Ext;
(* How abi widens an argument or result of scalar type t: Sign or Zero
   for an integer narrower than the convention's extension width, by the
   signedness of t's kind (I8, I16, I32 are signed; I1, W8, W16, W32
   unsigned); None otherwise.  The widths, as clang's:
   - SysV64 and Apple64: integers of fewer than 32 bits (I1, I8, I16, W8,
     W16).  The x86-64 psABI leaves the upper bits unspecified, but gcc
     and clang extend to 32 bits and clang relies on it; Apple's arm64
     convention requires it of the caller.
   - S390X: integers of fewer than 64 bits, I32 and W32 included.
   - AAPCS64, None: none (AAPCS64 leaves the upper bits unspecified, and
     the callee extends). *)

PROCEDURE Size (t: MSIR.T): INTEGER;
PROCEDURE Align (t: MSIR.T): INTEGER;
(* The size and alignment in bytes C gives a value of type t, the
   natural layout. *)

END MSIRCAbi.
