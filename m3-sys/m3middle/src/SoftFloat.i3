(* See the file COPYRIGHT for a full description. *)

INTERFACE SoftFloat;

(*  IEEE 754 binary floating point in software.

    The compiler folds constant expressions of the target's floating-point
    types.  Where the host has the target's format TFloat may use the
    host's arithmetic (REAL and LONGREAL); where it may not -- binary128,
    the EXTENDED of AMD64_LINUX, which most hosts lack -- it uses this.
    TFloat uses it too for what must round once whatever the host does:
    conversions between formats, and from and to target integers.

    A value is its encoding, least significant byte first (the
    representation of Target.Float).  Every result is rounded to nearest,
    ties to even, with gradual underflow; an invalid operation (0/0,
    infinity less infinity) gives a quiet NaN.  Only INTEGER arithmetic on
    16-bit pieces is used, so a host whose INTEGER has 32 bits gets the
    results one whose INTEGER has 64 does. *)

IMPORT Target, TInt;

TYPE
  Format = { Binary32, Binary64, Binary128 };
  Bits   = Target.FloatBits;

PROCEDURE Add (f: Format;  READONLY a, b: Bits;  VAR r: Bits);
PROCEDURE Sub (f: Format;  READONLY a, b: Bits;  VAR r: Bits);
PROCEDURE Mul (f: Format;  READONLY a, b: Bits;  VAR r: Bits);
PROCEDURE Div (f: Format;  READONLY a, b: Bits;  VAR r: Bits);
(* r := a + b, a - b, a * b, a / b, rounded.  A finite value divided by
   zero is an infinity. *)

TYPE Order = { Less, Equal, Greater, Unordered };

PROCEDURE Compare (f: Format;  READONLY a, b: Bits): Order;
(* IEEE comparison: -0 and +0 are Equal; a NaN is Unordered with any
   value, itself included. *)

PROCEDURE IsZero  (f: Format;  READONLY a: Bits): BOOLEAN;
PROCEDURE IsNaN   (f: Format;  READONLY a: Bits): BOOLEAN;
PROCEDURE SignBit (f: Format;  READONLY a: Bits): BOOLEAN;

PROCEDURE Negate (f: Format;  READONLY a: Bits;  VAR r: Bits);
(* r := a with its sign bit changed: exact, for any a *)

PROCEDURE Convert (from: Format;  READONLY a: Bits;  to: Format;
                   VAR r: Bits);
(* r := a in the format 'to', rounded; exact if 'to' is the wider *)

PROCEDURE FromInt (READONLY i: TInt.Int;  f: Format;  VAR r: Bits);
(* r := the target integer i, rounded once *)

PROCEDURE Floor (f: Format;  READONLY a: Bits;  VAR r: Bits);
(* r := the largest integer not above a, which is always exact.  A zero
   gives +0, as a conversion to an integer and back does; an infinity or a
   NaN gives itself. *)

TYPE IntMode = { Trunc, Floor, Ceiling, Round };

PROCEDURE ToInt (f: Format;  READONLY a: Bits;  m: IntMode;
                 VAR i: TInt.Int): BOOLEAN;
(* i := a made an integer as 'm' says, Round taking ties to the even
   neighbour.  Returns FALSE if a is not a number or the integer is
   outside LONGINT's range. *)

END SoftFloat.
