(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: TFloat.i3                                             *)
(* Last Modified On Thu Mar 10 14:34:10 PST 1994 By kalsow     *)
(*      Modified On Thu May 20 08:20:38 PDT 1993 By muller     *)

INTERFACE TFloat;

(*  Modula-3 target description

    This interface provides simulations of the target machine's
    floating-point operations.

    Unless otherwise specified, the arithmetic operations defined
    below return TRUE if they succeed in producing a new target value,
    otherwise they return FALSE.
*)

(*  A value is held in the target's format, whatever the host's: REAL and
    LONGREAL are folded in the host's LONGREAL, each result rounded to the
    target's format, and a binary128 EXTENDED in software (SoftFloat), so
    a compiler whose own EXTENDED is binary64 folds AMD64_LINUX's
    EXTENDED exactly as one whose EXTENDED is binary128.  Every result is
    rounded to nearest, ties to even. *)

IMPORT Target;
FROM Target IMPORT Float, Precision, Int;

CONST
  ZeroR = Float { Precision.Short,    Target.FloatBits {0, ..} };
  ZeroL = Float { Precision.Long,     Target.FloatBits {0, ..} };
  ZeroX = Float { Precision.Extended, Target.FloatBits {0, ..} };

PROCEDURE New (READONLY chars: ARRAY OF CHAR;  pre: Precision;
                                                      VAR f: Float): BOOLEAN;
(* converts 'chars' to a floating point value with the specified
   precision.  Note: regardless of the precision, the exponent must
   be started by the character 'e'.  A value too large for the precision
   becomes an infinity, and one too small becomes zero. *)

PROCEDURE IsInfinite (READONLY f: Float): BOOLEAN;
(* 'f' is an infinity, of either sign *)

PROCEDURE Prec (READONLY f: Float): Precision;
(* returns the precision of 'f' *)

PROCEDURE Add (READONLY a, b: Float;  VAR f: Float): BOOLEAN;
(* returns 'a + b' unless there's an overflow *)

PROCEDURE Subtract (READONLY a, b: Float;  VAR f: Float): BOOLEAN;
(* returns 'a - b' unless there's an overflow *)

PROCEDURE Multiply (READONLY a, b: Float;  VAR f: Float): BOOLEAN;
(* returns 'a * b' unless there's an overflow *)

PROCEDURE Divide (READONLY a, b: Float;  VAR f: Float): BOOLEAN;
(* returns 'a / b' unless there's an overflow *)

PROCEDURE Mod (READONLY a, b: Float;  VAR f: Float): BOOLEAN;
(* returns 'a MOD b', a - b * FLOOR (a / b) with the floor a
   floating-point number, unless b is zero *)

PROCEDURE EQ (READONLY a, b: Float): BOOLEAN;
(* returns 'a = b' *)

PROCEDURE Identical (READONLY a, b: Float): BOOLEAN;
(* a and b are EQ and have the same sign.  0.0 and -0.0 are EQ, as IEEE
   has it, and are not Identical: they are different constants, with
   different bits, and 1.0 divided by the one is not 1.0 divided by the
   other. *)

PROCEDURE LT (READONLY a, b: Float): BOOLEAN;
(* returns 'a < b' unless there's an overflow *)

PROCEDURE LE (READONLY a, b: Float): BOOLEAN;
(* returns 'a <= b' unless there's an overflow *)

PROCEDURE FloatF (READONLY a: Float;  p: Precision;  VAR f: Float): BOOLEAN;
(* returns 'FLOAT (a, p)' unless there's an overflow *)

PROCEDURE Negate (READONLY a: Float;  VAR f: Float);
(* f := a with its sign changed, which is not zero less a: 0.0 - 0.0 is
   0.0, where -(0.0) is -0.0. *)

PROCEDURE ToLongreal (READONLY a: Float): LONGREAL;
(* a's value as a host LONGREAL: exact but for a binary128 EXTENDED, which
   is rounded *)

(* The integers below are target integers, whatever the host's INTEGER: a
   compiler hosted on a 32-bit machine still folds LONGINT exactly.  Each
   returns FALSE if the result is outside LONGINT's range (or a is not a
   number). *)

PROCEDURE FloatI (READONLY i: Int;  p: Precision;  VAR f: Float): BOOLEAN;
(* returns 'FLOAT (i, p)' unless there's an overflow *)

PROCEDURE Trunc   (READONLY a: Float;  VAR r: Int): BOOLEAN;
(* returns 'TRUNC(a)' *)

PROCEDURE Round   (READONLY a: Float;  VAR r: Int): BOOLEAN;
(* returns 'ROUND(a)'; ties go to the even neighbour (FloatMode.RoundDefault) *)

PROCEDURE Floor   (READONLY a: Float;  VAR r: Int): BOOLEAN;
(* returns 'FLOOR(a)' *)

PROCEDURE Ceiling (READONLY a: Float;  VAR r: Int): BOOLEAN;
(* returns 'CEILING(a)' *)

PROCEDURE ToChars (READONLY f: Float;  VAR buf: ARRAY OF CHAR): INTEGER;
(* converts 'f' to a printable string in 'buf'.  Returns the
   number of characters in the string.  Returns -1 if 'buf' is too short.
   The string is Convert.Style.Sci, with 13 digits after the point and
   exponent 'E' for REAL, 17 and 'D' for LONGREAL, and 36 and 'X' for
   EXTENDED: what Convert writes for the value on a host that has its
   format.  Every digit string reads back as 'f'. *)

PROCEDURE ToCharsX (READONLY f: Float;  digits: CARDINAL;
                    VAR buf: ARRAY OF CHAR): INTEGER;
(* converts 'f''s value, whatever its precision, to the string that
   Convert.FromExtended (buf, v, digits, Convert.Style.Sci) writes for it
   on a host whose EXTENDED holds it exactly, with exponent 'X'.  Returns
   the number of characters, or -1 if 'buf' is too short. *)

TYPE Byte = [0..255];

PROCEDURE ToBytes (READONLY f: Float;  VAR buf: ARRAY OF Byte): INTEGER;
(* converts 'f' to an array of bytes in 'buf': its IEEE encoding, least
   significant byte first.  Returns the number of bytes in 'buf'.  Returns
   -1 if 'buf' is too short. *)

PROCEDURE FromBytes (READONLY buf: ARRAY OF Byte; p: Precision; VAR f: Float);
(* converts the array of bytes in 'buf' to a float 'f' with
   precision 'p'. *)

END TFloat.
