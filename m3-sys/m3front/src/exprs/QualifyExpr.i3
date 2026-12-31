(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: QualifyExpr.i3                                        *)
(* Last Modified On Fri Jun 24 08:57:39 PDT 1994 By kalsow     *)
(*      Modified On Sat Aug 18 01:13:38 1990 By muller         *)

INTERFACE QualifyExpr;

IMPORT M3ID, Expr, Value, Type, MSIR, MSIRBitLoc;

PROCEDURE New (a: Expr.T;  id: M3ID.T): Expr.T;

PROCEDURE Split (e: Expr.T; VAR v: Value.T): BOOLEAN;

PROCEDURE SplitQID (e: Expr.T; VAR module, item: M3ID.T): BOOLEAN;

PROCEDURE MethodType (e: Expr.T): Type.T;

TYPE ArgsMSIR = OBJECT
    modes: REF ARRAY OF MSIR.ParamMode := NIL;
  METHODS
    compile (): REF ARRAY OF MSIR.Value;
  END;
(* The caller's explicit actuals for CompileMethodCall; compile returns
   NIL after an Abandon.  modes are their modes (MSIRType.ArgModes), or
   NIL if unknown. *)

PROCEDURE CompileMethodCall (e: Expr.T;  args: ArgsMSIR;
                             resultType: Type.T;
                             VAR(*OUT*) result: MSIR.Value): BOOLEAN;
(* If e is a method designator, obj.m or the static T.m, emit the call and
   return TRUE with its raw result (NIL after an Abandon): evaluate the
   receiver (obj.m), then args.compile(), then dispatch through the vtable
   (obj.m) or T's default methods (T.m, whose receiver is the first explicit
   actual).  FALSE, emitting nothing, if e is not a method. *)

PROCEDURE FieldByteAddr (e: Expr.T): MSIR.Value;
(* The raw byte address of a record-field access whose BIT OFFSET is
   byte-aligned, regardless of the field's bit WIDTH — for ADR of a packed
   field (ADR(r.f) where f: BITS 23 FOR ... starts on a byte boundary),
   which has a well-defined address but no loadable/storable lvalue.
   Returns NIL when e is not such an access. *)

PROCEDURE UnitLoc (e: Expr.T;  VAR loc: MSIRBitLoc.T): BOOLEAN;
(* If e is a packed ordinal field of whole bytes that no one load or store
   of its own size does for (24 bits, or 16 at an odd byte), and it has a
   unit (MSIRBitLoc), then loc is its location, for a load or a store of its
   value.  Otherwise FALSE, emitting nothing.  Expr.BitLoc is FALSE for such
   a field: it has a byte address, which a VAR parameter can take. *)

PROCEDURE UnitOf (fields: Value.T;  align, first, end: INTEGER;
                  offset, width: INTEGER): INTEGER;
(* The unit (MSIRBitLoc) for the width bits at bit offset of storage that is
   aligned to align bits, or 0 if they are in one byte or have none.  It is
   the smallest that is in the storage's bits first to end - 1 and that
   holds none of an unpacked field: another thread may store to one of
   those without a lock on this field, but two packed fields that are in
   one word need the same lock.  The offsets of the fields, a list, are
   from first. *)

END QualifyExpr.
