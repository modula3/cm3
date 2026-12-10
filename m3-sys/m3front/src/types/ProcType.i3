(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ProcType.i3                                           *)
(* Last Modified On Tue Dec 20 14:39:09 PST 1994 By kalsow     *)
(*      Modified On Wed Aug 29 02:55:06 1990 By muller         *)

INTERFACE ProcType;

IMPORT M3, M3ID, CG, Type, Value, CallExpr;

PROCEDURE Parse          (): Type.T;
PROCEDURE ParseSignature (name: M3ID.T;  cc: CG.CallingConvention;
                          explicitCC := FALSE): Type.T;
(* 'explicitCC': 'cc' was written as a calling-convention pragma, such as
   <*C*> or <*CALLBACK*>, on a procedure that is not EXTERNAL. *)

PROCEDURE NoteName (t: Type.T;  name: M3ID.T);
(* If 't' is a procedure type, it is declared as 'name': for messages. *)

PROCEDURE MethodSigAsProcSig (sig, objType: Type.T): Type.T;

PROCEDURE Is        (t: Type.T): BOOLEAN;
PROCEDURE NFormals  (t: Type.T): INTEGER;
PROCEDURE Formals   (t: Type.T): Value.T (*list*);
PROCEDURE Result    (t: Type.T): Type.T;
PROCEDURE ResultTypename (t: Type.T): M3ID.T;
PROCEDURE CGResult  (t: Type.T): CG.Type;
PROCEDURE Raises    (t: Type.T): M3.ExSet;
PROCEDURE Methods   (t: Type.T): CallExpr.MethodList;
PROCEDURE CallConv  (t: Type.T): CG.CallingConvention;

PROCEDURE LargeResult (t: Type.T): BOOLEAN;

PROCEDURE CByValue (t: Type.T;  VAR(*OUT*) why: TEXT): BOOLEAN;
(* TRUE if a VALUE formal or the result of the signature 't' is a record.
   C passes and returns a record by value, and Modula-3 by address; the
   back ends pass and return it as C does only in a direct call of an
   EXTERNAL procedure (#1539, #1218, #1655).  'why' then says which formal,
   e.g. "VALUE parameter 'p' is a record, which C passes by value".  A
   fixed array or a set goes by address to C as well: C takes an array as
   a pointer to its first element. *)

PROCEDURE IsCompatible (procSig, objectType, methodSig: Type.T): BOOLEAN;

PROCEDURE New (result: Type.T;  f0, f1, f2, f3, f4: Value.T := NIL): Type.T;
PROCEDURE SetMethods (t: Type.T;  m: CallExpr.MethodList);

END ProcType.
