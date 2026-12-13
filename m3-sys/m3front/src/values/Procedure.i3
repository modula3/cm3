(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Procedure.i3                                          *)
(* Last Modified On Tue Dec 20 14:55:57 PST 1994 By kalsow     *)
(*      Modified On Tue Oct  9 23:46:24 1990 By muller         *)

INTERFACE Procedure;

IMPORT Value, Type, CallExpr, Decl, Scope, CaptureAnalysis, Variable, Module;
IMPORT MSIR, MSIRBuilder;

TYPE T <: Value.T;

PROCEDURE ParseDecl (READONLY att: Decl.Attributes;
                     headerOnly: BOOLEAN := FALSE);

PROCEDURE HasBody     (t: T): BOOLEAN;
PROCEDURE IsNested    (t: T): BOOLEAN;

PROCEDURE DefinePredefined
                 (name      : TEXT;
                  methods   : CallExpr.MethodList;
                  reserved  : BOOLEAN;
                  signature : Type.T := NIL;
                  assignable: BOOLEAN := FALSE);

PROCEDURE CheckBody (t: T;  VAR cs: Value.CheckState);

PROCEDURE CheckExternalValue (t: Value.T);
(* 't' is used as a procedure value, not called: warn if it is an
   EXTERNAL procedure that passes or returns a record by value, which only
   a direct call does as C does (#1655). *)

PROCEDURE IsEqual    (a, b: Value.T): BOOLEAN;
PROCEDURE NoteExport (impl, intf: Value.T);

PROCEDURE Reset ();

PROCEDURE CGName (t: T): MSIR.Proc;
(* return a back-end reference to the procedure 't' (or its implementation
   peer), marked used and declared: its definition, if the unit has begun
   it, else a stub (MSIRBuilder.ImportProc, made once), which a definition
   later in the unit fills in.  NIL, with the procedure abandoned, if its
   signature has no translation. *)

PROCEDURE NoteUsedMSIR (t: Value.T);
(* As Load, minus the code: mark t (or its implementation peer) used and
   declare it, so an imported procedure used as a value gets its version
   stamp. *)

PROCEDURE CheckValueUse (t: Value.T): BOOLEAN;
(* t is used as a value, not called: report it if it is a builtin
   operation, which is not a procedure, or a predefined procedure that
   cannot be passed or assigned.  TRUE if it is a procedure value. *)

PROCEDURE PreRegisterScopeCapturesMSIR (scope: Scope.T);

(* Pre-register (to a fixpoint) the capture list of every nested procedure
   declared in `scope`, before any of their bodies are compiled, so a proc used
   as a value by an earlier-compiled sibling gets a closure shim with the right
   capture args.  GenBodyMSIR does this for a procedure's own scope; BlockStmt.
   CompileMSIR calls it for a local-procedure block scope (p035 group O: a
   block-local `bar` capturing `i`, used as a value by `foo` compiled first). *)

PROCEDURE DeferDeclaration (s: Scope.T;  d: Module.Declaration): BOOLEAN;
(* MSIR: if s is the scope of the procedure being declared (its formals and
   locals), hold d for the start of the procedure's body, where its formals
   and locals are bound, and return TRUE; otherwise return FALSE. *)

PROCEDURE FrameVar (t: T): Variable.T;
(* For a procedure t declared in another procedure, the hidden variable of
   the scope t is declared in, whose address stands for an activation of
   that scope; NIL if t is not nested.  MSIR's closures hold it (MSIRBuilder.
   BuildClosureValue), and a procedure that names t from another procedure
   captures it (t's capture method). *)

PROCEDURE CaptureCallee (t: Value.T;  ca: CaptureAnalysis.T);
(* A call of t, named as the callee: if t is nested, its captures (its
   lambda-lifted capture parameters under MSIR, as last computed by the
   MSIR walk) other than globals, which the calling procedure passes on, so
   it captures them too.  Unlike t's capture method, not the hidden variable
   of t's scope: a direct call builds no closure. *)

PROCEDURE CapturesMSIR (t: T): REF ARRAY OF MSIRBuilder.Capture;
(* t's Captures, as the builder takes them (MSIRBuilder.Capture), for a
   call of t or a closure of it; NIL if it has none.  Their types are
   translated in order. *)

END Procedure.
