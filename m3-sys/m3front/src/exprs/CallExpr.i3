(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: CallExpr.i3                                           *)
(* Last Modified On Tue Jun 20 15:17:26 PDT 1995 By kalsow     *)
(*      Modified On Thu Jun 15 10:59:14 PDT 1995 By ericv      *)
(*      Modified On Fri Aug  3 02:44:12 1990 By muller         *)

INTERFACE CallExpr;

(* NOTE: Notwithstanding its name, this interface handles only
         calls on builtin procedures.
*)
IMPORT Expr, Type, Target, MSIR, MSIRBitLoc, CaptureAnalysis;

PROCEDURE New (proc: Expr.T;  args: Expr.List): Expr.T;

(*******************************************************************)

TYPE
  T <: T_;
  T_ = Expr.T OBJECT
         proc   : Expr.T;
         args   : Expr.List;
         hasError : BOOLEAN := FALSE;
       END;

TYPE
  MethodList <: REFANY;

TYPE
  Typer        = PROCEDURE (t: T): Type.T;
  Visitor      = PROCEDURE (t: T);
  TypeChecker  = PROCEDURE (t: T;  VAR cs: Expr.CheckState);
  Evaluator    = PROCEDURE (t: T): Expr.T;
  Bounder      = PROCEDURE (t: T;  VAR min, max: Target.Int);
  Predicate    = PROCEDURE (t: T;  traced := FALSE): BOOLEAN;
  NoteWriter   = PROCEDURE (t: T);
  BuiltinAlign = PROCEDURE (t: T): Type.BitAlignT;
  Capturer       = PROCEDURE (t: T;  ca: CaptureAnalysis.T);
  Compiler       = PROCEDURE (t: T): MSIR.Value;
  CompilerLV     = PROCEDURE (t: T;  VAR container: MSIR.Value): MSIR.Value;
  CompilerBitLoc = PROCEDURE (t: T;  VAR loc: MSIRBitLoc.T): BOOLEAN;

PROCEDURE NewMethodList
  (minArgs      : INTEGER;
   maxArgs      : INTEGER;
   functional   : BOOLEAN;
   keywords     : BOOLEAN;
   strict       : BOOLEAN;
   fixedType    : Type.T;
   typeOf       : Typer;
   repTypeOf    : Typer;
   need_addr    : Visitor;
   checker      : TypeChecker;
   compiler     : Compiler;
   compilerLV   : CompilerLV;
   evaluator    : Evaluator;
   bounder      : Bounder;
   isWritable   : Predicate;
   isDesignator : Predicate;
   noteWriter   : NoteWriter;
   builtinAlign : BuiltinAlign := BuiltinAlignDefault;
   compilerBitLoc : CompilerBitLoc := NIL;
   capturer     : Capturer := NIL
  ): MethodList;
(* compilerLV may be NIL: the builtin is not a designator.  compilerBitLoc
   is for a builtin that can be a designator with no byte address (LOOPHOLE
   of a sub-byte field or element): its Expr.BitLoc.  capturer is its
   Expr.Capture, NIL if it reads every argument. *)

PROCEDURE Is (e: Expr.T): BOOLEAN;
PROCEDURE IsCallOn (e: Expr.T;  m: MethodList): BOOLEAN;
(* TRUE iff e is a call on the builtin whose method list is m. *)
PROCEDURE IsNever        (t: T;  lhs: BOOLEAN): BOOLEAN;
PROCEDURE IsAlways       (t: T): BOOLEAN;
PROCEDURE NoValue        (t: T): Expr.T;
PROCEDURE NoBounds       (t: T;  VAR min, max: Target.Int);
PROCEDURE NotAddressable (t: T);
PROCEDURE NotWritable    (t: T);
PROCEDURE BuiltinAlignDefault (t: T): Type.BitAlignT;

END CallExpr.
