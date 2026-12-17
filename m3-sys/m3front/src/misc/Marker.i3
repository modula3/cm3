(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Marker.i3                                             *)
(* Last Modified On Wed Oct 25 11:39:40 PDT 1995 by ericv      *)
(*      Modified On Fri May 19 07:41:46 PDT 1995 by kalsow     *)
(*      Modified On Sat Jun 10 18:44:15 PDT 1989 by muller     *)

INTERFACE Marker;

IMPORT CG, Type, Variable, ESet, Expr, M3RT;

CONST
  Return_exception = -1;
  Exit_exception = -2;

PROCEDURE Pop ();
PROCEDURE InvokeSeen () : BOOLEAN;
PROCEDURE Invoked ();
PROCEDURE Excepts() : ESet.EList;

(* pop to top scope. *)

PROCEDURE SaveFrame ();
(* mark and save the top scope so it can be emitted in the
   global table of scopes *)

(* TRY-EXCEPT *)
PROCEDURE PushTry     (l_start, l_stop, l_stopBody: CG.Label;  info: CG.Var;  ex: ESet.T); 
PROCEDURE PushTryElse (l_start, l_stop, l_stopBody: CG.Label;  info: CG.Var);

(* TRY-FINALLY *)
PROCEDURE PushFinally     (l_start, l_stop, l_stopBody: CG.Label;  info: CG.Var);
PROCEDURE PushFinallyProc (l_start, l_stop: CG.Label;  info: CG.Var;
                           handler: CG.Proc;  h_level: INTEGER);
PROCEDURE PopFinally      (VAR(*OUT*) returnSeen, exitSeen: BOOLEAN);

(* LOCK-END *)
PROCEDURE PushLock (l_start, l_stop: CG.Label;  mutex: CG.Var);

(* LOOP-EXIT *)
PROCEDURE PushExit (l_stop: CG.Label);
PROCEDURE ExitOK   (): BOOLEAN;

(* TRY-PASSING (RAISES) *)
PROCEDURE PushRaises (l_start, l_stop: CG.Label;  ex: ESet.T;  info: CG.Var;
                      l_stopBody: CG.Label := CG.No_label);
(* A procedure's RAISES clause.  Under a stack walker, 'l_stopBody' is the
   label of the code that checks an exception leaving the procedure against
   the clause, with its activation in 'info', and 'l_stop' that of its
   landing pad; NextHandler then treats the clause as a handler.  Without
   a stack walker, 'info' is the RAISES frame and 'l_stopBody' is unused. *)

(* PROCEDURE-RETURN *)
PROCEDURE PushProcedure (t: Type.T;  v: Variable.T;  cc: CG.CallingConvention);
PROCEDURE ReturnVar     (VAR(*OUT*) t: Type.T;  VAR(*OUT*) v: Variable.T);
PROCEDURE ReturnOK      (): BOOLEAN;

(* code generation *)
PROCEDURE EmitExit ();
PROCEDURE AllocReturnTemp ();
PROCEDURE EmitReturn (expr: Expr.T;  fromFinally: BOOLEAN);
PROCEDURE EmitScopeTable (doEmit : BOOLEAN := FALSE): INTEGER;
PROCEDURE EmitExceptionTest (signature: Type.T;  need_value: BOOLEAN): CG.Val;
PROCEDURE NextHandler (VAR(*OUT*) handler: CG.Label;
                       VAR(*OUT*) handler_body: CG.Label;
                       VAR(*OUT*) info: CG.Var): BOOLEAN;
PROCEDURE PushFrame (frame: CG.Var;  class: M3RT.HandlerClass);
PROCEDURE PopFrame (frame: CG.Var);
(* generate code to link and unlink 'frame' from the global
   stack of exception frames *)

PROCEDURE DeclareCatchInfo (): CG.Var;
PROCEDURE CatchActivation (handler: CG.Label;
                           READONLY catches: ARRAY OF CG.TypeUID;
                           info: CG.Var);
PROCEDURE PassCaught (from, to: CG.Var);
PROCEDURE LoadCaught (info: CG.Var);
(* Under a stack walker (ex_stack), the info of a TRY, TRY-FINALLY, LOCK or
   checked RAISES clause is two words.  The first is NIL, or a code above,
   or the address of the activation of the exception its landing pad
   caught: the heap copy that RTExStack.Raise threw.  The second is that
   activation's argument.  The frame, which the collector scans as an
   ambiguous root, so pins the activation, and keeps the argument alive,
   which the activation's untraced argument word does not.

   CatchActivation generates the landing pad (CG.Landing_pad), which takes
   the address of the activation in flight, and stores it and its argument
   in 'info'.  PassCaught hands both words to an enclosing handler in the
   same procedure.  LoadCaught pushes the activation's address, for
   ResumeRaise, having stored the argument from 'info' back into it: the
   argument is then live in the frame for as long as the handler holds the
   activation, including across a FINALLY clause that raises and handles
   exceptions of its own. *)

PROCEDURE SetLock (acquire: BOOLEAN;  var: CG.Var;  offset: INTEGER);
(* generate the call to acquire or release a mutex *)

PROCEDURE CaptureState (frame: CG.Var;  jmpbuf: CG.Var;  handler: CG.Label);
(* frame.jmpbuf = jmpbuf
   if (setjmp(jmpbuf)) goto handler
   or
   if (sigsetjmp(jmpbuf, 0)) goto handler
*)

PROCEDURE Reset ();

END Marker.
