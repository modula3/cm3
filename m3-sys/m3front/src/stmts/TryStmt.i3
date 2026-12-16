(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TryStmt.i3                                            *)
(* Last Modified On Fri Jun 24 09:32:46 PDT 1994 By kalsow     *)

INTERFACE TryStmt;

IMPORT Stmt, M3CG, MSIR;

PROCEDURE Parse (): Stmt.T;

PROCEDURE InHandler (): BOOLEAN;
(* Returns "TRUE" if we're currently typechecking the body of a handler *)

PROCEDURE PushHandler (info: M3CG.Var;  offset: INTEGER;   direct: BOOLEAN);
PROCEDURE PopHandler ();
(* Records the entry & exit from handler code *)

PROCEDURE PushHandlerMSIR (actSlot: MSIR.Value);
(* Records the entry to handler code while its MSIR is built; PopHandler
   records the exit.  'actSlot' says where Compiler.ThisException finds
   the activation there: for an ELSE clause, which EXIT and RETURN in its
   TRY body reach too, a slot that holds the activation if an exception
   entered it, else NIL; for handler and FINALLY code, NIL: the
   handler.activation of the nearest enclosing handler or FINALLY code. *)

PROCEDURE ActivationMSIR (): MSIR.Value;
(* What Compiler.ThisException gives in the handler code being built. *)

END TryStmt.
