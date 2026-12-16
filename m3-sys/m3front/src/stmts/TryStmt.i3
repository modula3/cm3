(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TryStmt.i3                                            *)
(* Last Modified On Fri Jun 24 09:32:46 PDT 1994 By kalsow     *)

INTERFACE TryStmt;

IMPORT Stmt, CG;

PROCEDURE Parse (): Stmt.T;

PROCEDURE InHandler (): BOOLEAN;
(* Returns "TRUE" if we're currently typechecking the body of a handler *)

PROCEDURE LoadInfoPtr ();
(* Load the address of the RT0.RaiseActivation record passed
   to the handler that's currently being compiled. *)

PROCEDURE PrepInfoPtr (): CG.Val;
(* In handler code that can be entered without an exception (FINALLY
   code, and an ELSE clause that an EXIT or RETURN reaches), return the
   address of the RT0.RaiseActivation record of the exception that
   entered it, or NIL if none did.  In other handler code, return NIL:
   LoadInfoPtr loads the address. *)

PROCEDURE PushHandler (info: CG.Var;  offset: INTEGER;   direct: BOOLEAN;
                       maybeCode := FALSE);
PROCEDURE PopHandler ();
(* Records the entry & exit from handler code.  'maybeCode' marks code
   that can be entered without an exception: its info then holds NIL or
   one of Marker's codes for EXIT and RETURN. *)

END TryStmt.
