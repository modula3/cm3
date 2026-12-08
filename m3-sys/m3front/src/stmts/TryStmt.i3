(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: TryStmt.i3                                            *)
(* Last Modified On Fri Jun 24 09:32:46 PDT 1994 By kalsow     *)

INTERFACE TryStmt;

IMPORT Stmt, M3CG;

PROCEDURE Parse (): Stmt.T;

PROCEDURE InHandler (): BOOLEAN;
(* Returns "TRUE" if we're currently typechecking the body of a handler *)

PROCEDURE PushHandler (info: M3CG.Var;  offset: INTEGER;   direct: BOOLEAN);
PROCEDURE PopHandler ();
(* Records the entry & exit from handler code *)

END TryStmt.
