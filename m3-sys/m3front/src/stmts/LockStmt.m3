(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: LockStmt.m3                                           *)
(* Last modified on Fri Jun 24 15:50:01 PDT 1994 by kalsow     *)
(*      modified on Sun Jan 21 07:49:28 1990 by muller         *)

MODULE LockStmt;

IMPORT Expr, Mutex, Error, Type, Stmt, StmtRep, Token, Marker;
IMPORT M3CG, Target, M3RT, Scanner;
IMPORT MSIR, MSIRBuilder, CaptureAnalysis, TryFinStmt;
FROM Scanner IMPORT Match;

TYPE
  P = Stmt.T OBJECT
        mutex   : Expr.T;
        body    : Stmt.T;
        tail    : INTEGER;
      OVERRIDES
        check       := Check;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

PROCEDURE Parse (): Stmt.T =
  TYPE TK = Token.T;
  VAR p := NEW (P);
  BEGIN
    StmtRep.Init (p);
    Match (TK.tLOCK);
    p.mutex := Expr.Parse ();
    Match (TK.tDO);
    p.body := Stmt.Parse ();
    p.tail := Scanner.offset;
    Match (TK.tEND);
    RETURN p;
  END Parse;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR t: Type.T;
  BEGIN
    Expr.TypeCheck (p.mutex, cs);
    t := Expr.TypeOf (p.mutex);
    IF NOT Type.IsSubtype (t, Mutex.T) THEN
      Error.Msg ("expression must be a mutex");
    END;
    Marker.PushLock (M3CG.No_label, M3CG.No_label, NIL);
    Stmt.TypeCheck (p.body, cs);
    Marker.Pop ();
  END Check;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  BEGIN
    RETURN Stmt.GetOutcome (p.body);
  END GetOutcome;

PROCEDURE CompileMSIR (p: P) =
  (* LOCK mu DO body END  =  mu.acquire(); TRY body FINALLY mu.release() END,
     the TRY as EH scopes (D26).  M3RT.MUTEX_acquire and MUTEX_release are bit
     offsets; EmitMethodCall takes a pointer-slot index, so divide by
     Target.Address.pack. *)
  VAR mu: MSIR.Value;
  BEGIN
    IF NOT MSIRBuilder.InProc() THEN RETURN END;
    mu := Expr.CompileMSIR(p.mutex);
    IF mu = NIL THEN RETURN END;
    EVAL MSIRBuilder.EmitMethodCall(
           "", mu, M3RT.MUTEX_acquire DIV Target.Address.pack,
           MSIR.TVoid(), ARRAY OF MSIR.Value{}, "acquire",
           Type.GlobalUID(Expr.TypeOf(p.mutex)));
    IF NOT MSIRBuilder.InProc() THEN RETURN END;
    TryFinStmt.EmitFinallyMSIR(p.body, NIL, mu,
                               M3RT.MUTEX_release DIV Target.Address.pack,
                               Type.GlobalUID(Expr.TypeOf(p.mutex)), p.tail);
  END CompileMSIR;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (p.mutex, ca);
    Stmt.Capture (p.body,  ca);
  END Capture;

BEGIN
END LockStmt.
