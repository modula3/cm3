(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: LoopStmt.m3                                           *)
(* Last modified on Fri Jun 24 12:28:38 PDT 1994 by kalsow     *)
(*      modified on Mon Oct 16 14:12:01 1989 by muller         *)

MODULE LoopStmt;

IMPORT M3CG, Scanner, Stmt, StmtRep, Marker, Token, CaptureAnalysis;
IMPORT MSIR, MSIRBuilder;

TYPE
  P = Stmt.T OBJECT
        body    : Stmt.T;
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
    Scanner.Match (TK.tLOOP);
    p.body := Stmt.Parse ();
    Scanner.Match (TK.tEND);
    RETURN p;
  END Parse;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  BEGIN
    Marker.PushExit (M3CG.No_label);
    Stmt.TypeCheck (p.body, cs);
    Marker.Pop ();
  END Check;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  VAR oc := Stmt.GetOutcome (p.body);
  BEGIN
    oc := oc - Stmt.Outcomes {Stmt.Outcome.FallThrough};
    IF (Stmt.Outcome.Exits IN oc) THEN
      oc := oc + Stmt.Outcomes {Stmt.Outcome.FallThrough}
               - Stmt.Outcomes {Stmt.Outcome.Exits};
    END;
    RETURN oc;
  END GetOutcome;

PROCEDURE CompileMSIR (p: P) =
  VAR
    headerBlock: MSIR.Block;
    exitBlock:   MSIR.Block;
  BEGIN
    headerBlock := MSIRBuilder.NewBlock ("loop.header");
    exitBlock   := MSIRBuilder.NewBlock ("loop.exit");
    MSIR.BuildBr (MSIRBuilder.CurrentBlock (), headerBlock,
                  ARRAY OF MSIR.Value{});
    MSIRBuilder.SetCurrentBlock (headerBlock);
    Marker.PushExit (msirExit := exitBlock);
    Stmt.CompileMSIR (p.body);
    Marker.Pop ();
    IF MSIRBuilder.InProc () AND NOT MSIRBuilder.CurrentBlockTerminated () THEN
      MSIR.BuildBr (MSIRBuilder.CurrentBlock (), headerBlock,
                    ARRAY OF MSIR.Value{});
    END;
    MSIRBuilder.SetCurrentBlock (exitBlock);
  END CompileMSIR;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Stmt.Capture (p.body, ca);
  END Capture;

BEGIN
END LoopStmt.
