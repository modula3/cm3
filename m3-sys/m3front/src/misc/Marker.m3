(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Marker.m3                                             *)
(* Last modified on Tue Jun 20 09:14:19 PDT 1995 by kalsow     *)
(* Last modified on Fri Jun 16 17:35:38 PDT 1995 by ericv      *)
(*      modified on Fri Feb 15 03:21:08 1991 by muller         *)

MODULE Marker;

IMPORT M3CG, Error, Type, Variable, ESet;
IMPORT MSIR, MSIRBuilder;

TYPE
  Kind = { zFINALLY, zFINALLYPROC, zLOCK, zEXIT, zTRY, zTRYELSE,
           zRAISES, zPROC};

  Frame = RECORD
    kind       : Kind;
    saved      : BOOLEAN;
    returnSeen : BOOLEAN;
    exitSeen   : BOOLEAN;
    invokeSeen : BOOLEAN;
    info       : M3CG.Var;
    start      : M3CG.Label;
    stop       : M3CG.Label;
    stopBody   : M3CG.Label;
    type       : Type.T;     (* kind = PROC *)
    variable   : Variable.T; (* kind = PROC *)
    tmp_result : M3CG.Var;     (* kind = PROC *)
    e_set      : ESet.T;     (* kind = RAISES, TRY *)
    callConv   : M3CG.CallingConvention;
    handler    : M3CG.Proc;
    h_level    : INTEGER;
    msirExit   : MSIR.Block; (* kind = EXIT: exit block; TRYELSE: ELSE code *)
    msirScope  : MSIR.Scope; (* kind = TRY, TRYELSE, FINALLY: the EH scope *)
  END;

VAR
  save_depth   : INTEGER  := 0;
  tos          : INTEGER  := 0;
  stack        : ARRAY [0..50] OF Frame;

(*---------------------------------------------------------- marker stack ---*)

<*INLINE*> PROCEDURE Pop () =
  BEGIN
    DEC (tos);
    IF (stack[tos].saved) THEN DEC (save_depth) END;
    <*ASSERT save_depth >= 0*>
  END Pop;

PROCEDURE PushFinally (l_start, l_stop, l_stopBody: M3CG.Label;  info: M3CG.Var;
                       msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zFINALLY, l_start, l_stop, info);
    WITH z = stack[tos - 1] DO
      z.stopBody  := l_stopBody;
      z.msirScope := msirScope;
    END;
  END PushFinally;

PROCEDURE PushLock (l_start, l_stop: M3CG.Label;  mutex: M3CG.Var) =
  BEGIN
    Push (Kind.zLOCK, l_start, l_stop, mutex);
  END PushLock;

PROCEDURE PushTry (l_start, l_stop, l_stopBody: M3CG.Label;  info: M3CG.Var;  ex: ESet.T;
                   msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zTRY, l_start, l_stop, info, ex);
    WITH z = stack[tos - 1] DO
      z.stopBody  := l_stopBody;
      z.msirScope := msirScope;
    END;
  END PushTry;

PROCEDURE PushTryElse (l_start, l_stop, l_stopBody: M3CG.Label;  info: M3CG.Var;
                       msirElse: MSIR.Block;  msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zTRYELSE, l_start, l_stop, info);
    WITH z = stack[tos - 1] DO
      z.stopBody  := l_stopBody;
      z.msirExit  := msirElse;
      z.msirScope := msirScope;
    END;
  END PushTryElse;

PROCEDURE PushExit (l_stop: M3CG.Label;  msirExit: MSIR.Block) =
  BEGIN
    Push (Kind.zEXIT, l_stop := l_stop);
    WITH z = stack[tos - 1] DO
      z.stopBody := l_stop;
      z.msirExit := msirExit;
    END;
  END PushExit;

PROCEDURE PushProcedure (t: Type.T; v: Variable.T; cc: M3CG.CallingConvention) =
  BEGIN
    <* ASSERT (t = NIL) = (v = NIL) *>
    Push (Kind.zPROC);
    WITH z = stack[tos - 1] DO
      z.type     := t;
      z.variable := v;
      z.callConv := cc;
    END;
  END PushProcedure;

PROCEDURE Push (k: Kind;  l_start, l_stop: M3CG.Label := M3CG.No_label;
                info: M3CG.Var := NIL;  ex: ESet.T := NIL) =
  BEGIN
    WITH z = stack[tos] DO
      z.kind       := k;
      z.saved      := FALSE;
      z.returnSeen := FALSE;
      z.exitSeen   := FALSE;
      z.invokeSeen := FALSE;
      z.start      := l_start;
      z.stop       := l_stop;
      z.info       := info;
      z.type       := NIL;
      z.variable   := NIL;
      z.tmp_result := NIL;
      z.e_set      := ex;
      z.callConv   := NIL;
      z.handler    := NIL;
      z.h_level    := 0;
      z.msirExit   := NIL;
      z.msirScope  := NIL;
    END;
    INC (tos);
  END Push;

PROCEDURE InvokeSeen () : BOOLEAN =
  BEGIN
    RETURN stack[tos - 1].invokeSeen;
  END InvokeSeen;

(*------------------------------------------------------ misc. predicates ---*)

PROCEDURE ExitOK (): BOOLEAN =
  BEGIN
    FOR i := tos - 1 TO 0 BY  -1 DO
      WITH z = stack[i] DO
        IF (z.kind = Kind.zTRYELSE) THEN
          Error.Warn (1, "EXIT will be caught by TRY EXCEPT ELSE clause");
        END;
        IF (z.kind = Kind.zEXIT) THEN RETURN TRUE END;
        IF (z.kind = Kind.zPROC) THEN RETURN FALSE END;
      END;
    END;
    RETURN FALSE;
  END ExitOK;

PROCEDURE ReturnOK (): BOOLEAN =
  BEGIN
    FOR i := tos - 1 TO 0 BY  -1 DO
      WITH z = stack[i] DO
        IF (z.kind = Kind.zTRYELSE) THEN
          Error.Warn (1, "RETURN will be caught by TRY EXCEPT ELSE clause");
        END;
        IF (z.kind = Kind.zPROC) THEN RETURN TRUE END;
      END;
    END;
    RETURN FALSE;
  END ReturnOK;

PROCEDURE ReturnVar (VAR(*OUT*) t: Type.T;  VAR(*OUT*) v: Variable.T) =
  BEGIN
    FOR i := tos - 1 TO 0 BY  -1 DO
      WITH z = stack[i] DO
        IF (z.kind = Kind.zPROC) THEN
          t := z.type;
          v := z.variable;
          RETURN;
        END;
      END;
    END;
    <* ASSERT FALSE *>
  END ReturnVar;

(*------------------------------------------------------- code generation ---*)


PROCEDURE EmitExitMSIR () =
  BEGIN
    FOR i := tos - 1 TO 0 BY -1 DO
      WITH z = stack[i] DO
        CASE z.kind OF
        | Kind.zEXIT, Kind.zTRYELSE =>
            MSIRBuilder.EmitGoto (z.msirExit, ARRAY OF MSIR.Value {});
            RETURN;
        | Kind.zPROC =>
            EXIT;
        ELSE (* FINALLY, LOCK, TRY, RAISES: the EH scopes see to them *)
        END;
      END;
    END;
    MSIRBuilder.Abandon ("EXIT not inside a loop in MSIR");
  END EmitExitMSIR;

PROCEDURE EmitReturnMSIR (v: MSIR.Value) =
  BEGIN
    FOR i := tos - 1 TO 0 BY -1 DO
      WITH z = stack[i] DO
        CASE z.kind OF
        | Kind.zTRYELSE =>
            (* the ELSE catches the RETURN; its value is dropped *)
            MSIRBuilder.EmitGoto (z.msirExit, ARRAY OF MSIR.Value {});
            RETURN;
        | Kind.zPROC =>
            EXIT;
        ELSE (* the EH scopes see to FINALLY and LOCK *)
        END;
      END;
    END;
    MSIRBuilder.EmitRet (v);
  END EmitReturnMSIR;

(*----------------------------------------------------------------- misc. ---*)

PROCEDURE Reset () =
  BEGIN
    save_depth   := 0;
    tos          := 0;
  END Reset;

BEGIN
END Marker.
