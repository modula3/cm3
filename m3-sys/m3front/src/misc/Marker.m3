(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Marker.m3                                             *)
(* Last modified on Tue Jun 20 09:14:19 PDT 1995 by kalsow     *)
(* Last modified on Fri Jun 16 17:35:38 PDT 1995 by ericv      *)
(*      modified on Fri Feb 15 03:21:08 1991 by muller         *)

MODULE Marker;

IMPORT Error, Type, Variable;
IMPORT MSIR, MSIRBuilder;

TYPE
  Kind = { zFINALLY, zLOCK, zEXIT, zTRY, zTRYELSE, zPROC };

  Frame = RECORD
    kind       : Kind;
    type       : Type.T;     (* kind = PROC *)
    variable   : Variable.T; (* kind = PROC *)
    msirExit   : MSIR.Block; (* kind = EXIT: exit block; TRYELSE: ELSE code *)
    msirScope  : MSIR.Scope; (* kind = TRY, TRYELSE, FINALLY: the EH scope *)
  END;

VAR
  tos          : INTEGER  := 0;
  stack        : ARRAY [0..50] OF Frame;

(*---------------------------------------------------------- marker stack ---*)

<*INLINE*> PROCEDURE Pop () =
  BEGIN
    DEC (tos);
  END Pop;

PROCEDURE PushFinally (msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zFINALLY);
    stack[tos - 1].msirScope := msirScope;
  END PushFinally;

PROCEDURE PushLock () =
  BEGIN
    Push (Kind.zLOCK);
  END PushLock;

PROCEDURE PushTry (msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zTRY);
    stack[tos - 1].msirScope := msirScope;
  END PushTry;

PROCEDURE PushTryElse (msirElse: MSIR.Block;  msirScope: MSIR.Scope) =
  BEGIN
    Push (Kind.zTRYELSE);
    WITH z = stack[tos - 1] DO
      z.msirExit  := msirElse;
      z.msirScope := msirScope;
    END;
  END PushTryElse;

PROCEDURE PushExit (msirExit: MSIR.Block) =
  BEGIN
    Push (Kind.zEXIT);
    stack[tos - 1].msirExit := msirExit;
  END PushExit;

PROCEDURE PushProcedure (t: Type.T; v: Variable.T) =
  BEGIN
    <* ASSERT (t = NIL) = (v = NIL) *>
    Push (Kind.zPROC);
    WITH z = stack[tos - 1] DO
      z.type     := t;
      z.variable := v;
    END;
  END PushProcedure;

PROCEDURE Push (k: Kind) =
  BEGIN
    WITH z = stack[tos] DO
      z.kind       := k;
      z.type       := NIL;
      z.variable   := NIL;
      z.msirExit   := NIL;
      z.msirScope  := NIL;
    END;
    INC (tos);
  END Push;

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


PROCEDURE EmitExit () =
  BEGIN
    FOR i := tos - 1 TO 0 BY -1 DO
      WITH z = stack[i] DO
        CASE z.kind OF
        | Kind.zEXIT, Kind.zTRYELSE =>
            MSIRBuilder.EmitGoto (z.msirExit, ARRAY OF MSIR.Value {});
            RETURN;
        | Kind.zPROC =>
            EXIT;
        ELSE (* FINALLY, LOCK, TRY: the EH scopes see to them *)
        END;
      END;
    END;
    MSIRBuilder.Abandon ("EXIT not inside a loop in MSIR");
  END EmitExit;

PROCEDURE EmitReturn (v: MSIR.Value) =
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
  END EmitReturn;

(*----------------------------------------------------------------- misc. ---*)

PROCEDURE Reset () =
  BEGIN
    tos          := 0;
  END Reset;

BEGIN
END Marker.
