(* Copyright (C) 1995, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Thu May  4 09:11:40 PDT 1995 by kalsow     *)
(*      modified on Thu Jun 25 18:20:47 PDT 1992 by muller     *)

UNSAFE MODULE RTStack;
IMPORT RTStackC;

REVEAL Frame  = UNTRACED BRANDED REF RECORD
    pc  : ADDRESS;
    sp  : ADDRESS;
    startIP : ADDRESS;
    endIP : ADDRESS;
  END;

PROCEDURE pc (f: Frame): ADDRESS =
  BEGIN
    RETURN f.pc;
  END pc;

PROCEDURE sp (f: Frame): ADDRESS =
  BEGIN
    RETURN f.sp;
  END sp;

PROCEDURE startIP (f: Frame): ADDRESS =
  BEGIN
    RETURN f.startIP;
  END startIP;

PROCEDURE endIP (f: Frame): ADDRESS =
  BEGIN
    RETURN f.endIP;
  END endIP;

PROCEDURE FlatCallback (closure: Closure; frame: Frame) =
  BEGIN
    closure (frame);
  END FlatCallback;

(* Call closure with current frame. *)
PROCEDURE CallWithCurrentFrame (closure: Closure) =
  BEGIN
    RTStackC.CallWithCurrentFrame (closure, FlatCallback);
  END CallWithCurrentFrame;

BEGIN
END RTStack.
