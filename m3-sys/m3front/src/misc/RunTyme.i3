(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* This interface provides handle on the runtime procedures
   that the compiler calls directly. *)

INTERFACE RunTyme;

IMPORT M3ID, Module, Procedure, MSIR;

TYPE
  Hook = {
    CheckIsType, ScanTypecase,
    RaiseEx, ResumeRaiseEx, CheckRaisesEx, PushEFrame, PopEFrame,
    Concat, MultiCat,
    NewTracedObj, NewTracedRef, NewTracedArray,
    NewUntracedObj, NewUntracedRef, NewUntracedArray,
    DisposeRef, DisposeObj,
    Abort, AssertFailed, DebugMsg,
    TextLitInfo, TextLitGetChar, TextLitGetWideChar,
    TextLitGetChars, TextLitGetWideChars,
    CheckLoadTracedRef, CheckLoadTracedBlock, CheckStoreTraced, NoOp,
    RegisterCoverage
  };

PROCEDURE Import ();
(* Import the standard interfaces containing runtime hooks. *)

PROCEDURE Bind (dest: Module.T;  VAR runtime: Module.T;  VAR id: M3ID.T);
(* bind the runtime interface as an import of 'dest' *)

PROCEDURE LookUpProc (h: Hook): Procedure.T;
(* return a handle on the procedure that implements hook 'h' *)

PROCEDURE HookProc (h: Hook): MSIR.Proc;
(* MSIR: the procedure that implements hook 'h' (Procedure.CGProc), for a
   call of it; NIL if it cannot be found or MSIR is not enabled.  Usage in
   the compileMSIR methods:
     proc := RunTyme.HookProc (RunTyme.Hook.Foo);
     IF proc = NIL THEN RETURN NIL END;
     EVAL MSIRBuilder.EmitCall ("", proc, args); *)

PROCEDURE Reset ();

END RunTyme.
