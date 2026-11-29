(* Copyright (C) 1994, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* Last modified on Wed Oct 12 16:12:57 PDT 1994 by kalsow     *)

MODULE M3Backend;

IMPORT Text, Thread, Wr;

IMPORT M3C;
IMPORT LLGen; (* Could be a dummy.  See the m3makefile. *) 
IMPORT M3CG, Msg, Utils, NTObjFile, M3x86, M3ObjFile;
IMPORT M3CG_BinWr, M3CG_Ops, M3CG_Tee, M3CG_Wr, M3CG_MultiPass, M3ID;
IMPORT MSIR, MSIREmit, MSIRToM3CG, RTParams, Stdio, FileWr, OSError;
IMPORT Target; 

VAR
  obj_file : M3ObjFile.T := NIL;
  obj_wr   : Wr.T        := NIL;
  obj_name : TEXT        := NIL;
VAR
  log_wr   : Wr.T        := NIL;
  log_name : TEXT        := NIL;
VAR
  (* MSIR -> M3CG (D25), enabled by @M3msircg together with @M3m3front-msir:
     the front end's M3CG stream is recorded, and Close either lowers the
     unit's MSIR module into the C backend or replays the recording
     (per-module fallback).  @M3msircgverbose reports each unit's outcome
     on stderr; @M3msircgverbose=FILE appends it to FILE instead, which
     leaves stderr, and so a test's expected output, as without it. *)
  msir_rec : M3CG_MultiPass.T := NIL;
  msir_c   : M3CG.T           := NIL;
  msir_c_is_c := FALSE;  (* msir_c is the C backend *)
  (* @M3m3cgtext: also write the stream the C backend sees, as text, to
     <target>.m3cg. *)
  text_wr  : Wr.T        := NIL;
  text_name: TEXT        := NIL;
VAR
  ir_wr    : Wr.T        := NIL;
  ir_name  : TEXT        := NIL;

PROCEDURE TeeBinWr (cg: M3CG_Ops.Public; f_ir_name: TEXT): M3CG_Ops.Public =
  VAR result: M3CG_Ops.Public;
  BEGIN
    ir_name := f_ir_name;
    IF ir_name = NIL THEN RETURN cg END;
    IF Text.Equal (ir_name, "") THEN ir_name := NIL; RETURN cg END;
    ir_wr := Utils.OpenWriter (ir_name, fatal := FALSE);
    IF ir_wr = NIL THEN ir_name := NIL; RETURN cg END;
    result := M3CG_Tee.New (cg, M3CG_BinWr.New (ir_wr));
    RETURN result;
  END TeeBinWr;

(* EXPORTED: *)
PROCEDURE Open (library (* or program *): TEXT;
                source_base_name (* lacks .m3 or .i3 *): M3ID.T;
                target_wr: Wr.T;
                target_name (* Has suffix. *): TEXT;
                f_ir_name (* Has suffix .ic or .mc *): TEXT;
                backend_mode: Target.M3BackendMode_t;
                fromFront := TRUE
               ): M3CG.T =
  VAR cg: M3CG_Ops.Public := NIL;  tee := TRUE;
  BEGIN
    IF backend_mode = Target.M3BackendMode_t.C THEN
      (* C backend: *)
      cg := M3C.New (library, source_base_name, target_wr, target_name);
      (* cg.comment would not appear at the top because
       * earlier passes ignore it
       *)
      TRY
        Wr.PutText(target_wr, "// library:");
        Wr.PutText(target_wr, library);
        Wr.PutText(target_wr, "\n// source_base_name:");
        Wr.PutText(target_wr, M3ID.ToText(source_base_name));
        Wr.PutText(target_wr, "\n// target_name:");
        Wr.PutText(target_wr, target_name);
        Wr.PutText(target_wr, "\n");
      EXCEPT
      | Wr.Failure (args) =>
          Msg.FatalError (args, "unable to write IR file: ", f_ir_name);
      | Thread.Alerted =>
          Msg.FatalError (NIL, "unable to write IR file: ", f_ir_name);
      END;
    ELSIF backend_mode IN Target.BackendLlvmSet THEN
      (* LLVM backend: *)
      IF (Msg.level >= Msg.Level.Verbose) THEN
        log_name := target_name & "log";
        log_wr := Utils.OpenWriter (log_name, fatal := TRUE);
      END;
      cg := LLGen.New (log_wr,backend_mode);
    ELSIF backend_mode IN Target.BackendIntegratedSet THEN
      (* Integrated backend: *)
      <*ASSERT obj_file = NIL *>
      obj_file := NTObjFile.New ();
      obj_wr   := target_wr;
      obj_name := target_name;
      IF (Msg.level >= Msg.Level.Verbose) THEN
        log_name := target_name & "log";
        log_wr := Utils.OpenWriter (log_name, fatal := TRUE);
      END;
      cg := M3x86.New (log_wr, obj_file);
    ELSE
      (* m3cc backend, or a stand-alone LLVM translator: the binary M3CG
         file is the target. *)
      cg := M3CG_BinWr.New (target_wr);
      tee := FALSE;
    END;

    IF RTParams.IsPresent ("m3cgtext") AND tee THEN
      (* the M3CG text beside the target, for any back end *)
      text_name := target_name & ".m3cg";
      text_wr := Utils.OpenWriter (text_name, fatal := TRUE);
    END;

    IF fromFront AND MSIREmit.LowersM3CG () THEN
      (* MSIR -> M3CG (D25): record the CG walk's stream; Close lowers the
         unit's MSIR module into the backend, or replays the recording
         (per-unit fallback).  The text dump is written in Close:
         M3CG_Tee's labels come from next_label, which a replay does not
         call. *)
      msir_c := cg;
      msir_c_is_c := (backend_mode = Target.M3BackendMode_t.C);
      MSIREmit.SetDriverLowers (TRUE);
      msir_rec := NEW (M3CG_MultiPass.T).Init ();
      cg := msir_rec;
    ELSIF text_wr # NIL THEN
      cg := M3CG_Tee.New (cg, M3CG_Wr.New (text_wr));
    END;
    IF tee THEN RETURN TeeBinWr (cg, f_ir_name) END;
    RETURN cg;
  END Open;

(* @M3msircgskip=A,B,...: never lower units A, B, ... (to find which
   lowered unit breaks a program). *)
PROCEDURE Skipped (unit: TEXT): BOOLEAN =
  VAR list := RTParams.Value ("msircgskip");
  BEGIN
    IF list = NIL THEN RETURN FALSE END;
    list := "," & list & ",";
    RETURN Text.FindChar (list, ',') >= 0
       AND TextUtils_Find (list, "," & unit & ",");
  END Skipped;

PROCEDURE TextUtils_Find (t, sub: TEXT): BOOLEAN =
  VAR n := Text.Length (t);  k := Text.Length (sub);
  BEGIN
    FOR i := 0 TO n - k DO
      IF Text.Equal (Text.Sub (t, i, k), sub) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END TextUtils_Find;

(* Where @M3msircgverbose reports: NIL without it, stderr, or the file
   @M3msircgverbose=FILE names, opened to append. *)
PROCEDURE VerboseWr (): Wr.T =
  VAR file: TEXT;
  BEGIN
    IF NOT RTParams.IsPresent ("msircgverbose") THEN RETURN NIL END;
    file := RTParams.Value ("msircgverbose");
    IF file = NIL OR Text.Equal (file, "") THEN RETURN Stdio.stderr END;
    TRY
      RETURN FileWr.OpenAppend (file);
    EXCEPT OSError.E =>
      RETURN Stdio.stderr;
    END;
  END VerboseWr;

PROCEDURE obj_or (m: MSIR.Module): TEXT =
  BEGIN
    IF m = NIL THEN RETURN "(no MSIR module)" END;
    RETURN MSIR.ModuleName (m);
  END obj_or;

(* EXPORTED: *)
PROCEDURE Close (<*UNUSED*> cg: M3CG.T) =
  VAR m: MSIR.Module;  index: INTEGER;  why: Wr.T := NIL;
  BEGIN
    IF msir_rec # NIL THEN
      m := MSIREmit.LastModule ();
      why := VerboseWr ();
      IF m # NIL AND Skipped (MSIR.ModuleName (m)) THEN m := NIL END;
      IF why = NIL AND RTParams.IsPresent ("msircgstrict") THEN
        why := Stdio.stderr;
      END;
      IF m # NIL AND MSIRToM3CG.Lowerable (m, why) THEN
        IF text_wr # NIL THEN
          (* The text first, by a lowering of its own: it is complete even
             if the backend then fails, and needs no tee's label map. *)
          MSIRToM3CG.Lower (m, M3CG_Wr.New (text_wr));
          TRY Wr.Flush (text_wr) EXCEPT Wr.Failure, Thread.Alerted => END;
        END;
        MSIRToM3CG.Lower (m, msir_c);
      ELSE
        IF RTParams.IsPresent ("msircgstrict")
           AND NOT (m # NIL AND Skipped (MSIR.ModuleName (m))) THEN
          (* @M3msircgstrict: every unit must be lowered from MSIR. *)
          Msg.FatalError (NIL, "MSIR -> M3CG: unit not lowered: ", obj_or (m));
        END;
        (* A replay does not call next_label, but a backend that allocates
           labels itself (the integrated backend reserves a table entry per
           label) must know of the recorded ones first. *)
        IF NOT msir_c_is_c THEN
          EVAL msir_c.next_label (msir_rec.labels ());
        END;
        msir_rec.Replay (msir_c, index);
        IF text_wr # NIL THEN
          msir_rec.Replay (M3CG_Wr.New (text_wr), index);
        END;
      END;
      msir_rec := NIL;
      msir_c := NIL;
      IF why # NIL AND why # Stdio.stderr THEN
        TRY Wr.Close (why) EXCEPT Wr.Failure, Thread.Alerted => END;
      END;
    END;
    Utils.CloseWriter (text_wr, text_name);
    text_wr := NIL;
    text_name := NIL;
    IF obj_file # NIL THEN
      TRY
        NTObjFile.Dump (obj_file, obj_wr);
      EXCEPT Wr.Failure, Thread.Alerted =>
        Msg.FatalError (NIL, "problem writing object file: ", obj_name);
      END;
      obj_file := NIL;
      obj_wr   := NIL;
      obj_name := NIL;
    END;
    Utils.CloseWriter (log_wr, log_name);
    log_wr := NIL;
    log_name := NIL;
    Utils.CloseWriter (ir_wr, ir_name);
    ir_wr := NIL;
    ir_name := NIL;
  END Close;

BEGIN
END M3Backend.
