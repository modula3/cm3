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
IMPORT M3CG_BinWr, M3CG_Once, M3CG_Ops, M3CG_Tee, M3CG_Wr, M3CG_DoNothing, M3ID;
IMPORT MSIR, MSIREmit, MSIRToM3CG, MSIRToC, RTParams, Stdio, FileWr, OSError;
IMPORT Target, Host; 

VAR
  obj_file : M3ObjFile.T := NIL;
  obj_wr   : Wr.T        := NIL;
  obj_name : TEXT        := NIL;
VAR
  log_wr   : Wr.T        := NIL;
  log_name : TEXT        := NIL;
VAR
  (* MSIR -> M3CG (D25), the default: the front end compiles each unit to
     MSIR only, its CG walk discarded into M3CG_DoNothing, and Close lowers
     the unit's MSIR module into the backend.  There is no fallback: a unit
     MSIR cannot lower is a fatal error.  @M3msircgverbose reports each
     unit's outcome on stderr; @M3msircgverbose=FILE appends it to FILE
     instead, which leaves stderr, and so a test's expected output, as
     without it. *)
  msir_on  := FALSE;
  msir_c   : M3CG.T           := NIL;
  (* @M3m3cgtext: also write the stream the C backend sees, as text, to
     <target>.m3cg. *)
  text_wr  : Wr.T        := NIL;
  text_name: TEXT        := NIL;
VAR
  ir_wr    : Wr.T        := NIL;
  ir_name  : TEXT        := NIL;
VAR
  (* @M3msirc, during MSIRToC's development (MSIR-design O24, decision 4):
     in the C backend mode, a unit MSIRToC can take is written as C by
     MSIRToC, and any other falls back, whole, to MSIRToM3CG and M3C.
     @M3msircstrict selects MSIRToC too, but with no fallback: a unit
     MSIRToC cannot take is a fatal error, with its reasons (O24 step 7a).
     MSIRToC lowers exception handling only for ex_frame (O24 decision 1),
     so @M3msircstrict is refused in an ex_stack configuration.
     @M3nomsirc is the way back to M3C wherever MSIRToC is selected: the
     units it names (@M3nomsirc=Text.m3,RT0.i3, or Foo for both Foo.i3
     and Foo.m3), or every unit if it names none, go through MSIRToM3CG and
     M3C, as if MSIRToC were not selected, also under @M3msircstrict.
     @M3msircverbose reports each unit's outcome and the reasons for a
     fallback on stderr; @M3msircverbose=FILE appends them to FILE.
     @M3msircallvolatile makes every local of a procedure that calls
     setjmp volatile (MSIRToC.allVolatile).
     @M3msircoutlinefinally moves FINALLY code that holds a TRY EXCEPT into a
     procedure of its own on every target, as under ex_seh
     (MSIRToC.outlineFinally), to test that under ex_frame.
     Under ex_seh (Target.Has_SEH: AMD64_NT and ARM64_NT with M3_EX_SEH;
     O24 decision 1 as amended) exceptions are structured exception
     handling in C, which only MSIRToC writes: every unit from the front
     end goes through MSIRToC, as under @M3msircstrict, whether or not
     @M3msirc or @M3msircstrict is given, and @M3nomsirc is refused.
     A configuration that sets M3_MSIRC (Target.MSIRC; O24 step 7i) has
     MSIRToC as its C back end: every unit as under @M3msircstrict, with
     @M3nomsirc still the way back to M3C; the Builder refuses it under
     ex_stack. *)
  c_wr     : Wr.T        := NIL;  (* the C unit, in the C backend mode *)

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

PROCEDURE BackEndError (msg: TEXT) =
  BEGIN
    Msg.Error (NIL, "code generator: ", msg);
  END BackEndError;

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
    typedC := FALSE;
    IF backend_mode = Target.M3BackendMode_t.C THEN
      (* C backend: *)
      IF fromFront AND Target.Has_stack_walker
         AND RTParams.IsPresent ("msircstrict") THEN
        Msg.FatalError (NIL, "@M3msircstrict: MSIRToC lowers exception ",
          "handling only under ex_frame, and this configuration is ex_stack;"
          & " build everything ex_frame (M3_EX_FRAME), or use @M3msirc");
      END;
      IF fromFront AND Target.Has_SEH AND RTParams.IsPresent ("nomsirc") THEN
        Msg.FatalError (NIL, "@M3nomsirc: this configuration is ex_seh ",
          "(structured exception handling in C, M3_EX_SEH), which only "
          & "MSIRToC writes; M3C cannot compile its units");
      END;
      cg := M3C.New (library, source_base_name, target_wr, target_name);
      c_wr := target_wr;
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
      (* LLVM backend: LLGen reads the front end's M3CG walk, which MSIR
         has replaced (D25 6b.2), so it can no longer compile source. *)
      IF fromFront THEN
        Msg.FatalError (NIL, "M3_BACKEND_MODE ",
          Target.BackendModeStrings[backend_mode],
          ": the integrated LLVM back ends are no longer supported;",
          " use the C back end (M3_BACKEND_MODE = \"C\")");
      END;
      IF (Msg.level >= Msg.Level.Verbose) THEN
        log_name := target_name & "log";
        log_wr := Utils.OpenWriter (log_name, fatal := TRUE);
      END;
      cg := M3CG_Once.New (LLGen.New (log_wr,backend_mode));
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
      cg := M3CG_Once.New (M3CG_BinWr.New (target_wr));
      tee := FALSE;
    END;

    (* The back end's own errors (M3x86's Err, for one) are reported, as
       they were when the front end's CG.Init gave the back end it drove
       Error.Msg; the back end that MSIRToM3CG drives had no handler. *)
    cg.set_error_handler (BackEndError);

    IF RTParams.IsPresent ("m3cgtext") AND tee THEN
      (* the M3CG text beside the target, for any back end *)
      text_name := target_name & ".m3cg";
      text_wr := Utils.OpenWriter (text_name, fatal := TRUE);
    END;

    IF fromFront AND MSIREmit.LowersM3CG () THEN
      (* MSIR -> M3CG (D25): the front end's CG walk goes nowhere; Close
         lowers the unit's MSIR module into the backend, and writes the
         text dump. *)
      (* The side IR file (-keep) is of the lowered stream, as the backend
         sees it. *)
      IF tee THEN cg := TeeBinWr (cg, f_ir_name) END;
      msir_c := cg;
      msir_on := TRUE;
      MSIREmit.SetDriverLowers (TRUE);
      RETURN M3CG_DoNothing.New ();
    ELSIF text_wr # NIL THEN
      cg := M3CG_Tee.New (cg, M3CG_Wr.New (text_wr));
    END;
    IF tee THEN RETURN TeeBinWr (cg, f_ir_name) END;
    RETURN cg;
  END Open;

(* Where @M3<param> reports (msircgverbose, msircverbose): NIL without it,
   stderr, or the file @M3<param>=FILE names, opened to append. *)
PROCEDURE VerboseWr (param := "msircgverbose"): Wr.T =
  VAR file: TEXT;
  BEGIN
    IF NOT RTParams.IsPresent (param) THEN RETURN NIL END;
    file := RTParams.Value (param);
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

(* The front end's -load_map (the default) and -No_load_map, as the CG
   walk printed the load map. *)
PROCEDURE LoadMap (): BOOLEAN =
  BEGIN
    RETURN Host.verbose OR Host.load_map;
  END LoadMap;

(* EXPORTED: Does @M3nomsirc send the unit to M3C? *)
PROCEDURE NoMSIRC (name, unit: TEXT): BOOLEAN =
  VAR list, item: TEXT;  i, j, n: INTEGER;
  BEGIN
    IF NOT RTParams.IsPresent ("nomsirc") THEN RETURN FALSE END;
    list := RTParams.Value ("nomsirc");
    IF list = NIL OR Text.Equal (list, "") THEN RETURN TRUE END;
    (* only the units named, comma-separated *)
    i := 0;  n := Text.Length (list);
    WHILE i <= n DO
      j := Text.FindChar (list, ',', i);
      IF j < 0 THEN j := n END;
      item := Text.Sub (list, i, j - i);
      IF Text.Equal (item, unit) OR Text.Equal (item, name) THEN
        RETURN TRUE;
      END;
      i := j + 1;
    END;
    RETURN FALSE;
  END NoMSIRC;

(* Is MSIRToC selected for m: @M3msirc, @M3msircstrict or M3_MSIRC, and m
   not one @M3nomsirc sends to M3C? *)
PROCEDURE MSIRToCFor (m: MSIR.Module): BOOLEAN =
  VAR unit: TEXT;  wr: Wr.T;
  BEGIN
    IF Target.Has_SEH THEN RETURN TRUE END;  (* ex_seh: MSIRToC only *)
    IF NOT (Target.MSIRC OR RTParams.IsPresent ("msirc")
            OR RTParams.IsPresent ("msircstrict")) THEN
      RETURN FALSE;
    END;
    IF m = NIL THEN RETURN TRUE END;
    unit := MSIRToC.UnitName (m);
    IF NOT NoMSIRC (MSIR.ModuleName (m), unit) THEN RETURN TRUE END;
    wr := VerboseWr ("msircverbose");
    IF wr # NIL THEN
      TRY
        Wr.PutText (wr, "msir-c: " & unit & " M3C: @M3nomsirc\n");
        IF wr = Stdio.stderr THEN Wr.Flush (wr) ELSE Wr.Close (wr) END;
      EXCEPT Wr.Failure, Thread.Alerted =>
      END;
    END;
    RETURN FALSE;
  END MSIRToCFor;

(* @M3msirc, @M3msircstrict, M3_MSIRC: write m as C with MSIRToC if it can
   take m.  FALSE if not, under @M3msirc, and m is then untouched, for
   MSIRToM3CG (MSIRToC.Lowerable); a fatal error under @M3msircstrict,
   M3_MSIRC and ex_seh. *)
PROCEDURE LowerC (m: MSIR.Module): BOOLEAN =
  VAR why: Wr.T;  ok: BOOLEAN;  strict: TEXT := NIL;
  BEGIN
    IF m = NIL THEN RETURN FALSE END;
    why := VerboseWr ("msircverbose");
    ok := MSIRToC.Lowerable (m, why);
    IF why # NIL AND why # Stdio.stderr THEN
      TRY Wr.Close (why) EXCEPT Wr.Failure, Thread.Alerted => END;
    END;
    IF Target.Has_SEH THEN
      strict := "ex_seh";
    ELSIF RTParams.IsPresent ("msircstrict") THEN
      strict := "@M3msircstrict";
    ELSIF Target.MSIRC THEN
      strict := "M3_MSIRC";
    END;
    IF NOT ok AND strict # NIL THEN
      IF why # Stdio.stderr THEN
        EVAL MSIRToC.Lowerable (m, Stdio.stderr);  (* say why *)
      END;
      Msg.FatalError (NIL, "MSIR -> C: unit not lowered (", strict, "): ",
                      MSIRToC.UnitName (m));
    END;
    IF ok THEN
      MSIRToC.allVolatile := RTParams.IsPresent ("msircallvolatile");
      MSIRToC.outlineFinally := RTParams.IsPresent ("msircoutlinefinally");
      MSIRToC.Lower (m, c_wr);
    END;
    RETURN ok;
  END LowerC;

(* EXPORTED: *)
PROCEDURE Close (<*UNUSED*> cg: M3CG.T;  ok := TRUE) =
  VAR m: MSIR.Module;  why: Wr.T := NIL;
  BEGIN
    IF msir_on AND NOT ok THEN
      (* The front end has reported the unit's errors; the driver discards
         the output. *)
      EVAL MSIREmit.LastModule ();
      msir_on := FALSE;
      msir_c := NIL;
    ELSIF msir_on THEN
      m := MSIREmit.LastModule ();
      IF c_wr # NIL AND MSIRToCFor (m) AND LowerC (m) THEN
        (* MSIRToC wrote the unit; M3C, given nothing, writes nothing *)
        typedC := TRUE;
      ELSE
        why := VerboseWr ();
        IF m = NIL OR NOT MSIRToM3CG.Lowerable (m, why) THEN
          IF why = NIL AND m # NIL THEN
            EVAL MSIRToM3CG.Lowerable (m, Stdio.stderr);  (* say why *)
          END;
          Msg.FatalError (NIL, "MSIR -> M3CG: unit not lowered: ", obj_or (m));
        END;
        IF text_wr # NIL THEN
          (* The text first, by a lowering of its own: it is complete even
             if the backend then fails, and needs no tee's label map. *)
          MSIRToM3CG.Lower (m, M3CG_Wr.New (text_wr), LoadMap ());
          TRY Wr.Flush (text_wr) EXCEPT Wr.Failure, Thread.Alerted => END;
        END;
        MSIRToM3CG.Lower (m, msir_c, LoadMap ());
        IF why # NIL AND why # Stdio.stderr THEN
          TRY Wr.Close (why) EXCEPT Wr.Failure, Thread.Alerted => END;
        END;
      END;
      msir_on := FALSE;
      msir_c := NIL;
    END;
    c_wr := NIL;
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
