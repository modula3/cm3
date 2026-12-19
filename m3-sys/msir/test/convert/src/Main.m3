MODULE Main;
(* MSIR's convert between integers (MSIR.BuildConvert; Tony, 2026-12-19):
   to a wider type it extends by the SOURCE type's signedness, i1 and the
   unsigned kinds by zero, the signed kinds by sign.  m3front never emits
   such a convert (it widens with zext and sext), so no Modula-3 program
   reaches the case: this builds one procedure per source type by hand,
   F_<t> (v: t): i64 = convert v to i64, lowers the module through
   MSIRToLLVM, MSIRToC and MSIRToM3CG, and checks how each widens.
   A convert of an integer narrower than an address to an address extends
   by the same rule (Tony, 2026-12-20): G_<t> (v: t): ptr = convert v to
   ptr, checked the same way. *)
IMPORT MSIR, MSIRToLLVM, MSIRToC, MSIRToM3CG, M3CG_Wr, Target, TextWr, Wr,
       IO, Text, Process, Params, Fmt, FileWr;

TYPE Src = RECORD name: TEXT;  t: MSIR.T;  zero: BOOLEAN END;

VAR failed := 0;

PROCEDURE Sources (): REF ARRAY OF Src =
  VAR s := NEW (REF ARRAY OF Src, 6);
  BEGIN
    s[0] := Src {"i1", MSIR.TI1 (), TRUE};
    s[1] := Src {"w8", MSIR.TW (8), TRUE};
    s[2] := Src {"w32", MSIR.TW (32), TRUE};
    s[3] := Src {"enum", MSIR.TEnum ("CV.E", 8, ARRAY OF TEXT {"A", "B"}), TRUE};
    s[4] := Src {"i8", MSIR.TI (8), FALSE};
    s[5] := Src {"i32", MSIR.TI (32), FALSE};
    RETURN s;
  END Sources;

PROCEDURE Build (READONLY src: ARRAY OF Src): MSIR.Module =
  VAR m := MSIR.NewModule ("CV");  p: MSIR.Proc;  b: MSIR.Block;
  BEGIN
    FOR k := 0 TO LAST (src) DO
      p := MSIR.NewProc ("F_" & src[k].name, ARRAY OF MSIR.Param {
             MSIR.Param {name := "a.v", type := src[k].t,
                         mode := MSIR.ParamMode.ByValue}}, MSIR.TI (64));
      b := MSIR.NewBlock ("entry", ARRAY OF MSIR.BlockParam {});
      MSIR.ModuleAddProc (m, p);
      MSIR.ProcAddBlock (p, b);
      MSIR.BuildRet (b, MSIR.BuildConvert (b, "%r", MSIR.ProcParam (p, 0),
                                           MSIR.TI (64)));
    END;
    FOR k := 0 TO LAST (src) DO
      p := MSIR.NewProc ("G_" & src[k].name, ARRAY OF MSIR.Param {
             MSIR.Param {name := "a.v", type := src[k].t,
                         mode := MSIR.ParamMode.ByValue}}, MSIR.TPtr (NIL));
      b := MSIR.NewBlock ("entry", ARRAY OF MSIR.BlockParam {});
      MSIR.ModuleAddProc (m, p);
      MSIR.ProcAddBlock (p, b);
      MSIR.BuildRet (b, MSIR.BuildConvert (b, "%r", MSIR.ProcParam (p, 0),
                                           MSIR.TPtr (NIL)));
    END;
    RETURN m;
  END Build;

(* The text of procedure F_<name> in out: from its name to the next
   procedure's. *)
PROCEDURE ProcText (out, name, next: TEXT): TEXT =
  VAR i := Find (out, name, 0);  j: INTEGER;
  BEGIN
    IF i < 0 THEN RETURN "" END;
    j := Find (out, next, i + Text.Length (name));
    IF j < 0 THEN j := Text.Length (out) END;
    RETURN Text.Sub (out, i, j - i);
  END ProcText;

PROCEDURE Find (t, p: TEXT;  start: INTEGER): INTEGER =
  BEGIN
    FOR i := start TO Text.Length (t) - Text.Length (p) DO
      IF Text.Equal (Text.Sub (t, i, Text.Length (p)), p) THEN RETURN i END;
    END;
    RETURN -1;
  END Find;

PROCEDURE Expect (what, text, want: TEXT;  present := TRUE) =
  BEGIN
    IF (Find (text, want, 0) >= 0) = present THEN
      IO.Put ("ok    " & what & "\n");
    ELSE
      IO.Put ("FAIL  " & what & ": " & ARRAY BOOLEAN OF TEXT {"has ", "lacks "}[present]
              & want & "\n");
      INC (failed);
    END;
  END Expect;

PROCEDURE CTypeOf (t: MSIR.T): TEXT =
  BEGIN
    CASE MSIR.Kind (t) OF
    | MSIR.TypeKind.I8 => RETURN "INT8";
    | MSIR.TypeKind.I32 => RETURN "INT32";
    | MSIR.TypeKind.W32 => RETURN "UINT32";
    ELSE RETURN "UINT8";
    END;
  END CTypeOf;

PROCEDURE Lowered (which: TEXT): TEXT =
  VAR src := Sources ();  m := Build (src^);  wr := TextWr.New ();
  BEGIN
    IF Text.Equal (which, "llvm") THEN
      MSIRToLLVM.Module (wr, m);
    ELSIF Text.Equal (which, "c") THEN
      IF NOT MSIRToC.Lowerable (m) THEN RETURN "" END;
      MSIRToC.Lower (m, wr);
    ELSE
      IF NOT MSIRToM3CG.Lowerable (m) THEN RETURN "" END;
      MSIRToM3CG.Lower (m, M3CG_Wr.New (wr));
    END;
    RETURN TextWr.ToText (wr);
  END Lowered;

PROCEDURE Save (path, t: TEXT) =
  <*FATAL ANY*>
  VAR wr := FileWr.Open (path);
  BEGIN
    Wr.PutText (wr, t);  Wr.Close (wr);
  END Save;

VAR src := Sources ();  llvm, c, cg, nm, pt: TEXT;
BEGIN
  IF NOT Target.Init (Params.Get (1), "POSIX", Target.M3BackendMode_t.C) THEN
    IO.Put ("unknown target\n");  Process.Exit (2);
  END;
  llvm := Lowered ("llvm");  c := Lowered ("c");  cg := Lowered ("m3cg");
  Save ("cv.ll", llvm);  Save ("cv.c", c);  Save ("cv.m3cg", cg);
  FOR k := 0 TO LAST (src^) DO
    nm := "CV__F_" & src[k].name & "(";
    pt := ProcText (llvm, "define i64 @" & nm, "define ");
    IF src[k].zero THEN
      Expect ("llvm " & src[k].name, pt, " = zext ");
    ELSE
      Expect ("llvm " & src[k].name, pt, " = sext ");
    END;
    (* C: the definition, whose parameter is named *)
    pt := ProcText (c, nm & CTypeOf (src[k].t) & " v)", "\n}\n");
    IF src[k].zero THEN
      Expect ("c    " & src[k].name, pt, "((INT64)((UINT");
    ELSE
      Expect ("c    " & src[k].name, pt, "((INT64)((INT");
    END;
    (* M3CG: procedure p.<k+2> (p.1 is the binder); a zero extension is an
       unsigned extract_mn, after the sign extension of the load *)
    pt := ProcText (cg, "begin_procedure\t p." & Fmt.Int (k + 2) & "\n", "end_procedure");
    Expect ("m3cg " & src[k].name, pt, "extract_mn\t Int.64 F", src[k].zero);
  END;
  FOR k := 0 TO LAST (src^) DO
    nm := "CV__G_" & src[k].name & "(";
    pt := ProcText (llvm, "define ptr @" & nm, "define ");
    IF src[k].zero THEN
      Expect ("llvm addr " & src[k].name, pt, " = zext ");
    ELSE
      Expect ("llvm addr " & src[k].name, pt, " = sext ");
    END;
    Expect ("llvm addr " & src[k].name & " inttoptr", pt, " = inttoptr i64 ");
    pt := ProcText (c, nm & CTypeOf (src[k].t) & " v)", "\n}\n");
    IF src[k].zero THEN
      Expect ("c    addr " & src[k].name, pt, "((ADDRESS)(size_t)((UINT64)");
    ELSE
      Expect ("c    addr " & src[k].name, pt, "((ADDRESS)(size_t)((INT64)");
    END;
    (* M3CG: procedure p.<k+8>; every integer on the stack is
       sign-extended (an i1 is 0 or 1), so an unsigned one is zero-extended
       by an unsigned extract_mn before the loophole to an address *)
    pt := ProcText (cg, "begin_procedure\t p." & Fmt.Int (k + 8) & "\n", "end_procedure");
    IF Text.Equal (src[k].name, "i1") THEN
      Expect ("m3cg addr " & src[k].name, pt, "extract_mn\t Int.64 T", FALSE);
    ELSE
      Expect ("m3cg addr " & src[k].name, pt, "extract_mn\t Int.64 F", src[k].zero);
    END;
    Expect ("m3cg addr " & src[k].name & " loophole", pt, "loophole\t Int.64 Addr");
  END;
  IF failed > 0 THEN IO.Put (Fmt.Int (failed) & " failed\n");  Process.Exit (1) END;
  IO.Put ("all passed\n");
END Main.
