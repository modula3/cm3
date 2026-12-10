(* Some parts copied from WinNT.i3:                     *)
(* Copyright (C) 1994, Digital Equipment Corporation         *)
(* All rights reserved.                                      *)
(* See the file COPYRIGHT for a full description.            *)

(* Major versions:
 * 1 Write only a static .lib, that was used.
 * 2 Write static .lib that was only deleted, and .def that was used.
     i.e. Use Visual C++ link /lib to produce static lib,
     and .def file for dynamic linking. lib.exe is thin wrapper over link /lib.
     (see also dumpbin, editbin, also such thin wrappers, see link /help for all modes, not link /?.
     link /? is help for usual link mode aka link /link)
 * 3 Write zero-sized static .lib that was only deleted, and .def that was used.
 * Historical quake demanded the file existed before deleting it.
 * This is compatible.
 * Future: Stop producing any .lib, and/or move .def file writing to cm3.
 *)
UNSAFE MODULE Main;

IMPORT Process, IO, Rd, Wr, FileRd, FileWr, Thread, OSError, TextTextTbl;
IMPORT File, FS, Text, Word, TextSeq, TextExtras;
IMPORT Fmt, RegularFile, Params, Pathname;
IMPORT Ctypes, WinNT;

TYPE
  UINT8 = Ctypes.unsigned_char;
  UINT32 = Ctypes.unsigned_int;

CONST
  IMAGE_FILE_MACHINE_I386      = 16_014c;
  IMAGE_FILE_MACHINE_ARMNT     = 16_01c4;
  IMAGE_FILE_MACHINE_AMD64     = 16_8664;
  IMAGE_FILE_MACHINE_ARM64     = 16_AA64;
  IMAGE_FILE_MACHINE_ARM64EC   = 16_A641;

TYPE
  FileDesc = REF RECORD
    next     : FileDesc := NIL;
    name     : TEXT     := NIL;   (* full file name *)
  END;

  FileBuf = REF ARRAY OF File.Byte;

VAR
  trimUnderscore := FALSE;
  Machine := 0;
  lib_wr      : Wr.T       := NIL;
  def_wr      : Wr.T       := NIL;
  lib_name    : TEXT       := NIL;
  def_name    : TEXT       := NIL;
  files       : FileDesc   := NIL;
  export_tbl := NEW (TextTextTbl.Default).init ();
  verbose := FALSE;
  cleanSymbols := TRUE;
  ignoreTexts : TextSeq.T := NIL;

PROCEDURE IsFloatingPointConstant(sym: TEXT; len: INTEGER): BOOLEAN =
BEGIN
    RETURN (len >= 4 AND Match (sym, 0, "_xmm"))
        OR (len >= 5 AND (Match (sym, 0, "_real") OR Match (sym, 0, "__xmm")))
        OR (len >= 6 AND (Match (sym, 0, "__real") OR Match (sym, 0, "__mask")));
END IsFloatingPointConstant;

PROCEDURE HandleArchitecture(machine: INTEGER): BOOLEAN =
BEGIN
    IF Machine # 0 AND machine # Machine THEN
        Die ("multiple architectures: ", Fmt.Int(Machine), ", ",
             Fmt.Int(machine));
    END;

    Machine := machine;

    trimUnderscore := machine = WinNT.IMAGE_FILE_MACHINE_I386;

    RETURN machine = IMAGE_FILE_MACHINE_I386
      OR machine = IMAGE_FILE_MACHINE_ARM64
      OR machine = IMAGE_FILE_MACHINE_ARM64EC
      OR machine = IMAGE_FILE_MACHINE_ARMNT
      OR machine = IMAGE_FILE_MACHINE_AMD64;

END HandleArchitecture;

PROCEDURE DoIt () =
  BEGIN
    ParseCommandLine ();
    CheckLibName ();
    OpenDef ();
    WriteLib ();
    ScanFiles ();
    CloseDef ();
  END DoIt;

(*------------------------------------------------------- command line ---*)

PROCEDURE ParseCommandLine () =
  BEGIN
    FOR i := 1 TO Params.Count-1 DO
      ProcessArg (Params.Get (i));
    END;
  END ParseCommandLine;

PROCEDURE ProcessArg (arg: TEXT) =
  VAR ch: CHAR;
  BEGIN
    ch := Text.GetChar (arg, 0);
    IF (ch = '@') THEN
      arg := Text.Sub (arg, 1);
      IF Text.Length (arg) <= 0 THEN
        Die ("missing command file name: @");
      END;
      ReadCommandFile (arg);
    ELSIF (ch = '-') THEN
      IF TextExtras.CIEqual (Text.Sub (arg, 0, 5), "-out:") THEN
        IF (lib_name # NIL) THEN
          Die ("multiple library names specified: \"", lib_name, "\" and \"",
                Text.Sub (arg, 5), "\".");
        END;
        lib_name := Text.Sub (arg, 5);
        IF Text.Length (lib_name) <= 0 THEN
          Die ("missing output name: -out:<def>");
        END;
      ELSIF TextExtras.CIEqual (Text.Sub (arg, 0, 5), "-ign:") THEN
        WITH ignText = Text.Sub (arg, 5) DO
          IF ignoreTexts = NIL THEN
            ignoreTexts := NEW(TextSeq.T).init();
          END;
          ignoreTexts.addhi(ignText);
        END;
      ELSIF TextExtras.CIEqual (arg, "-v") THEN
        verbose := TRUE;
      ELSIF TextExtras.CIEqual (arg, "-h") OR TextExtras.CIEqual (arg, "-help") THEN
        Usage();
        Process.Exit(0);
      ELSIF TextExtras.CIEqual (arg, "-noclean") THEN
        cleanSymbols := FALSE;
      ELSE
        Die ("unrecognized option: \"", arg, "\"");
      END;
    ELSE
      (* add a file to the list! *)
      files := NEW (FileDesc, next := files, name := arg);
    END;
  END ProcessArg;

PROCEDURE Usage() =
  BEGIN
    M("usage: mklib [-v] [-noclean] [-ign:<text>]* -out:<libname>",
      " <files...>");
    M("  or");
    M("       mklib @<cmdfile>");
    M("");
    M("  produces a static library containing the specified object files.");
    M("  ");
    M("options:");
    M("  ");
    M("  -v         run verbosely (produce lots of trace output)");
    M("  -noclean   do not `clean' symbols which contain @ characters");
    M("  -ign:TEXT  ignore (don't export) symbols starting with TEXT");
    M("             This option may occur multiple times.");
    M("  -out:LIBFN Create library in file LIBFN.");
    M("");
  END Usage;

PROCEDURE ReadCommandFile (nm: TEXT) =
  (* Process each non-blank line in file "nm" as if it were
     a command line argument *)
  VAR rd := OpenRd (nm);  arg: TEXT;
  BEGIN
    TRY
      WHILE NOT Rd.EOF (rd) DO
        arg := Trim (Rd.GetLine (rd));
        IF Text.Length (arg) > 0 THEN ProcessArg (arg); END;
      END;
    EXCEPT
    | Rd.Failure, Rd.EndOfFile =>
        Die ("I/O failure while reading \"", nm, "\".");
    | Thread.Alerted =>
        Die ("interrupted while reading \"", nm, "\".");
    END;
  END ReadCommandFile;

PROCEDURE Trim (txt: TEXT): TEXT =
  (* Remove leading and trailing blanks from "txt" and return the result. *)
  VAR
    start := 0;
    len := Text.Length (txt);
  BEGIN
    WHILE (len > 0) AND (Text.GetChar (txt, start) = ' ') DO
      INC (start);
      DEC (len);
    END;
    WHILE (len > 0) AND (Text.GetChar (txt, start + len - 1) = ' ') DO
      DEC (len);
    END;
    RETURN Text.Sub (txt, start, len);
  END Trim;

(*---------------------------------------------------- output LIB name ---*)

PROCEDURE CheckLibName () =
  VAR ext: TEXT;
  BEGIN
    IF (lib_name = NIL) THEN
      Die ("usage: mklib -out:<defname>  <files...>");
    END;
    ext := Pathname.Last (lib_name);
    IF (ext = NIL) OR Text.Length (ext) = 0 THEN
      Die ("did not specify an output file: \"", lib_name, "\".");
    END;
    ext := Pathname.LastExt (ext);
    IF (ext = NIL) OR Text.Length (ext) = 0 THEN
      (* add .lib and .def *)
      def_name := Pathname.Join (NIL, lib_name, "def");
      lib_name := Pathname.Join (NIL, lib_name, "lib");
    ELSIF TextExtras.CIEqual (ext, "lib") OR TextExtras.CIEqual (ext, "a") OR TextExtras.CIEqual (ext, "def") THEN
      def_name := Pathname.ReplaceExt (lib_name, "def");
      lib_name := Pathname.ReplaceExt (lib_name, "lib");
    ELSE
      Die ("unrecognized output file extension: \".", ext, "\"");
    END;
  END CheckLibName;

(*------------------------------------------------------ file scanning ---*)

PROCEDURE ScanFiles () =
  VAR f := files;
  BEGIN
    WHILE (f # NIL) DO
      ScanFile (f);
      f := f.next;
    END;
  END ScanFiles;

PROCEDURE ScanFile (f: FileDesc) =
  VAR file: File.T; stat: File.Status; contents : FileBuf := NIL;
      stat_size := 0; read_size := 0;
  BEGIN
    TRY
      file   := FS.OpenFileReadonly (f.name);
      stat   := file.status ();
      stat_size := VAL(stat.size, INTEGER);
      IF (stat.type # RegularFile.FileType) THEN
        Die ("\"", f.name, "\" is not a regular file.");
      END;
      contents := NEW (FileBuf, stat_size);
      read_size := file.read (contents^);
      IF (read_size # stat_size) THEN
        Die ("unexpected EOF while reading \"", f.name, "\".");
      END;
      file.close ();
    EXCEPT
    | OSError.E => Die ("unable to read file \"", f.name, "\".");
    END;

    ScanExports (f, contents);
  END ScanFile;

(*----------------------------------------------- Windows Object Files ---*)

CONST (* We do not handle these. *)
  BadObjFlags = WinNT.IMAGE_FILE_RELOCS_STRIPPED
              + WinNT.IMAGE_FILE_EXECUTABLE_IMAGE
              + WinNT.IMAGE_FILE_16BIT_MACHINE
              + WinNT.IMAGE_FILE_BYTES_REVERSED_LO
              + WinNT.IMAGE_FILE_DLL
              + WinNT.IMAGE_FILE_BYTES_REVERSED_HI;

TYPE
  ObjFile = RECORD
    file      : FileDesc;
    base      : ADDRESS;
    limit     : ADDRESS;
    hdr       : WinNT.PIMAGE_FILE_HEADER;
    symtab    : WinNT.PIMAGE_SYMBOL;
    stringtab : ADDRESS;
  END;

PROCEDURE ScanExports (f: FileDesc; contents: FileBuf) =
  VAR o: ObjFile;  sym: WinNT.PIMAGE_SYMBOL;
  BEGIN
    o.file  := f;
    o.base  := ADR (contents[0]);            (* pin the contents so the collector*)
    o.limit := o.base + ADRSIZE (contents^); (* doesn't start moving them around *)
    o.hdr   := o.base;

    IF HandleArchitecture(o.hdr.Machine) = FALSE THEN
      Die ("not an object file \"", f.name, Wr.EOL);
      RETURN;
    END;

    IF Word.And (o.hdr.Characteristics, BadObjFlags) # 0 THEN
      (* this object contains stuff we don't understand *)
      Warn ("object file \"", f.name, "\" contains unhandled features.",
            Wr.EOL, "  Its exported symbols will be ignored.");
      RETURN;
    END;

    (* locate the symbol table *)
    o.symtab := o.base + o.hdr.PointerToSymbolTable;
    IF (o.symtab < o.base) OR (o.limit <= o.symtab) THEN
      Die ("cannot find symbol table in object file \"", f.name, "\".");
    END;

    (* locate the string table *)
    o.stringtab := o.symtab + o.hdr.NumberOfSymbols * WinNT.IMAGE_SIZEOF_SYMBOL;
    IF (o.symtab < o.base) OR (o.limit <= o.symtab) THEN
      Die ("cannot find string table in object file \"", f.name, "\".");
    END;

    sym := o.symtab;
    WHILE (sym < o.stringtab) DO
    (* Only export functions, that are defined and external.
     * Modula-3 codegen does not access imported data correctly.
     * e.g
     * link /dump /symbols C:\s\cm3\m3-libs\m3core\AMD64_NT\m3core.lib.sa | findstr _M3
     * 007 00000000 UNDEF  notype ()    External     | RT0_M3
     *              ^^^^^ no not defined
     * 012 00000000 SECT3  notype ()    External     | RTHooks_M3
     *                            ^^ yes function
     * 03D 00000000 SECTF  notype       Static       | $unwind$RTHooks_M3
     *                                  ^^^^^^ no not external
     * 040 00000000 SECT10 notype       Static       | $pdata$RTHooks_M3
     * 006 00000000 UNDEF  notype ()    External     | RTHooks_M3
     * 007 00000000 UNDEF  notype ()    External     | RTAllocator_M3
     *
     * We are building a .def file and a static lib.
     * Function-only is for .def file.
     *)
      IF sym.StorageClass = WinNT.IMAGE_SYM_CLASS_EXTERNAL AND sym.SectionNumber # WinNT.IMAGE_SYM_UNDEFINED THEN
        AddExport (GetSymbolName (o, sym), f, WinNT.ISFCN (sym.Type));
      END;
      sym := sym + WinNT.IMAGE_SIZEOF_SYMBOL * (1 + sym.NumberOfAuxSymbols);
    END;
  END ScanExports;

PROCEDURE AddExport (sym: TEXT;  f: FileDesc; export: BOOLEAN) =
  VAR file2_name: TEXT := NIL;
  BEGIN
    IF NOT export OR NOT IsKeeper(CleanName(sym)) THEN
      (* IO.Put("AddExport skipping:" & sym & "\n"); *)
      RETURN;
    END;
    IF export_tbl.get (sym, file2_name) THEN
      Warn ("symbol \"", sym, "\" is exported twice:" & Wr.EOL,
              "  " & file2_name & "  (using this instance)" & Wr.EOL,
              "  " & f.name  & "  (ignoring this instance)");
    ELSE
      IF ignoreTexts # NIL THEN
        FOR i := 0 TO ignoreTexts.size() - 1 DO
          WITH t = ignoreTexts.get(i) DO
            (* ignore the symbol if it starts with one of the ignore texts *)
            IF Text.Equal(t, Text.Sub(sym, 0, Text.Length(t))) THEN
              RETURN;
            END;
          END;
        END;
      END;
      (* a new symbol *)
      EVAL export_tbl.put (sym, f.name);
      WriteDef (sym);
    END;
  END AddExport;

PROCEDURE GetSymbolName (READONLY o: ObjFile;  sym: WinNT.PIMAGE_SYMBOL): TEXT =
  TYPE IntBytes = ARRAY [0..3] OF UINT8;
  VAR
    max_len, len: INTEGER;
    offset: UINT32;
    ptr: UNTRACED REF CHAR;
    buf: ARRAY [0..255] OF CHAR;
    res: TEXT;
  BEGIN
    IF (sym.N[0] = 0) AND (sym.N[1] = 0) AND (sym.N[2] = 0) AND (sym.N[3] = 0) THEN
      (* the name is long and stored in the string table *)
      WITH xx = LOOPHOLE (offset, IntBytes) DO
        xx[0] := sym.N[4];  xx[1] := sym.N[5];
        xx[2] := sym.N[6];  xx[3] := sym.N[7];
      END;
      ptr := o.stringtab + offset;
      IF (ptr < o.stringtab) OR (o.limit <= ptr) THEN
        Die ("symbol name is outside string table in \"", o.file.name, "\".");
      END;
      max_len := o.limit - ptr;
    ELSE
      (* the name is short and stored in sym.N *)
      ptr := ADR (sym.N[0]);
      max_len := NUMBER (sym.N);
    END;

    (* extract the string *)
    len := 0;
    FOR i := 0 TO MIN (max_len, NUMBER (buf)) - 1 DO
      IF ptr^ = '\000' THEN EXIT; END;
      buf[i] := ptr^;
      INC (ptr, ADRSIZE (ptr^));
      INC (len);
    END;

    res := Text.FromChars (SUBARRAY (buf, 0, len));
    V(res);
    RETURN res;
  END GetSymbolName;

(*--------------------------------------------------------- LIB writer ---*)
(* A zero length file is enough for compatibility with old build code. *)

PROCEDURE WriteLib () =
  BEGIN
    (* open the output file *)
    TRY
      lib_wr := FileWr.Open (lib_name);
    EXCEPT OSError.E =>
      Die ("unable to open \"", lib_name, "\" for writing.");
    END;

    TRY
      Wr.Close (lib_wr);
    EXCEPT Wr.Failure, Thread.Alerted =>
      Die ("mklib.WriteLib unable to close \"", lib_name, "\".");
    END;
  END WriteLib;

(*--------------------------------------------------------- DEF writer ---*)

PROCEDURE OpenDef () =
  BEGIN
    (* open output file and write prefix *)
    TRY
      def_wr := FileWr.Open (def_name);
    EXCEPT OSError.E =>
      Die ("unable to open \"", def_name, "\" for writing.");
    END;
    TRY
      Wr.PutText (def_wr, "LIBRARY ");
      Wr.PutText (def_wr, Pathname.LastBase (def_name));
      Wr.PutText (def_wr, Wr.EOL);
      Wr.PutText (def_wr, "EXPORTS");
      Wr.PutText (def_wr, Wr.EOL);
    EXCEPT
      Wr.Failure =>
          Die ("I/O failure while writing \"", def_name, "\".");
      | Thread.Alerted =>
          Die ("interrupted while writing \"", def_name, "\".");
    END;
  END OpenDef;

PROCEDURE WriteDef (sym: TEXT) =
  BEGIN
    (* write the symbol *)
    sym := CleanName (sym);
    <* ASSERT IsKeeper (sym) *> (* should already be checked *)
    IF IsKeeper (sym) THEN
      TRY
        Wr.PutText (def_wr, "  ");
        Wr.PutText (def_wr, sym);
        Wr.PutText (def_wr, Wr.EOL);
      EXCEPT
      Wr.Failure =>
          Die ("I/O failure while writing \"", def_name, "\".");
      | Thread.Alerted =>
          Die ("interrupted while writing \"", def_name, "\".");
      END;
    END;
  END WriteDef;

PROCEDURE CloseDef () =
  BEGIN
    TRY
      Wr.Close (def_wr);
    EXCEPT Wr.Failure, Thread.Alerted =>
      Die ("mklib.WriteDef unable to close \"", def_name, "\".");
    END;
  END CloseDef;

PROCEDURE CleanName (sym: TEXT): TEXT =
  VAR
    start  := ORD(trimUnderscore AND Text.GetChar (sym, 0) = '_');
    stop   := Text.Length (sym) + 1;
    at     := Text.FindChar (sym, '@');
  BEGIN
    IF (at > 0) AND cleanSymbols THEN stop := at; END;
    RETURN Text.Sub (sym, start, stop - start);
  END CleanName;

PROCEDURE IsKeeper (sym: TEXT): BOOLEAN =
  (* Sort these by length for later optimization.
     Every symbol must be duplicated -- with and without
     a leading underscore. *)
  CONST syms = ARRAY OF TEXT {
    "printf",
    "_printf",
    "_wassert",
    "__wassert",
    "_ftol2_sse",
    "_vfprintf_l",
    "__ftol2_sse",
    "__vfprintf_l",
    "_Avx2WmemEnabledWeakValue",
    "__Avx2WmemEnabledWeakValue"
    };
  VAR len := Text.Length (sym);
  BEGIN
    IF (len > 7)
      AND Match (sym, 0, "_INITM_") THEN
      (* module main body *)
      RETURN FALSE;
    ELSIF (len > 9)
      AND Match (sym, 0, "MM_")
      AND Match (sym, len-6, "_CRASH") THEN
      (* module crash routine *)
      RETURN FALSE;
    END;
    IF (len > 17)
      AND (Match (sym, 0, "M_") OR Match (sym, 0, "I_"))
      AND (Match (sym, len-5, "_INIT") OR Match (sym, len-5, "_LINK"))
      AND Match (sym, len-15, "_t") THEN
      (* a type initialization or setup routine *)
      RETURN FALSE;
    END;

    (* Skip C++ symbols, from C runtime, and floating point constants. *)

    IF len > 1 AND Match(sym, 0, "?") THEN
      RETURN FALSE;
    END;

    IF IsFloatingPointConstant (sym, len) THEN
      RETURN FALSE;
     END;

    IF len > Text.Length (syms[LAST(syms)]) THEN
      RETURN TRUE;
    END;

    FOR i := FIRST(syms) TO LAST(syms) DO
      IF Text.Equal (sym, syms[i]) THEN
        RETURN FALSE;
      END;
    END;

    RETURN TRUE;

  END IsKeeper;

PROCEDURE Match (txt: TEXT;  start: INTEGER;  key: TEXT): BOOLEAN =
  BEGIN
    FOR i := 0 TO Text.Length (key) - 1 DO
      IF Text.GetChar (txt, start + i) # Text.GetChar (key, i) THEN
        RETURN FALSE;
      END;
    END;
    RETURN TRUE;
  END Match;

(*--------------------------------------------------------------- misc ---*)

PROCEDURE OpenRd (nm: TEXT): Rd.T =
  VAR rd: Rd.T;
  BEGIN
    TRY
      rd := FileRd.Open (nm);
    EXCEPT OSError.E =>
      Die ("unable to open file \"", nm, "\" for reading.");
    END;
    RETURN rd;
  END OpenRd;

PROCEDURE Warn (a, b, c, d, e: TEXT := NIL) =
  BEGIN
    IO.Put ("warning: ");
    M(a, b, c, d, e);
  END Warn;

PROCEDURE V (a, b, c, d, e: TEXT := NIL) =
  BEGIN
    IF verbose THEN
      M (a, b, c, d, e);
    END;
  END V;

PROCEDURE M (a, b, c, d, e: TEXT := NIL) =
  BEGIN
    IF (a # NIL) THEN IO.Put (a); END;
    IF (b # NIL) THEN IO.Put (b); END;
    IF (c # NIL) THEN IO.Put (c); END;
    IF (d # NIL) THEN IO.Put (d); END;
    IF (e # NIL) THEN IO.Put (e); END;
    IO.Put (Wr.EOL);
  END M;

PROCEDURE Die (a, b, c, d, e: TEXT := NIL) =
  BEGIN
    IF (a # NIL) THEN IO.Put (a); END;
    IF (b # NIL) THEN IO.Put (b); END;
    IF (c # NIL) THEN IO.Put (c); END;
    IF (d # NIL) THEN IO.Put (d); END;
    IF (e # NIL) THEN IO.Put (e); END;
    IO.Put (Wr.EOL);
    IF (def_wr # NIL) THEN
      (* delete partial output *)
      TRY Wr.Close (def_wr); EXCEPT Wr.Failure, Thread.Alerted => END;
      TRY FS.DeleteFile (def_name); EXCEPT OSError.E => END;
      def_wr := NIL;
    END;
    Process.Exit (1);
  END Die;

(*--------------------------------------------------------------------------*)

BEGIN
  DoIt ();
END Main.
