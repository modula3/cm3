(* Copyright (C) 1993, Digital Equipment Corporation            *)
(* All rights reserved.                                         *)
(* See the file COPYRIGHT for a full description.               *)
(*                                                              *)
(* File: Target.m3                                              *)
(* Last Modified On Tue Jan 24 09:58:43 PST 1995 By kalsow      *)
(*      Modified On Fri Dec  9 12:56:47 PST 1994 By Olaf Wagner *)

MODULE Target;

IMPORT Text, TargetMap, M3RT, TextUtils;

TYPE
  (* Just a few systems need special handling and are listed here.
   * Far more targets than this are supported.
   * See m3-sys/cminstall/src/config-no-install and scripts/python/targets.txt
   * for an idea as to the working targets.
   *
   * SystemNames and Systems need to roughly match.
   *)
  Systems = {
    Undefined,
    FreeBSD4,
    I386_CYGWIN,
    I386_INTERIX,
    I386_MINGW,
    I386_NT,
    LINUXLIBC6,
    NT386,
    SOLSUN, (* Old name for SPARC32_SOLARIS with Sun C compiler *)
    SOLGNU, (* Old name for SPARC32_SOLARIS with GNU C compiler *)
    SPARC32_SOLARIS,
    SPARC64_SOLARIS,
    I386_SOLARIS,
    AMD64_SOLARIS,
    Other
  };

CONST
  (* These are uppercase to facilitate case insensitivity. *)
  SystemNames = ARRAY OF TEXT {
    "",
    "FREEBSD4",
    "I386_CYGWIN",
    "I386_INTERIX",
    "I386_MINGW",
    "I386_NT",
    "LINUXLIBC6",
    "NT386",
    "SOLSUN",
    "SOLGNU",
    "SPARC32_SOLARIS",
    "SPARC64_SOLARIS",
    "I386_SOLARIS",
    "AMD64_SOLARIS"
  };

VAR (*CONST*)
  CCs : ARRAY [0..8] OF CallingConvention;
  System: Systems;

  (* The directory containing derived files. This is to aid the C
   * backend in converging target-dependent output to be target-independent.
   * It occurs unnecessarily in some places such as line directives.
   * m3front communicates to m3back via m3middle, a string that backend
   * might want to change.
   *)
  Build_dir: TEXT;
  Build_dir_length: INTEGER;

PROCEDURE Init64 () =
  (* Override default primitive sizes for 64-bit architectures *)
  BEGIN
    Integer := Int64;
    Word := Word64;
    Address := Word64;
    Address.cg_type := CGType.Addr;
  END Init64;

PROCEDURE Solaris(): BOOLEAN =
  BEGIN
    RETURN System IN SET OF Systems{Systems.SOLSUN,
                                    Systems.SOLGNU,
                                    Systems.SPARC32_SOLARIS,
                                    Systems.SPARC64_SOLARIS,
                                    Systems.I386_SOLARIS,
                                    Systems.AMD64_SOLARIS};
  END Solaris;

PROCEDURE IsX86orAmd64(System_name: TEXT): BOOLEAN =
(* System_name is uppercased to facilitate case insensitivity.
 * Is this too broad? *)
CONST start = ARRAY OF TEXT{"AMD64", "86",
                            "X86", "I386", "I486", "I586", "I686",
                            "I86",  "386",  "486",  "586",  "686"};
        end = ARRAY OF TEXT{"AMD64", "86"};
  BEGIN
    IF System IN SET OF Systems{Systems.FreeBSD4,
                                Systems.I386_CYGWIN,
                                Systems.I386_INTERIX,
                                Systems.I386_MINGW,
                                Systems.I386_NT,
                                Systems.LINUXLIBC6,
                                Systems.NT386} THEN
        RETURN TRUE;
    END;
    FOR i := FIRST(start) TO LAST(start) DO
      IF TextUtils.StartsWith(System_name, start[i]) THEN
        RETURN TRUE;
      END;
    END;
    FOR i := FIRST(end) TO LAST(end) DO
      IF TextUtils.EndsWith(System_name, end[i]) THEN
        RETURN TRUE;
      END;
    END;
    RETURN FALSE;
  END IsX86orAmd64;

PROCEDURE Align64On32 (system: TEXT; backend_mode: M3BackendMode_t): CARDINAL =
(* The alignment, in bits, of LONGINT, LONGREAL and EXTENDED (a double
 * there) on the 32-bit target "system" (uppercased): the alignment the
 * target's C compiler gives a "long long" or "double" member of a struct.
 * Records shared with C then have the C struct's layout (see "Records
 * shared with C" in docs/help/cm3/pragmas.html, and m3tests p431).
 *
 * It depends on the target, not on the back end.  Every back end puts a
 * record's fields at the offsets the front end computes.  The C back end
 * pads its structs to those offsets and leaves the members' alignment to
 * the C compiler, so it needs nothing more when the alignments agree.
 * These types used to be aligned to 32 with every back end but C, and to
 * 64 with C, so records with such fields differed from C on I386_LINUX
 * with the C back end (#1647) and on I386_NT with the integrated one. *)
  BEGIN
    IF System IN SET OF Systems{Systems.I386_NT,
                                Systems.NT386,
                                Systems.I386_MINGW,
                                Systems.I386_CYGWIN,
                                Systems.I386_INTERIX} THEN
      (* MSVC aligns them to 8, and the gcc of MinGW and Cygwin follows it
         (-malign-double is its default there); Interix is taken to do
         the same. *)
      RETURN 64;
    ELSIF IsX86orAmd64 (system) THEN
      (* The i386 System V ABI and those derived from it, which align them
         to 4 in structs: Linux, the BSDs, Solaris, Haiku, DJGPP, and
         Apple's i386 ABI. *)
      RETURN 32;
    ELSIF Text.Equal (system, "ARM_DARWIN") THEN
      (* Apple's 32-bit ARM ABI (armv6/armv7 iOS) aligns them to 4. *)
      RETURN 32;
    ELSIF Text.Equal (system, "PPC_DARWIN")
        OR TextUtils.StartsWith (system, "PPC32_AIX")
        OR Text.Equal (system, "IBMR2") THEN
      (* The AIX "power" alignment, which Darwin/PowerPC also uses, aligns
         a double member to 4 unless it is the struct's first member, so no
         one alignment of the type matches C.  Keep what was done before:
         64 with the C back end, 32 with the others. *)
      IF backend_mode = M3BackendMode_t.C THEN RETURN 64 ELSE RETURN 32 END;
    ELSE
      (* The others align them naturally, to 8: ARM EABI and ARM Windows,
         PowerPC System V, MIPS, SPARC, PA-RISC, IA64, Alpha. *)
      RETURN 64;
    END;
  END Align64On32;

PROCEDURE ClosureEncodingOf (system: TEXT): ClosureEncoding =
(* The closure encoding of the target "system" (uppercased), by its
 * architecture: see ClosureEncoding and MSIR-design O18.  A low-bit tag
 * where the instruction set keeps the low bit of every code address
 * clear; the top bit on AMD64; the marker elsewhere (I386, ARM32, Wasm,
 * Alpha, IA64, PA-RISC, and any architecture not named here). *)
  CONST
    LowBit = ARRAY OF TEXT {"ARM64", "AARCH64", "RISCV", "S390X",
                            "PPC", "SPARC", "SOLSUN", "SOLGNU", "MIPS"};
  BEGIN
    IF TextUtils.StartsWith (system, "AMD64") THEN
      RETURN ClosureEncoding.TopBit;
    END;
    FOR i := FIRST (LowBit) TO LAST (LowBit) DO
      IF TextUtils.StartsWith (system, LowBit[i]) THEN
        RETURN ClosureEncoding.LowBit;
      END;
    END;
    RETURN ClosureEncoding.Marker;
  END ClosureEncodingOf;

PROCEDURE Init (system: TEXT; in_OS_name: TEXT; backend_mode: M3BackendMode_t): BOOLEAN =
  VAR sys := 0;  max_align := 128;
      casePreservedSystem := system;
  BEGIN
    (* lookup the system -- linear search *)
    IF (system = NIL) THEN RETURN FALSE END;
    system := TextUtils.Upper(system); (* Uppercase for case insensitivity. *)
    WHILE NOT Text.Equal (system, SystemNames[sys]) DO
      INC (sys);  IF (sys >= NUMBER (SystemNames)) THEN EXIT END;
    END;
    System := VAL(sys, Systems);
    System_name := casePreservedSystem;
    OS_name := in_OS_name;

    (* common values *)

    Atomic_lock_free :=
        ARRAY [CGType.Word8..CGType.Addr] OF BOOLEAN { TRUE, .. };
    (* this is overly optimistic... *)

    endian := Endian.Little;

    (* This is messy. See CsetjmpC.c. *)
    IF backend_mode = M3BackendMode_t.C THEN
      Setjmp := "m3_setjmp";
      Sigsetjmp := FALSE;
    ELSIF Solaris() THEN
      Setjmp := "sigsetjmp";
      Sigsetjmp := TRUE;
    ELSE
      Setjmp := "_setjmp";
      Sigsetjmp := FALSE;
    END;

    IF backend_mode = M3BackendMode_t.C THEN
      Typenames := TRUE;          (* on declare_param, etc. *)
    END;

    (* There is no portable stack walker, and therefore few systems have one.
       Addendum: Actually libunwind circa 2010 is mostly portable.
       Having a stack walker theoretically speeds up everything nicely.  If
       you are familiar with NT exception handling, all but x86 have a stack
       walker.  Not having a stack walker means that functions that have
       try/except/finally/raise incur a codegen cost even if there is never a
       raise -- for having the try.  Having a stack walker means "zero cost"
       for exception handling code that does not actually raise an exception.

       If there is NOT a stack walker, prologues/epilogues for functions that
       try/except/finally/raise call PushEFrame / PopEFrame, essentially to
       build a walkable parallel stack.

       If there is a stack walker, then raise can discover what PushEFrame /
       PopEFrame effectively recorded.

       NT/x86 has a highly optimized equivalent of PushEFrame / PopEFrame, not
       currently used by Modula-3.

       AMD64_LINUX has a stack walker see m3core for details. *)

    Has_stack_walker          := FALSE;
    Has_SEH                   := FALSE;
    MSIRC                     := FALSE;

    (* EXTENDED is 128-bit (_Float128) only on AMD64_LINUX.  On all other
       targets it is LONGREAL's binary64.  Neither depends on the host:
       TFloat folds binary128 in software.  This is the default for a
       configuration that does not state EXTENDED_FORMAT (SetExtended). *)
    IF NOT Text.Equal(system, "AMD64_LINUX") THEN
      Extended := Float_type{CGType.XReel, Precision.Extended, 64, 64, 8,
                     Float{Precision.Extended, MinBinary64},
                     Float{Precision.Extended, MaxBinary64}};
    ELSE
      Extended := Float_type{CGType.XReel, Precision.Extended, 128, 128, 16,
                     Float{Precision.Extended, MinBinary128},
                     Float{Precision.Extended, MaxBinary128}};
    END;

    (* add the system-specific customization *)

    (* 32bit or 64bit *)
    IF (TextUtils.StartsWith(system, "ALPHA") OR
        TextUtils.StartsWith(system, "S390X") OR  (* IBM Z: no "64" in name *)
        TextUtils.Contains(system, "64")) AND NOT
        TextUtils.Contains(system, "32") THEN (* possibly IA64, Alpha *)
      Init64();
    ELSE
      (* 32-bit: change only the alignment of the 64-bit types, whose size
         is always 64.  It follows the target's C ABI; see Align64On32. *)
      WITH align = Align64On32 (system, backend_mode) DO
        Longint.align := align;
        Long.align := align;
        Longreal.align := align;
        Extended.align := align;
      END;
    END;

    (* big endian *)

    IF TextUtils.StartsWith(system, "PA")
        OR (TextUtils.StartsWith(system, "MIPS")
          AND NOT TextUtils.StartsWith(system, "MIPSEL")
          AND NOT TextUtils.StartsWith(system, "MIPS32EL")
          AND NOT TextUtils.StartsWith(system, "MIPS64EL"))
        OR TextUtils.StartsWith(system, "PPC")  (* ambiguous *)
        OR TextUtils.StartsWith(system, "SPARC")
        OR TextUtils.StartsWith(system, "SOL")
        OR TextUtils.StartsWith(system, "IA64_HPUX")
        OR TextUtils.StartsWith(system, "S390X") THEN
      endian := Endian.Big;
    END;

    Closure_encoding := ClosureEncodingOf (system);

    (* NT/x86 is the only system with multiple calling conventions,
     * ignoring little-used vectorcall of NT/amd64 and NT/x86.
     *)
    InitCallingConventions (backend_mode,
                            System IN SET OF Systems{Systems.I386_INTERIX,
                                                     Systems.NT386,
                                                     Systems.I386_NT,
                                                     Systems.I386_CYGWIN,
                                                     Systems.I386_MINGW});

    (* check the "bytes" and "pack" fields *)
    CheckI (Address, max_align);
    CheckI (Integer, max_align);
    CheckI (Word, max_align);
    CheckI (Longint, max_align);
    CheckI (Long, max_align);
    CheckF (Real, max_align);
    CheckF (Longreal, max_align);
    CheckF (Extended, max_align);
    CheckI (Int8, max_align);
    CheckI (Int16, max_align);
    CheckI (Int32, max_align);
    CheckI (Int64, max_align);
    CheckI (Word8, max_align);
    CheckI (Word16, max_align);
    CheckI (Word32, max_align);
    CheckI (Word64, max_align);
    CheckI (Void, max_align);
    CheckI (Char, max_align);

    (* fix the alignments *)
    FOR i := FIRST (Alignments) TO LAST (Alignments) DO
      <* ASSERT Alignments[i] = MIN (Alignments[i], max_align) *>
    END;

    (* initialize the other target-specific modules *)
    TargetMap.Init ();
    M3RT.Init ();

    RETURN TRUE;
  END Init;

PROCEDURE SetExtended (format: TEXT): BOOLEAN =
  BEGIN
    IF Text.Equal (format, "binary64") THEN
      Extended := Float_type{CGType.XReel, Precision.Extended, 64,
                     Longreal.align, 8,
                     Float{Precision.Extended, MinBinary64},
                     Float{Precision.Extended, MaxBinary64}};
    ELSIF Text.Equal (format, "binary128") THEN
      Extended := Float_type{CGType.XReel, Precision.Extended, 128, 128, 16,
                     Float{Precision.Extended, MinBinary128},
                     Float{Precision.Extended, MaxBinary128}};
    ELSE
      RETURN FALSE;
    END;
    TargetMap.Init ();  (* its CG-type table holds EXTENDED's size *)
    RETURN TRUE;
  END SetExtended;

PROCEDURE SetExtendedAlign (align: INTEGER): BOOLEAN =
  VAR a := Byte;
  BEGIN
    IF align < Byte OR align > Extended.size THEN RETURN FALSE END;
    WHILE a < align DO a := a + a END;
    IF a # align THEN RETURN FALSE END;
    Extended.align := align;
    TargetMap.Init ();  (* and its alignment *)
    RETURN TRUE;
  END SetExtendedAlign;

PROCEDURE SetLLVMTarget (triple, datalayout: TEXT) =
  BEGIN
    IF triple # NIL AND Text.Empty (triple) THEN triple := NIL END;
    IF datalayout # NIL AND Text.Empty (datalayout) THEN datalayout := NIL END;
    LLVM_Triple := triple;
    LLVM_DataLayout := datalayout;
  END SetLLVMTarget;

PROCEDURE InitCallingConventions(backend_mode: M3BackendMode_t;
                                 target_has_calling_conventions: BOOLEAN) =
  VAR integrated := backend_mode IN BackendIntegratedSet;
  VAR llvm := backend_mode IN BackendLlvmSet;

  PROCEDURE New(name: TEXT; id: [0..1]): CallingConvention =
    VAR cc := NEW(CallingConvention, name := name);
    BEGIN
      IF backend_mode = M3BackendMode_t.C OR target_has_calling_conventions THEN
        cc.m3cg_id            := id;
      ELSE
        cc.m3cg_id            := 0;
      END;
      IF backend_mode = M3BackendMode_t.C THEN
        cc.args_left_to_right := TRUE;
        cc.results_on_left    := TRUE;
        cc.standard_structs   := TRUE;
      ELSIF llvm THEN
        cc.args_left_to_right := TRUE;
        cc.results_on_left    := FALSE;
        cc.standard_structs   := TRUE;
(* CHECK: ^Are these right for llvm? They are same as gcc. *)
      ELSIF integrated THEN
        cc.args_left_to_right := FALSE;
        cc.results_on_left    := TRUE;
        cc.standard_structs   := FALSE;
      ELSE (* gcc-derived back end. *)
        cc.args_left_to_right := TRUE;
        cc.results_on_left    := FALSE;
        cc.standard_structs   := TRUE;
      END;
      RETURN cc;
    END New;
  BEGIN
    (* 0 is __cdecl, 1 is __stdcall. *)
    CCs := ARRAY OF CallingConvention{ New("__cdecl",    0), (* must be first *)
                                       New("__stdcall",  1), (* must be second *)
                                       New("C",          0),
                                       New("WINAPIV",    0),
                                       New("WINAPI",     1),
                                       New("CALLBACK",   1),
                                       New("APIENTRY",   1),
                                       New("APIPRIVATE", 1),
                                       New("PASCAL",     1) };

    DefaultCall := CCs[0];
  END InitCallingConventions;

PROCEDURE CheckI (READONLY i: Int_type; max_align: INTEGER) =
  BEGIN
    <* ASSERT i.align = MIN (i.align, max_align) *>
    <* ASSERT i.bytes = i.size DIV Byte *>
    <* ASSERT i.pack  = (i.size + i.align - 1) DIV i.align * i.align *>
  END CheckI;

PROCEDURE CheckF (READONLY f: Float_type; max_align: INTEGER) =
  BEGIN
    <* ASSERT f.align = MIN (f.align, max_align) *>
    <* ASSERT f.bytes = f.size DIV Byte *>
    (* ASSERT f.pack  = (f.size + f.align - 1) DIV f.align * f.align *)
  END CheckF;

PROCEDURE FindConvention (nm: TEXT): CallingConvention =
  VAR cc: CallingConvention;
  BEGIN
    FOR i := 0 TO LAST (CCs) DO
      cc := CCs[i];
      IF (cc # NIL) AND Text.Equal (nm, cc.name) THEN RETURN cc; END;
    END;
    RETURN NIL;
  END FindConvention;

PROCEDURE ConventionFromID (id: INTEGER): CallingConvention =
  BEGIN
    RETURN CCs[id];
  END ConventionFromID;

PROCEDURE SetBuild_dir(build_dir: TEXT) =
BEGIN
  build_dir := "../" & build_dir & "/";
  Build_dir := build_dir;
  Build_dir_length := Text.Length(build_dir);
END SetBuild_dir;

PROCEDURE PathCharEqual(ch1, ch2: CHAR): BOOLEAN =
BEGIN
  RETURN (ch1 = ch2) OR
     (ch1 = '\\' AND ch2 = '/') OR
     (ch2 = '\\' AND ch1 = '/');
END PathCharEqual;

PROCEDURE CleanupSourcePath(file: TEXT): TEXT =
VAR length: INTEGER;
    build_dir: TEXT;
    build_dir_length: INTEGER;
    pos: INTEGER;
BEGIN

  <* ASSERT BackendModeInitialized *>

  (* Review: Is this function too lossy?
   * Would we be better off with just substituting build_dir with "build_dir"?
   *)

  IF file # NIL AND BackendMode = M3BackendMode_t.C THEN
    file := TextUtils.SubstChar(file, '\\', '/');
    length := Text.Length(file);
    build_dir := Build_dir;
    build_dir_length := Build_dir_length;

    (* m3front does like:
     * set_source_file("../AMD64_DARWIN/WordMod.m3 => ../src/builtinWord/Mod.mg")
     * which damages debugging (this file does not exist) and is unnecessarily
     * target specific, damaging portable distribution format.
     *)
    IF length > 0 AND Text.GetChar(file, length - 1) = 'g' THEN
      pos := TextUtils.Pos(file, " => ");
      IF pos # -1 THEN
        file := Text.Sub(file, pos + 4, length - pos - 4);
        length := Text.Length(file);
      END
    END;

    (* Remove build_dir from start for portable distribution format.
     * This is typically generic instantations but could be anything.
     *)
    IF length > Build_dir_length THEN
      FOR i := 0 TO build_dir_length - 1 DO
        IF NOT PathCharEqual(Text.GetChar(file, i), Text.GetChar(build_dir, i)) THEN
          EXIT;
        END;
        IF i = build_dir_length - 1 THEN
          file := Text.Sub(file, build_dir_length, length - build_dir_length);
        END;
      END;
    END;
  END;

  RETURN file;
END CleanupSourcePath;

(*-------------------------- range of WIDECHAR ------------------------------*)

VAR wideCharSize        := 16;
VAR wideCharMax         := WideChar16Max;

PROCEDURE IsWideChar32 (): BOOLEAN =
BEGIN
  RETURN wideCharSize = 32;
END IsWideChar32;

PROCEDURE WideCharSize (): INTEGER =
BEGIN
  RETURN wideCharSize;
END WideCharSize;

PROCEDURE WideCharMax (): INTEGER =
BEGIN
  RETURN wideCharMax;
END WideCharMax;

PROCEDURE WideCharNumber (): INTEGER =
BEGIN
  RETURN wideCharMax + 1;
END WideCharNumber;

PROCEDURE SetWideChar16 () =
BEGIN
  wideCharSize := 16;
  wideCharMax := WideChar16Max;
END SetWideChar16;

PROCEDURE SetWideChar32 () =
BEGIN
  wideCharSize := 32;
  wideCharMax := WideChar32Max;
END SetWideChar32;

(*---------------------------------------------------------------------------*)

BEGIN
END Target.
