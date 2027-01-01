MODULE M3C;

IMPORT RefSeq, TextSeq, Wr, Text, IntRefTbl, TIntN, IntIntTbl;
IMPORT M3CG, M3CG_Ops, Target, TFloat, TargetMap, IntArraySort, Process;
IMPORT M3ID, TInt, TWord, ASCII, Thread, Stdio, Word, TextUtils;
FROM TargetMap IMPORT CG_Bytes, CG_Size;
FROM M3CG IMPORT Name, ByteOffset, CallingConvention;
FROM M3CG IMPORT BitSize, ByteSize, Alignment, Frequency;
FROM M3CG IMPORT Label, Sign, BitOffset, TypeUID;
FROM M3CG IMPORT Type, ZType, AType, RType, IType, MType;
FROM M3CG IMPORT CompareOp, ConvertOp, RuntimeError, MemoryOrder, AtomicOp;
FROM Target IMPORT CGType;
FROM M3CG_Ops IMPORT ErrorHandler;
IMPORT M3CG_MultiPass, M3CG_DoNothing, M3CG_Binary, RTIO;
IMPORT CharSeq, CharSeqRep, RTParams;
FROM M3CC IMPORT IntToDec, IntToHex, UIntToHex, INT32;
IMPORT TextSetDef, Fmt;
CONST NameT = M3ID.ToText;

VAR debug := TRUE;                (* command line @M3m3c-debug *)
VAR debug_verbose := TRUE;        (* command line @M3m3c-debug-verbose *)
VAR debug_comment := TRUE;        (* command line @M3m3c-debug-comment or the rest *)
VAR debug_comment_stdio := FALSE; (* command line @M3m3c-debug-comment-stdio *)
VAR debug_types := FALSE;         (* command line @M3m3c-debug-types *)

(*
Something like:
int F(unsigned i) { return i < 0; }
gets a warning with gcc.
You can quash it with -Wno-type-limits in newer versions
but not older. We know 4.2 does not have the flag and 4.3 does.
*)
(* VAR AvoidGccTypeRangeWarnings := FALSE; comparison is always false due to limited range of data type *)
VAR PassStructsByValue := FALSE;    (* TODO change this *)
VAR ReturnStructsByValue := FALSE;  (* TODO change this *)
VAR CaseDefaultAssertFalse := FALSE;

(* Taken together, these help debugging, as you get more lines in the
   C and the error messages reference C line numbers *)
  CONST output_line_directives = TRUE;
  CONST output_extra_newlines = FALSE;

(* ztype: zero extended type -- a "larger" type that is a multiple of 32 bits in size
 *                              a type to store in registers, a type
 *                              to store on the compile-time or runtime stack
 *                              a type to pass a parameter as
 * mtype: memory type -- a "smaller" type that is possibly truncated to fit
 *        an in-memory layout
 *)

TYPE Multipass_t = M3CG_MultiPass.T OBJECT
        self: T;
    OVERRIDES
        end_unit := multipass_end_unit;
        set_runtime_proc := set_runtime_proc;
    END;

TYPE LabelRef = REF INTEGER; (* REF Label; Label = INTEGER *)

TYPE
T = M3CG_DoNothing.T OBJECT

        no_return := FALSE; (* are there any no_return functions -- i.e. #include <sys/cdefs.h on Darwin for __dead2 *)

        replacementNames_Inited := FALSE;
        replacementNames_Table:  IntIntTbl.Default := NIL;
        const_INTEGER := M3ID.NoID; (* special case *)
        typenames:REF ARRAY OF Typename_t := NIL;
        imported_procs: RefSeq.T := NIL; (*TODO*) (* Proc_t *)
        declared_procs: RefSeq.T := NIL; (*TODO*) (* Proc_t *)
        procs_pending_output: RefSeq.T := NIL; (*TODO*) (* Proc_t *)
        typeidToType: IntRefTbl.T := NIL;
        pendingTypes: RefSeq.T := NIL; (* Type_t *)
        once: REF ARRAY OF BOOLEAN := NIL; (* by op_index: see MarkOnce *)
        temp_vars: REF ARRAY OF Var_t := NIL; (* for check_* to avoid double evaluation, and pop_static_link *)
        current_block: Block_t := NIL;

        multipass: Multipass_t := NIL;
        Err    : ErrorHandler := DefaultErrorHandler;
        anonymousCounter := -1;
        unique := "L_"; (* changed later *)
        c      : Wr.T := NIL;
        stack  : RefSeq.T := NIL;
        params : RefSeq.T := NIL;
        try_handler_stack: RefSeq.T := NIL; (* stack of LabelRef for nested TRY blocks *)
        try_pad_stack: RefSeq.T := NIL; (* per ended TRY awaiting its landing_pad: the
                                           label its catch jumps to if M3C names it, else NIL *)
        try_pad_count := 0;
        op_index := 0;

        unit_name := "L_";
        param_count := 0;
        static_link_id := M3ID.NoID;
        RTException_Raise_id := M3ID.NoID;
        RTException_ResumeRaise_id := M3ID.NoID;
        RTHooks_AssertFailed_id := M3ID.NoID;
        RTHooks_Raise_id := M3ID.NoID;
        RTHooks_ResumeRaise_id := M3ID.NoID;
        RTHooks_ReportFault_id := M3ID.NoID;
        RTHooks_ReportFault_imported_or_declared := FALSE;
        RTStack_ThrowM3Exc_id := M3ID.NoID;
        RT0_ModulePtr_id := M3ID.NoID;
        alloca_id := M3ID.NoID;
        setjmp_id := M3ID.NoID;
        jmpbuf_size_id := M3ID.NoID;
        done_include_setjmp_h := FALSE;

        (* labels *)
        labels_min := FIRST(Label);
        labels_max := LAST(Label);
        labels: REF ARRAY (*Label=INTEGER*) OF BOOLEAN := NIL;

        (* initialization and record declaration support *)

        fields: TextSeq.T := NIL;
        current_offset := 0;
        initializer: TextSeq.T := NIL;
        debug_initializer: CharSeq.T := NIL;
        initializer_comma := "";

        (* initializers are aggregated into arrays to avoid
        redeclaring the types and generating new field names *)

        init_type := Type.Void;
        init_type_count := 0;

        (* line directive support *)
        file: TEXT := NIL;
        line := 0;
        line_directive := ""; (* combination of file/line *)
        nl_line_directive := "\n"; (* line_directive + "\n" *)
        last_char_was_newline := FALSE;
        suppress_line_directive := 0;

        static_link     : Expr_Variable_t := NIL; (* based on M3x86 *)
        current_proc    : Proc_t := NIL; (* based on M3x86 *)
        param_proc      : Proc_t := NIL; (* based on M3x86 *)
        dummy_proc      : Proc_t := NIL; (* avoid null derefs for indirect calls *)
        in_proc         : BOOLEAN := FALSE; (* based on M3x86 *)
        in_proc_call    : BOOLEAN := FALSE; (* based on M3x86 *)
        abort_in_call   := FALSE;
        in_call_indirect := FALSE;
        proc_being_called : Proc_t := NIL;
        report_fault: TEXT := NIL; (* based on M3x86 -- reportlabel, global_var *)
        report_fault_used := FALSE;
        width := 0;
        typedef_defined: TextSetDef.T := NIL;

    METHODS
        Type_Init(type: Type_t; type_text_tail := "") := Type_Init;
        TIntLiteral(type: CGType; READONLY i: Target.Int): TEXT := TIntLiteral;

    OVERRIDES
        end_unit   := end_unit;

        set_error_handler := set_error_handler;
        begin_unit := begin_unit;
        set_source_file := set_source_file;
        set_source_line := set_source_line;
        begin_procedure := begin_procedure;
        end_procedure := end_procedure;
        begin_block := begin_block;
        end_block := end_block;
        note_procedure_origin := note_procedure_origin;
        set_label := set_label;
        jump := jump;
        if_true := if_true;
        if_false := if_false;
        if_compare := if_compare;
        case_jump := case_jump;
        exit_proc := exit_proc;
        load := load;
        store := store;
        load_address := load_address;
        load_indirect := load_indirect;
        store_indirect := store_indirect;
        load_nil := load_nil;
        load_integer := load_target_integer;
        load_float := load_float;
        compare := compare;
        add := add;
        subtract := subtract;
        multiply := multiply;
        divide := divide;
        div := div;
        mod := mod;
        negate := negate;
        abs := abs;
        max := max;
        min := min;
        cvt_int := cvt_int;
        cvt_float := cvt_float;
        set_union := set_union;
        set_difference := set_difference;
        set_intersection := set_intersection;
        set_sym_difference := set_sym_difference;
        set_member := set_member;
        set_compare := set_compare;
        set_range := set_range;
        set_singleton := set_singleton;
        not := not;
        and := and;
        or := or;
        xor := xor;
        shift := shift;
        shift_left := shift_left;
        shift_right := shift_right;
        rotate := rotate;
        rotate_left := rotate_left;
        rotate_right := rotate_right;
        widen := widen;
        chop := chop;
        extract := extract;
        extract_n := extract_n;
        extract_mn := extract_mn;
        insert := insert;
        insert_n := insert_n;
        insert_mn := insert_mn;
        swap := swap;
        pop := cg_pop;
        copy := copy;
        copy_n := copy_n;
        zero := zero;
        zero_n := zero_n;
        loophole := loophole;
        abort := abort;
        check_nil := check_nil;
        check_lo := check_lo;
        check_hi := check_hi;
        check_range := check_range;
        check_index := check_index;
        check_eq := check_eq;
        add_offset := add_offset;
        index_address := index_address;
        start_call_direct := start_call_direct;
        call_direct := call_direct;
        start_call_indirect := start_call_indirect;
        call_indirect := call_indirect;
        start_try := start_try;
        end_try := end_try;
        invoke_direct := invoke_direct;
        invoke_indirect := invoke_indirect;
        landing_pad := landing_pad;
        pop_param := pop_param;
        pop_struct := pop_struct;
        pop_static_link := pop_static_link;
        load_procedure := load_procedure;
        load_static_link := load_static_link;
        comment := comment;
        store_ordered := store_ordered;
        load_ordered := load_ordered;
        exchange := exchange;
        compare_exchange := compare_exchange;
        fence := fence;
        fetch_and_op := fetch_and_op;
    END;

(*---------------------------------------------------------------------------*)

CONST Text_left_brace = "{";
CONST Text_address = "ADDRESS";
CONST Text_int8 = "INT8";
CONST Text_uint8 = "UINT8";
CONST Text_int16 = "INT16";
CONST Text_uint16 = "UINT16";
CONST Text_int32 = "INT32";
CONST Text_uint32 = "UINT32";
CONST Text_int64 = "INT64";
CONST Text_uint64 = "UINT64";

TYPE BitSizeRange_t = [8..64];
(*TYPE BitSizeEnum_t = [8,16,32,64];*)
VAR BitsToCGInt := ARRAY BitSizeRange_t OF CGType { CGType.Void, .. };
VAR BitsToCGUInt := ARRAY BitSizeRange_t OF CGType { CGType.Void, .. };
VAR BitsToUInt := ARRAY BitSizeRange_t OF TEXT {NIL, ..};   (* "UINT8", "UINT16", "UINT32", "UINT64" *)
VAR SignedAndBitsToCGType: ARRAY BOOLEAN, BitSizeRange_t OF CGType;

PROCEDURE SetLineDirective(self: T) =
VAR start := ARRAY BOOLEAN OF TEXT{" /* ", "#"(*"//"*)}[output_line_directives];
    newline := ARRAY BOOLEAN OF TEXT{"", "\n"}[output_line_directives];
    end := ARRAY BOOLEAN OF TEXT{" */ ", "\n"}[output_line_directives];
BEGIN
    IF self.line > 0 AND self.file # NIL THEN
        self.line_directive := start & "line " & IntToDec(self.line) & " \"" & self.file & "\"" & end;
        self.nl_line_directive := newline & self.line_directive;
        IF self.last_char_was_newline THEN
            print(self, self.line_directive);
        ELSE
            print(self, self.nl_line_directive);
        END;
    ELSE
        self.line_directive := "";
        self.nl_line_directive := newline;
    END;
END SetLineDirective;

<*UNUSED*>PROCEDURE Reverse(VAR a: ARRAY OF CHAR) =
VAR i := FIRST(a);
    j := LAST(a);
    self: CHAR;
BEGIN
    WHILE i < j DO
        self := a[i];
        a[i] := a[j];
        a[j] := self;
        INC(i);
        DEC(j);
    END;
END Reverse;

CONST LabelToText = IntToHex;
CONST LabelToHex = IntToHex;

CONST BoolToText = ARRAY BOOLEAN OF TEXT{"FALSE", "TRUE"};

(* Unsigned types are handled seemingly unfortunately quite poorly in Modula-3.
 * In particular we get:
 * TYPE int = INTEGER;
 * TYPE unsigned_int = INTEGER;
 * and more similar. This cannot be correct.
 * Silently ignore all the unsigned 32bit or 64bit type names.
 * This is an unfortunate hack. *)
VAR unsignedMin := LAST(Name);
VAR unsignedMax := FIRST(Name); (* not really needed, part of unsigned *)
VAR unsigned: REF ARRAY OF BOOLEAN; (* index from min to max, subtract min *)

PROCEDURE InitializeUnsigned () =
CONST modules = ARRAY OF TEXT{"BasicCtypes", "Ctypes", "Cstdint", "Cstddef", "Utypes", "WinBaseTypes", "WinNT", "WinDef" };

(* 8 and 16 bit types are ok, they are subranges of integer
 * and actually do have all the expected values.
 * 32bit types are ok in 64bit target, but this code is target-independent *)
CONST types = ARRAY OF TEXT{"UINT32", "UINT64", "SIZE_T", "const_UINT32",
                            "size_t", "uintptr_t", "uint32_t", "uint64_t", "unsigned", "unsigned_int",
                            "unsigned_long", "unsigned_long_int", "unsigned_long_long", "unsigned_long_long_int"};
VAR i := 0;
    id := 0;
    ids := ARRAY [0 .. NUMBER (modules) * NUMBER (types) - 1] OF Name {M3ID.NoID, ..};
BEGIN
  FOR module := 0 TO LAST (modules) DO
    FOR type := 0 TO LAST (types) DO
      id := M3ID.Add (modules [module] & "__" & types [type]);
      unsignedMin := MIN (unsignedMin, id);
      unsignedMax := MAX (unsignedMax, id);
      ids [i] := id;
      INC (i);
    END;
  END;
  unsigned := NEW (REF ARRAY OF BOOLEAN, unsignedMax - unsignedMin + 1);
  FOR i := 0 TO LAST (unsigned^) DO
    <* ASSERT unsigned [i] = FALSE *>
  END;
  FOR i := 0 TO LAST (ids) DO
    unsigned [ids [i] - unsignedMin] := TRUE;
  END;
END InitializeUnsigned;

PROCEDURE IsUnsigned (id: Name): BOOLEAN =
BEGIN
  IF unsigned = NIL THEN
    InitializeUnsigned ();
  END;
  RETURN id >= unsignedMin AND id <= unsignedMax AND unsigned [id - unsignedMin];
END IsUnsigned;

CONST reservedWords = ARRAY OF TEXT{
(* avoid using these identifiers for function names, local variables, parameter names, etc. *)
"assert",
"ALPHA",
"AMD64",
"ARM",
"ARM32",
"ARM64",
"CHAR", (* conflicts with windows.h *)
"DBG",
"NDEBUG",
"NULL", (* NULL occurs in elego\m3msh\src\M3MiniShell.m3 *)
"RISCV",
"RISCV32",
"RISCV64",
"STRUCT",
"DOTDOTDOT",
"INT8",
"INT16",
"INT32",
"INT64",
"UINT8",
"UINT16",
"UINT32",
"UINT64",
"_Float128",
(* TODO fill in more strings here like INT8, STRUCT that we use,
so i.e. they can be used for parameter, local, field names *)
(*
"_ANSI_SOURCE",
"_CHAR_UNSIGNED",
"_CLR_VER",
"_CPPRTTI",
"_CPPUNWIND",
"_DARWIN_C_SOURCE",
"_DEBUG",
"_DLL",
"_INTEGRAL_MAX_BITS",
"_MANAGED",
"_MSC_EXTENSIONS",
"_MSC_VER",
"_MT",
"_M_ALPHA",
"_M_CEE",
"_M_CEE_PURE",
"_M_CEE_SAFE",
"_M_IA64",
"_M_IX86",
"_M_IX86_FP",
"_M_MPPC",
"_M_MRX000",
"_M_PPC",
"_M_X64",
"_NATIVE_WCHAR_T_DEFINED",
"_OPENMP",
"_POSIX_C_SOURCE",
"_PTRDIFF_T",
"_SIZE_T",
"_VC_NODEFAULTLIB",
"_WCHAR_T",
"_WCHAR_T_DEFINED",
"_WIN32",
"_WIN64",
"_WINT_T",
"_Wp64",
"__CLR_VER",
"__COUNTER__",
"__DARWIN_NULL",
"__DATE__",
"__FILE__",
"__FUNCDNAME__",
"__FUNCSIG__",
"__FUNCTION__",
"__GNUC_MINOR__",
"__GNUC__",
"__LINE__",
"__MSVC_RUNTIME_CHECKS",
"__STDC__",
"__STDDEF_H__",
"__SUNPRO_C",
"__SUNPRO_CC",
"__TIMESTAMP__",
"__TIME__",
"__VA_ARGS__",
"__amd64",
"__based",
"__builtin_offsetof",
"__cdecl",
"__clrcall",
"__cplusplus",
"__cplusplus_cli",
"__darwin_ptrdiff_t",
"__darwin_size_t",
"__darwin_wchar_t",
"__darwin_wint_t",
"__declspec",
"__except",
"__fastcall",
"__finally",
"__forceinline",
"__i386",
"__inline",
"__int16",
"__int32",
"__int64",
"__int8",
"__need_NULL",
"__need_ptrdiff_t",
"__need_size_t",
"__need_wchar_t",
"__need_wint_t",
"__offsetof",
"__restrict",
"__sparc",
"__sparcv9",
"__sptr",
"__stdcall",
"__sun",
"__thiscall",
"__try",
"__unaligned",
"__uptr",
"__w64",
"__wchar_t",
"_based",
"_cdecl",
"_clrcall",
"_declspec",
"_fastcall",
"_restrict",
"_sptr",
"_stdcall",
"_thiscall",
"_unaligned",
"_uptr",
"_w64",
"sun",
*)
"and",
"and_eq",
"asm",
"assert",
"auto",
"bitand",
"bitor",
"bool",
"break",
"case",
"catch",
"char",
"class",
"compl",
"const",
"const_cast",
"continue",
"default",
"delete",
"do",
"double",
"dynamic_cast",
"else",
"enum",
"except",
"explicit",
"export",
"extern",
"false",
"float",
"for",
"friend",
"goto",
"if",
"inline",
"int",
"long",
"main",
"mutable",
"namespace",
"new",
"not",
"not_eq",
"nullptr",
"offsetof",
"operator",
"or",
"or_eq",
"private",
"protected",
"ptrdiff_t",
"public",
"register",
"reinterpret_cast",
"return",
"s_addr", (* a macro on Solaris *)
"short",
"signed",
"size_t",
"sizeof",
"static",
"static_cast",
"string",
"struct",
"switch",
"template",
"this",
"throw",
"true",
"try",
"typedef",
"typeid",
"typename",
"union",
"unsigned",
"using",
"virtual",
"void",
"volatile",
"wchar_t",
"while",
"wint_t",
"wmain",
"xor",
"xor_eq",

(* hack
The right fix here includes multiple passes.
  - import_procedure is called on unused function
    only declare them if they are otherwise referenced
Cstring.i3 declares strcpy and strcat incorrectly..on purpose.
*)
"strcpy", "strcat",

(* more incorrect declarations *)
"signgam", "cabs", "frexp", "modf",

(* brk, sbrk deprecated on MacOS X 10.10.4, ok on 10.5.8. *)
"brk", "sbrk",

(* st_mtime is a macro on Linux and cannot be used along with #include sys/stat.h *)
"st_mtime",

(* symbols internal to the generated code *)
"M3_HIGH_BITS",
"M3_LOW_BITS",
"m3_set_range",
"m3_set_intersection",
"m3_set_sym_difference",
"m3_set_union",
"WORD_T",
"STRUCT",
"INT8", "UINT8", "INT16", "UINT16", "INT32", "UINT32", "INT64", "UINT64",
"m3_eq",
"m3_ne",
"m3_gt",
"m3_ge",
"m3_lt",
"m3_le",
"m3_xor",
"m3_check_range",
"GCC_VERSION"
};

(*
CONST suppressImports = ARRAY OF TEXT{
"strcpy", "strcat",
"signgam", "cabs", "frexp", "modf",
"brk", "sbrk",
};
*)

PROCEDURE ReplaceName (self: T; VAR id: Name) =
VAR replacement := 0;
    replacementNames_Table := self.replacementNames_Table;
BEGIN
  IF replacementNames_Table = NIL THEN
    replacementNames_Table := NEW(IntIntTbl.Default).init(NUMBER(reservedWords));
    self.replacementNames_Table := replacementNames_Table;
    FOR i := FIRST(reservedWords) TO LAST(reservedWords) DO
      WITH text = reservedWords[i] DO
        EVAL replacementNames_Table.put(M3ID.Add(text), M3ID.Add("m3_" & text));
      END;
    END;
  END;
  IF replacementNames_Table.get(id, replacement) THEN
    id := replacement;
  END;
END ReplaceName;

PROCEDURE AnonymousCounter(self: T): INTEGER =
BEGIN
    INC(self.anonymousCounter, 1 + ORD(self.anonymousCounter = 385)); (* avoid "i386" -- really, it happened *)
    RETURN self.anonymousCounter;
END AnonymousCounter;

(* e.g. padding fields within a struct *)
PROCEDURE GenerateNameLocal(self: T): Name =
BEGIN
    RETURN M3ID.Add("L_" & IntToDec(AnonymousCounter(self)));
END GenerateNameLocal;

(* e.g. so if we concatenate many files, still unique *)
PROCEDURE GenerateNameGlobal(self: T): Name =
BEGIN
    RETURN M3ID.Add(self.unique & IntToDec(AnonymousCounter(self)));
END GenerateNameGlobal;

PROCEDURE GenerateNameLocalText(self: T): TEXT =
BEGIN
    RETURN NameT(GenerateNameLocal(self));
END GenerateNameLocalText;

PROCEDURE Assert(self: T; value: BOOLEAN; message: TEXT) =
<*FATAL Wr.Failure, Thread.Alerted*>
BEGIN
  IF NOT value THEN
    RTIO.PutText("Assertion failure: " & message);
    RTIO.Flush();
    IF self # NIL AND self.c # NIL THEN
      Wr.Flush(self.c);
    END;
  END;
  <* ASSERT value *>
END Assert;

(* This is not just for procedures. *)
PROCEDURE Proc_FixName(self: T; name: Name): Name =
VAR text: TEXT := NIL;
BEGIN
    IF name = M3ID.NoID THEN
        RETURN GenerateNameGlobal(self);
    END;
    text := NameT (name);
    IF Text.GetChar (text, 0) = '*' THEN
        Assert(self, Text.Length(text) = 1, "Text.Length(text) = 1");
        Err(self, "almost unnamed function");
        RETURN GenerateNameLocal(self);
    END;
    RETURN name;
END Proc_FixName;

(* segment names are not unique if files are concatenated; this fixes that
   TODO: Handle it in m3front *)
PROCEDURE Segment_FixName(self: T; name: Name): Name =
VAR text := NameT(name);
    ch: CHAR;
BEGIN
  IF Text.Length(text) > 2 AND Text.GetChar(text, 1) = '_' THEN
    ch := Text.GetChar(text, 0);
    IF ch = 'M' OR ch = 'I' THEN
      name := M3ID.Add(self.unique & text);
    END;
  END;
  RETURN name;
END Segment_FixName;

PROCEDURE Var_FixName(self: T; name: Name; imported_or_exported: BOOLEAN): Name =
VAR name1 := name;
BEGIN
    name := Proc_FixName(self, name);
    (* workaround: begin/end_block should keep the names separate,
     * but they do nothing until import_procedure all moved up.
     * e.g. ETimer__Push() has parameter and local "self"
     *)
    IF NOT imported_or_exported AND name1 # self.static_link_id THEN
        name := M3ID.Add(NameT(name) & "_L_" & IntToDec(AnonymousCounter(self)));
    END;
    RETURN Segment_FixName(self, name);
END Var_FixName;

TYPE Type_State = {None, ForwardDeclared, CanBeDefined, Defined};

PROCEDURE TypeText (self: T; cgtype: CGType; typeid: TypeUID; name: M3ID.T; type_text: TEXT := NIL): TEXT =
VAR type: Type_t := NIL;
    typename_text: TEXT := NIL;
BEGIN
  (* All typeids must be known, though this is maybe overkill.
   * Resolve typeid to type, which must succeed.
   *)
  IF typeid # -1 AND typeid # 0 AND NOT ResolveType(self, typeid, type) THEN
    Err(self, "TypeText:"
              & " unknown typeid:" & TypeIDToText(typeid)
              & " type:" & cgtypeToText[cgtype]
              & " name:" & TextOrNil(NameT(name)) & "\n");
  END;

  (* cgtype, typeid, name, type_text are all redundant and mostly optional
   * order of preference:
   *  type_text (very rare, for internal calls, not from m3front)
   *  name (somewhat common)
   *  typeid (very common; almost required, except not with type_text)
   *  cgtype (required, but could be merely "struct")
   *)
  IF type_text = NIL THEN
    IF type # NIL THEN
      IF debug THEN
        type_text := type.text & " /*TypeText1*/ ";
      ELSE
        type_text := type.text & " ";
      END;
      IF cgtype = CGType.Addr AND NOT PassStructsByValue AND (type.isRecord() OR type.isArray()) THEN (* TODO remove this *)
        IF debug THEN
          type_text := type_text & " * /*TypeText2*/ ";
        ELSE
          type_text := type_text & "* ";
        END;
      END;
    ELSE
      IF debug THEN
        type_text := cgtypeToText[cgtype] & " /*TypeText3*/ ";
      ELSE
        type_text := cgtypeToText[cgtype] & " ";
      END;
    END;
  END;

  (* If typename is already defined, such as from m3core.h, use that.
   * Else typedef it to be type_text, which is the resolved
   * lowlevel CG type like Int32, Int64, Address, or type_text.
   *
   * TODO Create a Typename_t here and let it resolve.
   *)
  IF name # 0 THEN
    typename_text := NameT (name);
    IF NOT self.typedef_defined.insert(typename_text) THEN
      ifndef(self, typename_text, "//7");
      IF type_text # typename_text THEN (* pointer check is opportunistic, there are duplicates of some sort *)
        print(self, "typedef " & type_text & " " & typename_text & ";");
      END;
      endif(self);
    END;
    RETURN typename_text;
  END;

  RETURN type_text;
END TypeText;

TYPE Type_t = OBJECT
    self : T := NIL;
    class: TEXT := NIL;
    fmtValue: TEXT := NIL;
    bit_size := 0;  (* FUTURE Target.Int or LONGINT *)
    typeid: TypeUID := 0;
    text: TEXT := NIL;
    hash_text: TEXT := NIL;
    base_text: TEXT := NIL;
    cgtype: CGType := CGType.Addr;
    state := Type_State.None;
METHODS
(* public (Uppercase) *)
    Define(self: T) := Type_Define;
    CanBeDefined(self: T): BOOLEAN := Type_CanBeDefined;
    IsDefined(): BOOLEAN := Type_IsDefined;
    ForwardDeclare(self: T) := Type_ForwardDeclare; (* useful for structs *)
    IsForwardDeclared(): BOOLEAN := Type_IsForwardDeclared; (* useful for structs *)
    (* GetMinimumBitSize(): INTEGER FUTURE Target.Int := Type_GetMinimumBitSize; *)

(* protected lowercase) *)
    fmtFields (): TEXT := Type_fmtFields;
    canBeForwardDeclared(self: T): BOOLEAN := type_canBeForwardDeclared_false; (* useful for structs *)
    forwardDeclare(self: T) := type_forwardDeclare; (* useful for structs *)
    define(self: T);
    canBeDefined(self: T): BOOLEAN := type_canBeDefined_false;
    (* not used isOrdinal(): BOOLEAN := type_isType_false; *)
    (* not used isInteger(): BOOLEAN := type_isType_false; *)
    (* not used isFloat(): BOOLEAN := type_isType_false; *)
    isRecord(): BOOLEAN := type_isType_false;
    isArray(): BOOLEAN := type_isType_false;
    (* not used isEnum(): BOOLEAN := type_isType_false; *)
    (* not used isSubrange(): BOOLEAN := type_isType_false; *)
    (* not used isPointer(): BOOLEAN := type_isType_false; *)
    isPacked(): BOOLEAN := type_isType_false;
    toPacked(): Packed_t := type_toPacked_nil;
    (* getMinimumBitSize(): INTEGER FUTURE Target.Int := type_getMinimumBitSize; *)
END;

(*
PROCEDURE Type_GetMinimumBitSize(type: Type_t): INTEGER FUTURE Target.Int =
BEGIN
    RETURN type.getMinimumBitSize();
END Type_GetMinimumBitSize;

PROCEDURE type_getMinimumBitSize(type: Type_t): INTEGER FUTURE Target.Int =
BEGIN
    RETURN type.bit_size;
END type_getMinimumBitSize;
*)

PROCEDURE type_toPacked_nil(<*UNUSED*>type: Type_t): Packed_t =
BEGIN
    RETURN NIL;
END type_toPacked_nil;

PROCEDURE type_isType_true(<*UNUSED*>type: Type_t): BOOLEAN =
BEGIN
    RETURN TRUE;
END type_isType_true;

PROCEDURE type_isType_false(<*UNUSED*>type: Type_t): BOOLEAN =
BEGIN
    RETURN FALSE;
END type_isType_false;

PROCEDURE Type_IsForwardDeclared(type: Type_t): BOOLEAN =
VAR result := type.state = Type_State.Defined OR type.state = Type_State.ForwardDeclared;
BEGIN
    IF type.self # NIL AND debug_types THEN
      comment (type.self, "Type_IsForwardDeclared " & Type_Fmt (type) & " " & Fmt.Int (ORD (result)));
    END;
    RETURN result;
END Type_IsForwardDeclared;

PROCEDURE Type_IsDefined (type: Type_t): BOOLEAN =
VAR result := type.state = Type_State.Defined;
BEGIN
    IF type.self # NIL AND debug_types THEN
      comment (type.self, "Type_IsDefined " & Type_Fmt (type) & " " & Fmt.Int (ORD (result)));
    END;
    RETURN result;
END Type_IsDefined;

PROCEDURE type_canBeForwardDeclared_false(<*UNUSED*>type: Type_t; <*UNUSED*>self: T): BOOLEAN =
BEGIN
    RETURN FALSE;
END type_canBeForwardDeclared_false;

PROCEDURE type_canBeForwardDeclared_true(<*UNUSED*>type: Type_t; <*UNUSED*>self: T): BOOLEAN =
BEGIN
    RETURN TRUE;
END type_canBeForwardDeclared_true;

PROCEDURE type_forwardDeclare(<*UNUSED*>type: Type_t; <*UNUSED*>self: T) =
BEGIN
END type_forwardDeclare;

PROCEDURE Type_CanBeDefined(type: Type_t; self: T): BOOLEAN =
BEGIN
    IF type.state = Type_State.Defined THEN
      IF debug_types THEN
          comment (self, "Type_CanBeDefined1 result:false type:" & Type_Fmt (type));
      END;
      RETURN FALSE;
    END;
    IF type.state = Type_State.CanBeDefined THEN
      IF debug_types THEN
        comment (self, "Type_CanBeDefined2 result:true type:" & Type_Fmt (type));
      END;
      RETURN TRUE;
    END;
    IF type.canBeDefined(self) THEN
      type.state := Type_State.CanBeDefined;
      IF debug_types THEN
        comment (self, "Type_CanBeDefined3 result:true type:" & Type_Fmt (type));
      END;
      RETURN TRUE;
    END;
    IF debug_types THEN
      comment (self, "Type_CanBeDefined4 result:false type:" & Type_Fmt (type));
    END;
    RETURN FALSE;
END Type_CanBeDefined;

PROCEDURE Type_Define(type: Type_t; self: T) =
BEGIN
    IF NOT type.CanBeDefined(self) THEN
      IF debug_types THEN
        comment (self, "Type_Define1 type:" & Type_Fmt (type));
      END;
      RETURN;
    END;

    type.define(self);
    type.state := Type_State.Defined;

    IF debug_types THEN
      comment (self, "Type_Define2 state:=defined type:" & Type_Fmt (type));
    END;
END Type_Define;

PROCEDURE Type_ForwardDeclare(type: Type_t; self: T) =
BEGIN
    IF ORD(type.state) >= ORD(Type_State.ForwardDeclared) OR NOT type.canBeForwardDeclared(self) THEN
      RETURN;
    END;
    type.forwardDeclare(self);
    IF ORD(type.state) < ORD(Type_State.ForwardDeclared) THEN
        type.state := Type_State.ForwardDeclared;
    END;
END Type_ForwardDeclare;

TYPE Type_CanBeDefinedTrue_t = Type_t OBJECT
OVERRIDES
    canBeDefined := type_canBeDefined_true;
END;

PROCEDURE type_typedef(type: Type_t; self: T) =
(* A reusable value for Type_Define. *)
BEGIN
  IF NOT self.typedef_defined.insert(type.text) THEN
    ifndef (self, type.text);
    print(self, "/*type_typedef*/typedef " & cgtypeToText[type.cgtype] & " " & type.text & ";\n");
    endif (self);
  END;
END type_typedef;

PROCEDURE type_canBeDefined_true(<*UNUSED*>type: Type_CanBeDefinedTrue_t; <*UNUSED*>self: T): BOOLEAN =
BEGIN
    RETURN TRUE;
END type_canBeDefined_true;

PROCEDURE type_canBeDefined_false(<*UNUSED*>type: Type_t; <*UNUSED*>self: T): BOOLEAN =
BEGIN
    RETURN FALSE;
END type_canBeDefined_false;

TYPE PointerOrTypename_t = Type_t OBJECT
  refers_to_type: Type_t := NIL;
  refers_to_typeid: TypeUID := 0;
OVERRIDES
  fmtFields := PointerOrTypename_fmtFields;
  canBeDefined := pointerOrTypename_canBeDefined;
END;

TYPE Pointer_t = PointerOrTypename_t OBJECT
  target_typename: TEXT := NIL; (* optional *)
  brand: TEXT := NIL;           (* optional *)
  traced := FALSE;              (* optional *)
OVERRIDES
  define := pointer_define;
END;

TYPE Typename_t = PointerOrTypename_t OBJECT
  name := M3ID.NoID;
  replace := FALSE;
OVERRIDES
  define := typename_define;
END;

PROCEDURE pointer_define(type: Pointer_t; self: T) =
(* Does branding make a difference? *)
VAR x := self;
    target_typename := type.target_typename;
BEGIN
    type.target_typename := NIL;

    (* A reference to itself (TYPE FOO = REF FOO), or one whose target
       cannot be named because it is part of a cycle of references (TYPE
       R2 = REF REF R2, c126): canBeDefined leaves refers_to_type NIL.  A
       C void* serves, as M3C casts references where it uses them. *)
    IF type.refers_to_typeid = type.typeid
       OR (target_typename = NIL AND type.refers_to_type = NIL) THEN
      print(x, "typedef void* " & type.text & ";\n");
      RETURN;
    END;

    IF type.refers_to_type # NIL THEN
      type.refers_to_type.ForwardDeclare(self);
    END;

    IF target_typename = NIL THEN
      (* If no typename given fallback to the existing name, usually a hash.
       * The cases are for example:
       * 1. Reference a hash:
       *    REF RECORD .. END; => *T123...
       * 2. Reference a name in context:
       *    REF T => *T;
       * 3. Reference a hash that has been given a name otherwise:
       *    TYPE T = RECORD .. END;
       *    REF RECORD .. END; => *T
       *)
      target_typename := type.refers_to_type.text;
    END;

    target_typename := target_typename & "*";
    (* TODO This typedef is not likely needed, given the subsequent rendering as target*.
     * And then this replacement can be done immediately without waiting for target
     * to be defined. *)
    print(x, "typedef " & target_typename & TypeIDToText(type.typeid) & ";\n");
    IF debug_types THEN
      x.comment ("1replacing " & type.text & " with " & target_typename);
    END;
    type.text := target_typename; (* with the star *)

END pointer_define;

PROCEDURE typename_define (typename: Typename_t; self: T) =
VAR x := self;
    typetext := typename.text;
    refers_to_type := typename.refers_to_type;
BEGIN

    IF refers_to_type # NIL THEN
      refers_to_type.ForwardDeclare(self);
    END;

    IF NOT x.typedef_defined.insert(typetext) THEN
      ifndef (self, typetext, "//8");
      (* TODO It might be possible to eliminate the hashed names. *)
      print(x, "typedef " & refers_to_type.base_text & " " & typetext & ";");
      IF refers_to_type # NIL
         AND typename.replace
         AND refers_to_type.text = refers_to_type.hash_text
         AND NOT IsUnsigned (typename.name) THEN (* Modula3 unsigned types are a problem. *)
        IF debug_types THEN
          x.comment ("2replacing-not " & refers_to_type.text & " with " & typetext);
        END;
        (* A problem with type replacement is inconsistencies across files.
         * For example, sometimes Tunderlying is replaced with int, sometimes const_int.
        refers_to_type.text := typetext;
         *)
      ELSE
        IF debug_types THEN
          IF refers_to_type = NIL THEN
            x.comment ("3replacing-not NIL with " & typetext);
          ELSE
            x.comment ("3replacing-not " & refers_to_type.text & " with " & typetext);
          END;
          x.comment ("4 " & Fmt.Int(ORD(typename.replace)));
          IF refers_to_type # NIL THEN
            x.comment ("5 " & Fmt.Int(ORD(refers_to_type.text = refers_to_type.hash_text)));
            (* wait for m3core upate
            x.comment ("6 hash_text:" & RTIO.FmtRef(refers_to_type.hash_text) & " text:" & RTIO.FmtRef(refers_to_type.text));
            *)
          END;
        END;
      END;
      endif (self);
    END;
END typename_define;

TYPE Packed_t = Type_t OBJECT
    base_typeid: TypeUID := 0;
    base_type: Type_t := NIL;
OVERRIDES
    define := packed_define;
    canBeDefined := packed_canBeDefined;
    isPacked := type_isType_true;
    toPacked := packed_toPacked;
(* not used
    isOrdinal := packed_isOrdinal;
    isInteger := packed_isInteger;
    isFloat := packed_isFloat; *)
    isRecord := packed_isRecord;
    isArray := packed_isArray;
(* not used
    isEnum := packed_isEnum;
    isSubrange := packed_isSubrange;
    isPointer := packed_isPointer; *)
END;

PROCEDURE packed_toPacked(type: Packed_t): Packed_t =
BEGIN
    RETURN type;
END packed_toPacked;

(* The C type of a packed type.

   Most packed types have their base's C type.  BITS 3 FOR [0..7] is a
   UINT8, as [0..7] is; where it is a field of three bits, the field's
   declaration says so (record_define), not the type.

   There are two exceptions.  In each the packed type is larger than its
   base wherever it is a whole variable, field or element, and its C type
   has to be that size too, or an array or a record of it would be
   declared smaller in C than it is.  PackedIsOtherCInteger and
   PackedIsPaddedStruct say which types they are; packed_define declares
   them, and CBitSize gives the size of what it declared. *)

(* Whether C has an integer type of this many bits. *)
PROCEDURE IsCIntegerSize(bit_size: INTEGER): BOOLEAN =
BEGIN
    RETURN bit_size = 8 OR bit_size = 16 OR bit_size = 32 OR bit_size = 64;
END IsCIntegerSize;

(* The first exception: an integer packed into a size that is not its
   base's, where C has an integer type of that size.  [0..9] is 8 bits
   and a UINT8.  BITS 16 FOR [0..9] is 16 bits, and is a UINT16: signed
   or unsigned as its base is, and of its own size. *)
PROCEDURE PackedIsOtherCInteger(type: Packed_t): BOOLEAN =
VAR base := type.base_type;
BEGIN
    RETURN (cgtypeIsSignedInt[base.cgtype] OR cgtypeIsUnsignedInt[base.cgtype])
        AND type.bit_size # base.bit_size
        AND IsCIntegerSize(type.bit_size);
END PackedIsOtherCInteger;

(* The second exception: a record or an array packed into more bits than
   it has, by a whole number of bytes.  BITS 64 FOR RECORD a, b: CHAR END
   is a struct of the record and six more bytes. *)
PROCEDURE PackedIsPaddedStruct(type: Packed_t): BOOLEAN =
VAR base := type.base_type;
BEGIN
    RETURN (base.isRecord() OR base.isArray())
        AND type.bit_size > base.bit_size
        AND (type.bit_size - base.bit_size) MOD 8 = 0;
END PackedIsPaddedStruct;

PROCEDURE packed_define(type: Packed_t; self: T) =
VAR x := self;
    base := type.base_type;
    signed: BOOLEAN;
    cgtype: CGType;
    rest_bytes: INTEGER;
BEGIN
    base.Define(self);
    IF PackedIsOtherCInteger(type) THEN
        signed := cgtypeIsSignedInt[base.cgtype];
        cgtype := SignedAndBitsToCGType[signed][type.bit_size];
        print(x, "typedef " & cgtypeToText[cgtype] & " " & type.text & ";\n");
    ELSIF PackedIsPaddedStruct(type) THEN
        rest_bytes := (type.bit_size - base.bit_size) DIV 8;
        print(x, "typedef struct{" & base.text & " _base;UINT8 _rest["
                 & IntToDec(rest_bytes) & "];} " & type.text & ";\n");
    ELSE
        print(x, "typedef " & base.text & " " & type.text & ";\n");
    END;
END packed_define;

(* The size in bits of the C type that Define gives 'type'.  That is
   type.bit_size, except for a packed type that has its base's C type. *)
PROCEDURE CBitSize(type: Type_t): INTEGER =
VAR packed: Packed_t;
BEGIN
    IF NOT type.isPacked() THEN RETURN type.bit_size END;
    packed := type.toPacked();
    IF packed.base_type = NIL THEN RETURN type.bit_size END;
    IF PackedIsOtherCInteger(packed) OR PackedIsPaddedStruct(packed) THEN
        RETURN type.bit_size;
    END;
    RETURN CBitSize(packed.base_type);
END CBitSize;

PROCEDURE packed_canBeDefined(type: Packed_t; self: T): BOOLEAN =
BEGIN
    RETURN ResolveType(self, type.base_typeid, type.base_type)
        AND (type.base_type.IsDefined() (*OR type.base_type.CanBeDefined(self)*));
END packed_canBeDefined;

PROCEDURE packed_isArray(type: Packed_t): BOOLEAN =
BEGIN
    RETURN type.base_type.isArray();
END packed_isArray;

PROCEDURE packed_isRecord(type: Packed_t): BOOLEAN =
BEGIN
    RETURN type.base_type.isRecord();
END packed_isRecord;

PROCEDURE ResolveType(self: T; typeid: INTEGER; VAR type: Type_t): BOOLEAN =
BEGIN
    IF type # NIL THEN
      IF debug_types THEN
        self.comment("ResolveType1 TRUE typeid:" & TypeIDToText(typeid));
      END;
      RETURN TRUE;
    END;
    type := TypeidToType_Get(self, typeid);
    IF debug_types THEN
      self.comment("ResolveType2 " & BoolToText[type # NIL] & " typeid:" & TypeIDToText(typeid));
    END;
    RETURN type # NIL;
END ResolveType;

PROCEDURE pointerOrTypename_canBeDefined(type: PointerOrTypename_t; self: T): BOOLEAN =
BEGIN

  (* We have recursive types TYPE FOO = UNTRACED REF FOO. Typos actually. *)
  IF type.refers_to_typeid = type.typeid THEN
    IF type.typeid = 0 THEN
      Err(self, "1type.typeid = 0"); (* really for the flush *)
    END;
    <* ASSERT type.typeid # 0 *>
    IF debug_types THEN
      self.comment("pointerOrTypename_canBeDefined1 result true " & Type_Fmt (type));
    END;
    RETURN TRUE;
  END;

  <* ASSERT type # type.refers_to_type *>

  (* Resolve typeid to type. *)
  IF type.refers_to_type = NIL THEN
    IF type.refers_to_typeid = 0 THEN
      Err(self, "2type.refers_to_typeid = 0");
    END;

    IF type.refers_to_typeid = -1 THEN
      Err(self, "3type.refers_to_typeid = -1");
    END;

    <* ASSERT type.refers_to_typeid # 0 AND type.refers_to_typeid # -1 *>

    IF NOT ResolveType(self, type.refers_to_typeid, type.refers_to_type) THEN
      IF debug_types THEN
        self.comment("pointerOrTypename_canBeDefined2 result false " & Type_Fmt (type) & " refers_to " & TypeIDToText (type.refers_to_typeid) & " " & Type_Fmt (type.refers_to_type));
      END;
      RETURN FALSE;
    END;
  END;

  <* ASSERT type # type.refers_to_type *>

  IF NOT (type.refers_to_type.IsForwardDeclared() OR type.refers_to_type.IsDefined() (*OR type.refers_to_type.CanBeDefined(self)*)) THEN
    IF debug_types THEN
      self.comment("pointerOrTypename_canBeDefined3 false"
        & " type:" & Type_Fmt (type)
        & " refers_to:" & Type_Fmt (type.refers_to_type));
    END;
    RETURN FALSE;
  END;

  IF debug_types THEN
    self.comment("pointerOrTypename_canBeDefined4 result true " & Type_Fmt (type) & " refers_to " & Type_Fmt (type.refers_to_type));
  END;
  RETURN TRUE;
END pointerOrTypename_canBeDefined;

(* We need "Ordinal_t" as base for: Integer_t, Enum_t, Subrange_t *)

TYPE Ordinal_t = Type_CanBeDefinedTrue_t OBJECT
OVERRIDES
    define := type_typedef;
    (* not used isOrdinal := type_isType_true; *)
END;

TYPE Integer_t = Ordinal_t OBJECT
OVERRIDES
    define := type_typedef;
    (* not used isInteger := type_isType_true; *)
    canBeDefined := type_canBeDefined_true;
END;

TYPE Float_t = Type_CanBeDefinedTrue_t OBJECT
OVERRIDES
    define := type_typedef;
    (* not used isFloat := type_isType_true; *)
    canBeDefined := type_canBeDefined_true;
END;

TYPE Field_t = REF RECORD
    bit_offset, bit_size, typeid := -1;
    name: Name := 0;
    type: Type_t := NIL;
END;

TYPE Record_t = Type_t OBJECT
    fields: RefSeq.T := NIL; (* Field_t *)
    c_align := 1; (* CAlign of its struct, once record_define has run *)
    c_max_align := 1; (* and CMaxAlign *)
OVERRIDES
    canBeForwardDeclared := type_canBeForwardDeclared_true;
    forwardDeclare := record_forwardDeclare;
    canBeDefined := record_canBeDefined;
    define := record_define;
    isRecord := type_isType_true;
END;

PROCEDURE record_forwardDeclare(type: Record_t; self: T) =
VAR id := type.text;
BEGIN
    (*  typedef struct foo foo is different than
        struct foo; typedef struct foo foo, in the presence of C++ namespaces?,
        so use the second form
    *)
    IF debug THEN
      comment (self, "record_forwardDeclare " & Type_Fmt (type));
    END;
    print(self, "/*record_forwardDeclare*/struct " & id & ";typedef struct " & id & " " & id & ";\n");
END record_forwardDeclare;

PROCEDURE record_canBeDefined(type: Record_t; self: T): BOOLEAN =
VAR field: Field_t := NIL;
    fields := type.fields;
BEGIN
    IF debug THEN
      comment (self, "record_canBeDefined " & Type_Fmt (type));
    END;
    FOR i := 0 TO fields.size() - 1 DO
        field := NARROW(fields.get(i), Field_t);
        Assert(self, field # NIL, "field # NIL");
        IF NOT ResolveType(self, field.typeid, field.type) THEN
            RETURN FALSE;
        END;
        IF NOT ((field.type.IsDefined() (*OR field.type.CanBeDefined(self)*))) THEN
            RETURN FALSE;
        END;
    END;
    RETURN TRUE;
END record_canBeDefined;

(* ifndef so multiple files can be concatenated and compiled at once *)
PROCEDURE ifndef(self:T; id: TEXT; comment: TEXT := NIL) =
BEGIN
  IF debug_verbose AND comment # NIL THEN
    print (self, "\n#ifndef " & id & "\n#define " & id & " " & id & comment & "\n");
  ELSE
    print (self, "\n#ifndef " & id & "\n#define " & id & " " & id & "\n");
  END
END ifndef;

PROCEDURE endif(self: T) =
BEGIN
  print(self, "\n#endif\n");
END endif;

PROCEDURE record_define(record: Record_t; self: T) =
VAR x := self;
    fields := record.fields;
    field_count := fields.size();
    bit_size := record.bit_size;
    bit_offset := 0;  (* the end of the members so far: a whole byte *)
    bits_end := 0;    (* the end of the bit fields so far, which have none *)
    field: Field_t := NIL;
    name := "";
    align, max_align, struct_align := 1;
    as_bytes := FALSE;
    checks := "";  (* where padding is left to C, C checks the offsets *)

  PROCEDURE Bytes(end: INTEGER) =
  (* a member of the bytes from bit_offset to end, rounded up *)
  VAR n := (end - bit_offset + 7) DIV 8;
  BEGIN
    IF n > 0 THEN
        print(x, "UINT8 " & GenerateNameLocalText(x) & "[" & IntToDec(n) & "];\n");
        INC(bit_offset, n * 8);
    END;
  END Bytes;

BEGIN
    IF debug THEN
      comment (self, "record_define " & Type_Fmt (record));
    END;

    FOR j := 0 TO field_count - 1 DO
        NARROW(record.fields.get(j), Field_t).type.Define(self);
    END;

    ifndef(x, record.base_text); (* ifdef so multiple files can be concatenated and compiled at once *)

    IF debug THEN
      print(x, "/*record_define*/struct " & record.base_text & "{\n");
    ELSE
      print(x, "struct " & record.base_text & "{\n");
    END;

    FOR j := 0 TO field_count - 1 DO
        field := NARROW(record.fields.get(j), Field_t);
        (* A field of no size (an empty array, set or record) has no member.
           C++ gives an empty type a byte, which would put the fields after
           it past their Modula-3 offsets.  It holds nothing, and M3C reaches
           fields by their offsets, never by name. *)
        IF field.bit_size > 0 THEN
            name := NameT(field.name);
            IF field.bit_offset < MAX(bit_offset, bits_end) THEN
                Err(x, "fields not in offset order bit_offset:" & IntToDec(MAX(bit_offset, bits_end)) & " field.bit_offset:" &
                    IntToDec(field.bit_offset) & " name:" & name);
            END;
            IF field.bit_offset MOD 8 # 0 OR field.bit_size MOD 8 # 0 THEN
                (* A bit field.  C does not say where it puts one: a UINT16 of
                   10 bits after one of 12 starts at the next UINT16, and what
                   follows is misplaced.  The struct has the bytes that the bit
                   fields are in, before the next member or its end. *)
                IF NOT field.type.isPacked() THEN
                    Err(x, "bitfield is not packed?");
                END;
                bits_end := field.bit_offset + field.bit_size;
            ELSE
                Bytes(bits_end);
                as_bytes := FieldIsBytes(field, bit_size);
                (* Padding that C inserts anyway, before a field at the next
                   offset its alignment allows, is not written: as a member it
                   would be data, which changes how the ABI passes the struct
                   (SysV x86-64 classes {double; float; char[4]} INTEGER in its
                   second eightbyte, where {double; float} is SSE). *)
                align := CAlign(field.type);
                IF NOT as_bytes
                   AND field.bit_offset DIV 8 = RoundUpBytes(bit_offset DIV 8, align) THEN
                    IF field.bit_offset > bit_offset THEN
                        checks := checks & "typedef char " & record.base_text & "_"
                            & name & "_offset[M3_OFFSETOF(struct " & record.base_text
                            & "," & name & ")==" & IntToDec(field.bit_offset DIV 8)
                            & "?1:-1];";
                    END;
                    bit_offset := field.bit_offset;
                END;
                Bytes(field.bit_offset);
                IF as_bytes THEN
                    print(x, "UINT8 " & name & "[" & IntToDec(field.bit_size DIV 8) & "];\n");
                ELSE
                    print(x, field.type.text & " " & name & ";\n");
                    max_align := MAX(max_align, align);
                    struct_align := MAX(struct_align, CMaxAlign(field.type));
                END;
                INC(bit_offset, field.bit_size);
            END;
        END;
    END;
    Bytes(bits_end);

    IF bit_offset > RoundUpBytes(bit_size, 8) THEN
        Err(x, "record fields exceed record");
    END;
    record.c_align := max_align;
    record.c_max_align := struct_align;
    (* pad out end of record, but for the padding C inserts anyway, as above *)
    IF NOT (bit_offset > 0 AND (bit_size MOD 8) = 0
            AND bit_size DIV 8 = RoundUpBytes(bit_offset DIV 8, max_align)) THEN
        Bytes(bit_size);
    END;
    print(x, "};");
    SizeCheck(x, record.base_text, bit_size);
    (* The C compiler checks that its padding is the record's: the offset
       of each field whose padding it inserts, and with SizeCheck the tail.
       (Leaving tail padding to C can only make the struct smaller, never
       larger.  It is larger than an empty record, to which C gives a
       byte.) *)
    print(x, checks);
    endif(x);
END record_define;

(* Whether record_define declares a field of whole bytes as its bytes, and
   not with its C type.

   One reason is that the C type is not the field's size: BITS 24 FOR CHAR is
   a UCHAR, there being no C integer of three bytes.  As that the struct would
   be smaller than the record.

   The other is that C may align the type more than Modula-3 aligns the field.
   A packed field can be at any byte, and so can a record or an array that is
   made of packed fields: BITS 32 FOR [0 .. 16_FFFFFFFF] at byte 2 as a UINT32
   goes to byte 4, and moves the fields after it too.  At an offset that suits
   its type it can still give the struct an alignment that the record's size
   is not a multiple of.  C pads that struct, and the fields after one in
   another record are then misplaced. *)
PROCEDURE FieldIsBytes(field: Field_t; record_bit_size: INTEGER): BOOLEAN =
VAR type := field.type;  bits: INTEGER;
BEGIN
    IF CBitSize(type) # field.bit_size THEN RETURN TRUE END;
    IF NOT (type.isPacked() OR type.isRecord() OR type.isArray()) THEN
        RETURN FALSE;
    END;
    bits := CMaxAlign(type) * 8;
    RETURN field.bit_offset MOD bits # 0 OR record_bit_size MOD bits # 0;
END FieldIsBytes;

(* The alignment C gives a struct member of this type, or a larger one. *)
PROCEDURE CMaxAlign(type: Type_t): INTEGER =
VAR packed: Packed_t;
BEGIN
    IF type = NIL THEN RETURN 1 END;
    IF type.isPacked() THEN
        packed := type.toPacked();
        IF packed.base_type # NIL AND NOT PackedIsOtherCInteger(packed) THEN
            RETURN CMaxAlign(packed.base_type);
        END;
        RETURN CScalarMaxAlign(type.bit_size);
    END;
    TYPECASE type OF
    | Record_t (r) => RETURN r.c_max_align;
    | FixedArray_t (a) => RETURN CMaxAlign(a.element_type);
    ELSE
    END;
    RETURN CScalarMaxAlign(type.bit_size);
END CMaxAlign;

PROCEDURE CScalarMaxAlign(bit_size: INTEGER): INTEGER =
VAR align := 1;
BEGIN
    WHILE align < 16 AND align * 8 < bit_size DO align := align * 2 END;
    RETURN align;
END CScalarMaxAlign;

(* The alignment C gives a struct member of this type, or a smaller one.
   record_define leaves out the padding C inserts anyway before a member
   (and at the end of the struct) by this alignment.  A smaller one than
   C's is safe: it leaves out less, and the padding it writes keeps the
   offsets, as all padding was written before.  So scalars of 8 bytes are
   4-aligned on 32-bit targets (as the i386 System V ABI aligns them in
   structs; Visual C++ aligns them to 8), EXTENDED of 16 bytes 8-aligned,
   and packed fields and what M3C writes as bytes 1-aligned. *)
PROCEDURE CAlign(type: Type_t): INTEGER =
VAR elt: Type_t;  size: INTEGER;
BEGIN
    IF type = NIL OR type.isPacked() THEN RETURN 1 END;
    TYPECASE type OF
    | Record_t (r) => RETURN r.c_align;
    | FixedArray_t (a) =>
        (* as fixedArray_define: an array of its element's C type, or bytes *)
        elt := a.element_type;
        IF elt = NIL OR CBitSize(elt) # elt.bit_size OR elt.bit_size MOD 8 # 0
           OR a.bit_size < elt.bit_size OR elt.bit_size = 0
           OR a.bit_size MOD elt.bit_size # 0
           OR (a.bit_size + 7) DIV 8 > MaxCArrayBytes THEN
            RETURN 1;
        END;
        RETURN CAlign(elt);
    | Array_t => RETURN 1;
    ELSE
    END;
    IF type.cgtype = CGType.Struct OR type.cgtype = CGType.Void THEN RETURN 1 END;
    size := CG_Bytes[type.cgtype];
    IF type.bit_size # size * 8 THEN RETURN 1 END;
    IF size <= 4 THEN RETURN size END;
    IF Target.Word.size = 32 THEN RETURN 4 END;
    RETURN 8;
END CAlign;

PROCEDURE RoundUpBytes(n, align: INTEGER): INTEGER =
BEGIN
    RETURN (n + align - 1) DIV align * align;
END RoundUpBytes;

(* Variables are declared with these struct types and accessed at the
   offsets of their Modula-3 types.  A struct smaller than its type (a
   member whose C type is narrower than the field) makes such an access run
   past the variable.  Have the C compiler refuse it. *)
PROCEDURE SizeCheck(x: T; base_text: TEXT; bit_size: INTEGER) =
BEGIN
    IF bit_size > 0 THEN
        print(x, "typedef char " & base_text & "_size[sizeof(struct "
                 & base_text & ")>=" & IntToDec((bit_size + 7) DIV 8)
                 & "?1:-1];");
    END;
END SizeCheck;

TYPE Subrange_t = Ordinal_t OBJECT
    min: Target.Int := TInt.Zero;
    max: Target.Int := TInt.Zero;
    domain_type: Type_t := NIL;
    domain_typeid: TypeUID := 0;
OVERRIDES
    define := subrange_define;
    canBeDefined := subrange_canBeDefined;
    (* not used isSubrange := type_isType_true; *)
    (* getMinimumBitSize := subrange_getMinimumBitSize; *)
END;

(*
PROCEDURE subrange_getMinimumBitSize(subrange: Subrange_t): INTEGER FUTURE Target.Int =
VAR count := TInt.Zero;
    max_for_bits, temp := TInt.Two;
    min := subrange.min;
    max := subrange.max;
    i := 0;
BEGIN
    IF TInt.LE(min, max) THEN
        EVAL TInt.Subtract(max, min, count);
        EVAL TInt.Inc(count);
        WHILE i < 63 DO
            INC(i);
            IF TInt.LE(count, max_for_bits) THEN
                EXIT;
            END;
            EVAL TInt.Add(max_for_bits, max_for_bits, temp);
            max_for_bits := temp;
        END;
    END;
    RTIO.PutText("subrange_getMinimumBitSize: min:"
        & TInt.ToText(min)
        & " max:" & TInt.ToText(max)
        & " result:" & IntToDec(i));
    RTIO.Flush();
    RETURN i;
END subrange_getMinimumBitSize;
*)

PROCEDURE subrange_define(subrange: Subrange_t; self: T) =
VAR x := self;
    text := "";
BEGIN
    IF ResolveType(self, subrange.domain_typeid, subrange.domain_type)
            AND subrange.domain_type.bit_size = subrange.bit_size THEN
        subrange.domain_type.Define(self);
        text := subrange.domain_type.text;
    ELSE
        text := cgtypeToText[subrange.cgtype];
    END;
    print(x, "/*subrange_define*/typedef " & text & " " & subrange.text & ";\n");
    (* subrange.text := text; *)
END subrange_define;

PROCEDURE subrange_canBeDefined(type: Subrange_t; self: T): BOOLEAN =
BEGIN
    RETURN ResolveType(self, type.domain_typeid, type.domain_type) AND (type.domain_type.IsDefined() (*OR type.domain_type.CanBeDefined(self)*));
END subrange_canBeDefined;

TYPE Enum_t  = Subrange_t OBJECT
    names: REF ARRAY OF Name := NIL;
OVERRIDES
    define := enum_define;
    (* not used isEnum := type_isType_true; *)
    canBeDefined := enum_canBeDefined;
END;

PROCEDURE enum_canBeDefined(enum: Enum_t; <*UNUSED*> x: T): BOOLEAN =
BEGIN
    RETURN enum.names # NIL;
END enum_canBeDefined;

PROCEDURE enum_define(enum: Enum_t; x: T) =
VAR bit_size := enum.bit_size;
    id := enum.text;
    int_type := BitsToUInt[bit_size];
    start := "#define " & id & "_";
    cast := " ((" & int_type & ")";
    end := ") /*declare_enum_elt*/\n";
    names := enum.names;
    element_count := NUMBER(names^);
BEGIN
    SuppressLineDirective(x, element_count, "declare_enum element_count");
    (* TODO cplusplus and GNU C can do better *)
    print(x, "/*enum_define*/typedef " & int_type & " " & id & "; /*declare_enum*/\n");
    FOR i := 0 TO element_count - 1 DO
        Assert (x, NameT(names^[i]) # NIL, "NameT(names^[i]) # NIL");
        print(x, start & NameT(names^[i]) & cast & IntToDec(i) & end);
    END;
END enum_define;

TYPE Array_t = Type_t OBJECT
    index_typeid := 0;
    element_typeid := 0;
    index_type: Type_t := NIL;
    element_type: Type_t := NIL;
OVERRIDES
    isArray := type_isType_true;
    canBeForwardDeclared := type_canBeForwardDeclared_true;
    forwardDeclare := array_forwardDeclare;
END;

PROCEDURE array_forwardDeclare(type: Array_t; self: T) =
VAR id := type.base_text;
BEGIN
    (*  typedef struct foo foo is different than
        struct foo; typedef struct foo foo, in the presence of C++ namespaces?,
        so use the second form
    *)
    print(self, "/*array_forwardDeclare*/struct " & id & ";typedef struct " & id & " " & id & ";\n");
END array_forwardDeclare;

TYPE FixedArray_t = Array_t OBJECT
OVERRIDES
    define := fixedArray_define;
    canBeDefined := fixedArray_canBeDefined;
END;

(* The largest array, in bytes, that every C compiler M3C's output goes to
   will declare: Visual C++'s limit, on 64-bit targets as well. *)
CONST MaxCArrayBytes = 16_7FFFFFFF;

PROCEDURE fixedArray_define(type: FixedArray_t; x: T) =
BEGIN
    type.element_type.Define(x);

    ifndef(x, type.base_text, "//1"); (* ifdef so multiple files can be concatenated and compiled at once *)

    print(x, "/*fixedArray_define*/struct " & type.base_text & "{");
    IF (type.bit_size + 7) DIV 8 > MaxCArrayBytes THEN
        (* Larger than Visual C++ will declare (error C2148: "total size
           of array must not exceed 0x7fffffff bytes", on 64-bit targets
           too).  Such an array is only ever reached through a reference
           (UNTRACED REF ARRAY [0 .. LAST (INTEGER) DIV 8] OF CHAR), and
           M3C addresses its elements by offset, never as _elts[i], so the
           struct need only exist: it is declared with one element, and
           without the size check. *)
        print(x, "UINT8 _elts[1];};");
        endif(x);
        RETURN;
    END;
    IF CBitSize(type.element_type) # type.element_type.bit_size
       OR type.element_type.bit_size MOD 8 # 0
       OR type.bit_size < type.element_type.bit_size
       OR type.bit_size MOD type.element_type.bit_size # 0 THEN
        (* Elements of a width their C type does not have (BITS 12 FOR
           ..., BITS 24 FOR ...): so many of that C type are not the
           array's size.  The array is its bytes.  So is an array of no
           elements (ARRAY [1 .. 0] OF R): Type_Init gives a type of no
           size a word, which is none of an element larger than that, and
           a struct of an array of none has no size in C and one byte in
           C++. *)
        print(x, "UINT8 _elts[");
        print(x, IntToDec((type.bit_size + 7) DIV 8));
    ELSE
        print(x, type.element_type.text);
        print(x, " _elts[");
        print(x, IntToDec(type.bit_size DIV type.element_type.bit_size));
    END;
    print(x, "];};");
    SizeCheck(x, type.base_text, type.bit_size);
    endif(x);
END fixedArray_define;

PROCEDURE fixedArray_canBeDefined(type: Array_t; self: T): BOOLEAN =
VAR result := ResolveType(self, type.element_typeid, type.element_type) AND (type.element_type.IsDefined() (*OR type.element_type.CanBeDefined(self)*));
BEGIN
    IF type.self # NIL AND debug_types THEN
      comment (type.self, "fixedArray_canBeDefined " & Type_Fmt (type) & " " & Fmt.Int(ORD(result)));
    END;
    RETURN result;
END fixedArray_canBeDefined;

TYPE OpenArray_t = Array_t OBJECT
OVERRIDES
    define := openArray_define;
    canBeDefined := openArray_canBeDefined;
END;

PROCEDURE openArray_canBeDefined(type: Array_t; self: T): BOOLEAN =
BEGIN
  IF NOT ResolveType(self, type.element_typeid, type.element_type) THEN
    RETURN FALSE;
  END;
  IF NOT Type_IsForwardDeclared(type.element_type) THEN
    RETURN FALSE;
  END;
  RETURN TRUE;
END openArray_canBeDefined;

PROCEDURE openArray_define(type: OpenArray_t; x: T) =
VAR text := "";
    element_type := type.element_type;
    element_type_text: TEXT := NIL;
    Integer_size := Target.Integer.size;
    dimensions := (type.bit_size - Integer_size) DIV Integer_size;
BEGIN
    Assert (x, dimensions >= 1, "dimensions >= 1");
    IF element_type # NIL THEN
        element_type_text := element_type.text;
    END;
    IF element_type_text = NIL THEN
        element_type_text := "char/*TODO*/";
    END;

    ifndef(x, type.base_text, "//2"); (* ifdef so multiple files can be concatenated and compiled at once *)

    text := "/*openArray_define*/struct " & type.base_text & "{\n" & element_type_text;
    FOR i := 1 TO dimensions DO
        text := text & "*";
    END;
    text := text & "_elts;\nCARDINAL _size";
    IF dimensions > 1 THEN
        text := text & "s[" & IntToDec(dimensions) & "]";
    END;
    print(x, text & ";\n};");
    endif(x);
END openArray_define;

(* TODO libm3 is missing a proper simple generic growable array; this is not quite it *)
PROCEDURE GetTypename (s: T; index: CARDINAL): Typename_t =
VAR typenames := s.typenames;
BEGIN
  IF typenames # NIL AND index < NUMBER (typenames^) THEN (* likely *)
    RETURN typenames [index];
  END;
  RETURN NIL;
END GetTypename;

PROCEDURE PutTypename (s: T; index: CARDINAL; typename: Typename_t) =
VAR n := 0;
    typenames := s.typenames;
BEGIN
  IF typenames # NIL THEN (* likely *)
    n := NUMBER (typenames^);
  END;
  IF index >= n THEN (* unlikely *)
    typenames := NEW (REF ARRAY OF Typename_t, MAX (index + 1, n + n));
    IF s.typenames # NIL THEN
      SUBARRAY (typenames^, 0, n) := s.typenames^;
    END;
    s.typenames := typenames;
  END;
  typenames [index] := typename;
END PutTypename;

TYPE ProcType_t = Type_CanBeDefinedTrue_t OBJECT
  index := 0;
  types: REF ARRAY OF Type_t := NIL;
  typenames: REF ARRAY OF Name := NIL;
  typeids: REF ARRAY OF TypeUID := NIL;
  callingConvention: CallingConvention;
OVERRIDES
  canBeDefined := ProcType_canBeDefined;
  define := ProcType_define;
END;

PROCEDURE ProcType_selfRef(type: ProcType_t; self: T; i: INTEGER): BOOLEAN =
(* Whether parameter or result i is the procedure type itself, directly or
   by name, as in TYPE T = PROCEDURE (t: T) (p201).  The C typedef emitted
   for a procedure type names none of its parameters, so such a reference
   need not, and cannot, be defined first. *)
VAR typename: Typename_t;
BEGIN
  IF type.types [i] = type THEN RETURN TRUE END;
  IF type.typeids # NIL AND type.typeids [i] = type.typeid THEN RETURN TRUE END;
  IF type.typenames [i] # M3ID.NoID THEN
    typename := GetTypename (self, type.typenames [i]);
    IF typename # NIL AND typename.refers_to_typeid = type.typeid THEN
      RETURN TRUE;
    END;
  END;
  RETURN FALSE;
END ProcType_selfRef;

PROCEDURE ProcType_canBeDefined(type: ProcType_t; self: T): BOOLEAN =
VAR typename: Typename_t;
BEGIN
  IF type.index # NUMBER(type.types^) THEN
    RETURN FALSE;
  END;

  FOR i := 0 TO NUMBER(type.types^) - 1 DO
    IF ProcType_selfRef (type, self, i) THEN
      (* skip: see ProcType_selfRef *)
    ELSE
      IF type.typenames [i] # M3ID.NoID THEN
        typename := GetTypename (self, type.typenames [i]);
        IF typename = NIL THEN
          IF debug_types THEN
            self.comment(Type_Fmt (type) & " 1deferred due to " & NameT (type.typenames [i]));
          END;
          RETURN FALSE;
        ELSE
          IF debug_types THEN
            self.comment(Type_Fmt (type) & " 2ok with " & NameT (typename.name));
          END;
        END;
        IF NOT typename.IsForwardDeclared() AND
           NOT typename.CanBeDefined(self) AND
           NOT typename.IsDefined() THEN
          IF debug_types THEN
            self.comment(Type_Fmt (type) & " 3deferred due to " & NameT (typename.name));
          END;
          RETURN FALSE;
        ELSE
          IF debug_types THEN
            self.comment(Type_Fmt (type) & " 4ok with " & NameT (typename.name));
          END;
        END;
      END;

      (* i = 0 for return type, which can be void *)
      IF i # 0 AND type.types [i] = NIL AND (type.typeids [i] = -1 OR type.typeids [i] = 0) THEN
        IF debug_types THEN
          self.comment(Type_Fmt (type) & " 10deferred due to " & TypeIDToText (type.typeids [i]));
        END;
        RETURN FALSE;
      END;

      IF type.types [i] = NIL AND type.typeids [i] # -1 AND type.typeids [i] # 0 THEN
        type.types [i] := TypeidToType_Get (self, type.typeids [i]);
      END;

      (* i = 0 for return type, which can be void *)
      IF i # 0 AND type.types [i] = NIL THEN
        IF debug_types THEN
          self.comment(Type_Fmt (type) & " 5deferred due to " & Type_Fmt (type.types [i]) & " " & TypeIDToText (type.typeids [i]));
        END;
        RETURN FALSE;
      END;

      IF type.types [i] # NIL AND NOT type.types [i].IsDefined() THEN
        IF debug_types THEN
          self.comment(Type_Fmt (type) & " 7deferred due to " & Type_Fmt (type.types [i]));
        END;
        RETURN FALSE;
      END;
    END;
  END;

  IF debug_types THEN
    self.comment("ProcType_canBeDefined result true " & Type_Fmt (type));
  END;

  type.typeids := NIL; (* no longer needed *)
  RETURN TRUE;

END ProcType_canBeDefined;

PROCEDURE ProcType_define (procType: ProcType_t; self: T) =
VAR return := procType.types [0];
    id := procType.typenames [0];
    text := "void";
BEGIN

  (* Define all dependent typenames and types. *)

  FOR i := 0 TO NUMBER(procType.types^) - 1 DO
    IF ProcType_selfRef (procType, self, i) THEN
      (* skip: see ProcType_selfRef *)
    ELSE
      IF procType.types [i] # NIL THEN
        procType.types [i].Define (self);
      END;
      IF procType.typenames [i] # M3ID.NoID THEN
        GetTypename (self, procType.typenames [i]).Define (self);
      END;
    END;
  END;

  print (self, "\n#if 0 /* avoid type hash collions */\ntypedef ");

  IF id # M3ID.NoID THEN
    text := NameT (id);
  ELSIF return # NIL THEN
    text := return.text;
  END;
  print (self, text);
  (* Ifdef guard might be needed here, but it is also advantageous
   * to omit. If there are duplicates, the C compiler verifies
   * they are equivalent, else errors.
   *)
  print (self, "(");
  print (self, CallingConventionToText (procType.callingConvention));
  print (self, "*");
  print (self, procType.text);
  print (self, ")(");
  IF NUMBER (procType.types^) = 1 THEN
    print (self, "void"); (* empty parameter list, for C and C++ *)
  ELSE
    FOR i := 1 TO NUMBER (procType.types^) - 1 DO
      id := procType.typenames [i];
      IF id # M3ID.NoID THEN
        text := NameT (id);
      ELSIF procType.types [i] # NIL THEN
        text := procType.types [i].text;
      ELSE (* a reference to itself: see ProcType_selfRef *)
        text := procType.text;
      END;
      print (self, text);
      IF i # NUMBER (procType.types^) - 1 THEN
        print (self, ",");
      END;
    END;
  END;
  print (self, ");");

(* print (self, "\n#else\ntypedef ADDRESS " & procType.text & ";\n#endif\n");
 * void ( * )(void) seems pretty common for function pointers so see how
 * far that gets us. This is a bit of a hack.
 *)
  print (self, "\n#else\ntypedef void (__cdecl*" & procType.text & ")(void);\n#endif\n");

END ProcType_define;

PROCEDURE TypeidToType_Get(self: T; typeid: TypeUID): Type_t =
VAR type: REFANY := NIL;
BEGIN
    IF typeid # -1 AND typeid # 0 THEN
        EVAL self.typeidToType.get(typeid, type);
    END;
    IF type = NIL THEN
        RETURN NIL;
    END;
    RETURN NARROW(type, Type_t);
END TypeidToType_Get;

PROCEDURE Text_Fmt (text: TEXT): TEXT=
BEGIN
  IF text = NIL THEN
    text := "NIL";
  END;
  RETURN text;
END Text_Fmt;

PROCEDURE Type_fmtFields (type: Type_t): TEXT =
BEGIN
  RETURN "typeid:" & TypeIDToText (type.typeid)
         & " text:" & Text_Fmt (type.text)
         & " hash_text:" & Text_Fmt (type.hash_text)
         & " base_text:" & Text_Fmt (type.base_text)
         & " state:" & Fmt.Int (ORD (type.state))
END Type_fmtFields;

PROCEDURE PointerOrTypename_fmtFields (type: PointerOrTypename_t): TEXT =
BEGIN
  RETURN Type_fmtFields (type)
         & " refers_to_type:"
         (* wait for m3core upate
         & RTIO.FmtRef (type.refers_to_type)
         *)
         & " refers_to_typeid:" & TypeIDToText (type.refers_to_typeid);
END PointerOrTypename_fmtFields;

PROCEDURE Type_fmtUncached (type: Type_t): TEXT =
BEGIN
  <* ASSERT type.class # NIL *>
  RETURN type.class & "{"
  (* wait for m3core upate
  & RTIO.FmtRef (type)
  *)
  & " " & type.fmtFields () & "}";
END Type_fmtUncached;

PROCEDURE Type_Fmt (type: Type_t): TEXT =
VAR fmt := "NIL";
BEGIN
  IF type # NIL THEN
    fmt := type.fmtValue;
    IF fmt = NIL THEN
      fmt := Type_fmtUncached (type);
    END;
    type.fmtValue := fmt;
  END;
  RETURN fmt;
END Type_Fmt;

PROCEDURE Type_Init (self: T; type: Type_t; type_text_tail := "") =
VAR cgtype := type.cgtype;
BEGIN

    <* ASSERT self # NIL *>
    <* ASSERT type # NIL *>
    <* ASSERT type.self # NIL *>
    <* ASSERT type.self = self *>
    <* ASSERT type.class # NIL *>

    IF type.typeid # -1 AND type.typeid # 0 THEN
        IF TypeidToType_Get(self, type.typeid) # NIL THEN
          Err (self, "Type_Init skipping duplicate " & Type_Fmt (type));
          RETURN;
        END;
        EVAL self.typeidToType.put(type.typeid, type);
    END;

    (* TODO require bit_size be set *)
    IF type.bit_size = 0 THEN
        type.bit_size := CG_Size[cgtype];
    END;

    IF type.text = NIL THEN
        IF type.typeid = -1 OR type.typeid = 0 THEN
            IF cgtype = CGType.Struct THEN
                type.text := " /* Type_Init Struct */ " & Struct(type.bit_size DIV 8);
            ELSE
                type.text := cgtypeToText[cgtype];
            END;
        ELSE
            IF type.hash_text = NIL THEN
              type.hash_text := TypeIDToText (type.typeid) & type_text_tail;
            END;
            type.text := type.hash_text;
            IF debug_types THEN
              self.comment ("Type_Init " & Type_Fmt (type));
            END;
        END;
    END;
    type.base_text := type.text;

    IF debug_types THEN
      self.comment ("Type_Init1 " & Type_Fmt (type));
    END;

    (* Forward declare right away if type allows. *)
    Type_ForwardDeclare(type, self);

    IF debug_types THEN
      self.comment ("Type_Init2 " & Type_Fmt (type));
    END;

    (* Define right away if can. *)
    IF Type_CanBeDefined(type, self) THEN
        IF debug_types THEN
          self.comment ("Type_Init3 " & Type_Fmt (type));
        END;
        type.Define(self);
        IF debug_types THEN
          self.comment ("Type_Init4 " & Type_Fmt (type));
        END;
    ELSE
        IF debug_types THEN
          self.comment ("Type_Init5 " & Type_Fmt (type));
        END;
        self.pendingTypes.addhi(type);
    END;
END Type_Init;

PROCEDURE SignExtend(a, b: INTEGER): INTEGER =
BEGIN
    b := Word.LeftShift(-1, b - 1);
    IF Word.And(a, b) # 0 THEN
        a := Word.Or(a, b);
    END;
    RETURN a;
END SignExtend;

PROCEDURE SignExtend32(a: INTEGER): INT32 =
BEGIN
    RETURN SignExtend(a, 32);
END SignExtend32;

CONST IntegerToTypeid = SignExtend32;

(* see RTBuiltin.mx
   see RT0.i3
   see output of m3front -vsdebug
   typeids are 32bit.
   16_FFFFFFFF on a 64bit system is a large 64bit value
   that does not fit in 32bits. It gets a range error at runtime.
   Two unsatisfactory solutions:
     - CONST foo = -1 (* 16_FFFFFFFF *);
     - VAR foo := IntegerToTypeid(16_FFFFFFFF);
*)
CONST UID_INTEGER = 16_195C2A74; (* INTEGER *)
CONST UID_LONGINT = 16_05562176; (* LONGINT *)
VAR UID_WORD := IntegerToTypeid(16_97E237E2); (* CARDINAL *)
CONST UID_REEL = 16_48E16572; (* REAL *)
VAR UID_LREEL := IntegerToTypeid(16_94FE32F6); (* LONGREAL *)
VAR UID_XREEL := IntegerToTypeid(16_9EE024E3); (* EXTENDED *)
CONST UID_BOOLEAN = 16_1E59237D; (* BOOLEAN [0..1] *)
CONST UID_CHAR = 16_56E16863; (* CHAR [0..255] *)
VAR UID_WIDECHAR := IntegerToTypeid(16_88F439FC);
CONST UID_MUTEX = 16_1541F475; (* MUTEX *)
CONST UID_TEXT = 16_50F86574; (* TEXT *)
VAR UID_UNTRACED_ROOT := IntegerToTypeid(16_898EA789); (* UNTRACED ROOT *)
VAR UID_ROOT := IntegerToTypeid(16_9D8FB489); (* ROOT *)
CONST UID_REFANY = 16_1C1C45E6; (* REFANY *)
CONST UID_ADDR = 16_08402063; (* ADDRESS *)
CONST UID_NULL = 16_48EC756E; (* NULL *) (* Occurs in elego/graphicutils/src/RsrcFilter.m3 *)

TYPE ExprType = {
    Invalid,
    Variable,
    LoadIndirect,
    LoadAddress,
    ConstantInt,
    ConstantFloat,
    ConstantNil,
    AddressOf,
    Cast,
    Deref,
    Compare,
    Add,
    Subtract,
    Multiply,
    FloatDivide,
    IntDiv,
    IntMod,
    Negate,
    Abs,
    Max,
    Min,
    FloatToInt,
    ToFloat,
    SetUnion,
    SetDifference,
    SetIntersection,
    SetSymDifference,
    SetMember,
    SetCompare,
    SetRange,
    SetSingletone,
    Not,
    And,
    Or,
    Xor,
    ShiftLeft,
    ShiftRight,
    Shift,
    Rotate,
    RotateLeft,
    RotateRight,
    Widen,
    Chop,
    Extract,
    Insert,
    SignExtend,
    AddOffset,
    IndexAddress,
    FieldRef,
    AsText
};

TYPE Expr_t = OBJECT
    self: T := NIL;
    expr_type := ExprType.Invalid;
    current_proc: Proc_t := NIL;
    points_to_cgtype: CGType := CGType.Void;
    refers_to_typeid: TypeUID := 0;
    (* TODO refers_to_type: Type_t := NIL; *)
    (* int_value := TInt.Zero *) (* TODO replace minMax with this *)
    float_value: Target.Float;
    text_value: TEXT := NIL;
    (* The right generalization here is a set of values the expression
    could possibly have, represented by range lists, not just one range. *)
    minmax_valid := minMaxFalse;
    minmax := int64MinMax;
    cgtype: CGType := CGType.Void;
    typeid: TypeUID := 0;
    type: Type_t := NIL;
    c_text: TEXT := NIL;
    c_unop_text: TEXT := NIL;  (* e.g. ~, -, ! *)
    c_binop_text: TEXT := NIL; (* e.g. +, -, *, / *)
    left: Expr_t := NIL;
    right: Expr_t := NIL;
    type_text: TEXT := NIL;
    METHODS
        CText(): TEXT := Expr_CText;
        Add(right: Expr_t): Expr_t (*:= expr_add*);
        Sub(right: Expr_t): Expr_t (*:= expr_sub*);
        Mult(right: Expr_t): Expr_t (*:= expr_mult*);
END;

<*UNUSED*>TYPE Expr_Constant_t = Expr_t OBJECT END;
<*UNUSED*>TYPE Expr_AddressOf_t = Expr_t OBJECT END;
<*UNUSED*>TYPE Expr_Ordinal_t = Expr_t OBJECT END;
<*UNUSED*>TYPE Expr_Deref_t = Expr_t OBJECT END;

TYPE Expr_Variable_t = Expr_t OBJECT
    var: Var_t := NIL;
    OVERRIDES
        CText := Expr_Variable_CText;
END;
PROCEDURE Expr_Variable_CText(self: Expr_Variable_t): TEXT =
VAR var := self.var;
BEGIN
    RETURN follow_static_link(self.current_proc, var) & NameT(var.name);
END Expr_Variable_CText;

TYPE Expr_Unary_t  = Expr_t OBJECT (* x: ARRAY [0..0] OF Expr_t; *) END;
TYPE Expr_Binary_t = Expr_t OBJECT (* x: ARRAY [0..1] OF Expr_t; *) END;

TYPE Expr_ConstantInt_t = Expr_t OBJECT OVERRIDES CText := Expr_ConstantInt_CText; END;
PROCEDURE Expr_ConstantInt_CText(self: Expr_ConstantInt_t): TEXT =
BEGIN
    (* ASSERT self.minmax[Min] = self.minmax[Max] *)
    RETURN self.self.TIntLiteral(self.cgtype, self.minmax[Min]);
END Expr_ConstantInt_CText;

TYPE Expr_Cast_t = Expr_Unary_t OBJECT
    force := FALSE;
    OVERRIDES
        CText := Expr_Cast_CText;
END;

<*UNUSED*>PROCEDURE new_Expr_Cast_CText(self: Expr_Cast_t): TEXT =
VAR type_text := self.type_text; (* TODO self.type.text *)
    cgtype := self.cgtype;
    force := self.force;
    left := self.left;
    left_text := left.CText();
    left_type_text := left.type_text; (* TODO left.type.text *)
    remove := 0;
    lparen := "";
    rparen := "";
BEGIN
    Assert (self.self, cgtype # CGType.Void, "cgtype # CGType.Void");
    IF NOT force THEN
        (* We might need "force_cast":
        INT16 a, b, c = a + b;
        => a + b is "int" and needs cast to INT16
        *)
        IF type_text # NIL
                AND left_type_text # NIL
                AND (left_type_text = type_text
                    OR Text.Equal(left_type_text, type_text)) THEN
            remove := 1; (* I've never seen this. *)
        ELSE
            type_text := cgtypeToText[cgtype];
            lparen := "(";
            rparen := ")";
            IF left.cgtype = cgtype AND cgtype # CGType.Addr THEN
                remove := 2; (* This happens fairly often. *)
            END;
        END;
    END;
    IF remove > 0 THEN
        RETURN " " & left_text;
    ELSE
        RETURN "(" & lparen & type_text & rparen & "(" & left_text & "))";
    END;
END new_Expr_Cast_CText;

PROCEDURE Expr_Cast_CText(self: Expr_Cast_t): TEXT =
VAR type_text := self.type_text;
    cgtype := self.cgtype;
    force := self.force;
    left := self.left;
    left_text := left.CText();
    remove := 0;
BEGIN
    Assert (self.self, cgtype # CGType.Void, "cgtype # CGType.Void");
    IF NOT force THEN
        (* We might need "force_cast":
        INT16 a, b, c = a + b;
        => a + b is "int" and needs cast to INT16
        *)
        IF type_text # NIL THEN
            IF left.type_text # NIL AND (left.type_text = type_text OR Text.Equal(left.type_text, type_text)) THEN
                remove := 1; (* I've never seen this. *)
            END;
        ELSE
            type_text := cgtypeToText[cgtype];
            IF left.cgtype = cgtype AND cgtype # CGType.Addr THEN
                remove := 2; (* This happens fairly often. *)
            END;
        END;
    END;
    IF remove > 0 THEN
        RETURN " " & left_text;
    ELSE
        RETURN "((" & type_text & ")(" & left_text & "))";
    END;
END Expr_Cast_CText;

TYPE Expr_Add_t = Expr_Binary_t OBJECT OVERRIDES CText := Expr_Add_CText; END;
PROCEDURE Expr_Add_CText(self: Expr_Add_t): TEXT = BEGIN RETURN self.left.CText() & "+" & self.right.CText(); END Expr_Add_CText;

TYPE Expr_Subtract_t = Expr_Binary_t OBJECT OVERRIDES CText := Expr_Subtract_CText; END;
PROCEDURE Expr_Subtract_CText(self: Expr_Subtract_t): TEXT = BEGIN RETURN self.left.CText() & "-" & self.right.CText(); END Expr_Subtract_CText;

TYPE Expr_Negate_t = Expr_Unary_t OBJECT OVERRIDES CText := Expr_Negate_CText; END;
PROCEDURE Expr_Negate_CText(self: Expr_Negate_t): TEXT = BEGIN RETURN "-" & self.left.CText(); END Expr_Negate_CText;

(* TODO reduce uses of CTextToExpr, it is bridge to older ways *)
PROCEDURE CTextToExpr(c_text: TEXT): Expr_t =
BEGIN
    RETURN NEW(Expr_t, c_text := c_text);
END CTextToExpr;

PROCEDURE TextOrNil(a: TEXT): TEXT =
BEGIN
    IF a = NIL THEN RETURN "NIL" END;
    RETURN a;
END TextOrNil;

PROCEDURE TextOrNIL(text: TEXT): TEXT =
BEGIN
    IF text = NIL THEN RETURN "<NIL>" END;
    RETURN text;
END TextOrNIL;

PROCEDURE Expr_Assert(self: Expr_t) =
VAR type_text := self.type_text;
    cgtype := self.cgtype;
    ok := FALSE;
BEGIN
    IF FALSE THEN
        IF NOT ((cgtype = CGType.Void) # (type_text = NIL)) THEN
            RTIO.PutText("cgtype:" & cgtypeToText[cgtype] & " type_text:" & TextOrNil(type_text) & "\n");
            RTIO.Flush();
            <* ASSERT (cgtype = CGType.Void) # (type_text = NIL) *>
        END;
    END;
    IF self.expr_type = ExprType.Variable THEN
        ok := TRUE;
    END;
    IF self.expr_type = ExprType.Cast THEN
        ok := TRUE;
    END;
    IF self.c_text # NIL THEN
        ok := TRUE;
    END;
    IF self.c_unop_text # NIL THEN
        <* ASSERT self.left # NIL *>
        <* ASSERT self.right = NIL *>
        <* ASSERT self.c_binop_text = NIL *>
        ok := TRUE;
    END;
    IF self.c_binop_text # NIL THEN
        <* ASSERT self.left # NIL *>
        <* ASSERT self.right # NIL *>
        <* ASSERT self.c_unop_text = NIL *>
        ok := TRUE;
    END;
    (* ASSERT ok *)
END Expr_Assert;

PROCEDURE Expr_CText(self: Expr_t): TEXT =
VAR left := self.left;
    right := self.right;
    c_text := self.c_text;
    c_unop_text := self.c_unop_text;
    c_binop_text := self.c_binop_text;
BEGIN
    Expr_Assert(self);
    IF c_text # NIL THEN
        RETURN c_text;
    END;
    (* Parenthesized, operand and all: the operand may itself be an
       operation written without parentheses, such as a shift, and a
       cast or another operator would then bind to its first operand
       only.  LOOPHOLE of Long.RightShift (a, 60) to INTEGER was
       "(INT64)((UINT64)(a))>>60", an arithmetic shift (#1521). *)
    IF c_unop_text # NIL THEN
        RETURN "(" & c_unop_text & "(" & left.CText() & "))";
    END;
    IF c_binop_text # NIL THEN
        RETURN "(" & left.CText() & c_binop_text & right.CText() & ")";
    END;
    RETURN NIL;
END Expr_CText;

(*
PROCEDURE Expr_FromInt(i: INTEGER): Expr_t;
PROCEDURE Expr_FromTFloat(f: Target.Float): Expr_t;
PROCEDURE Expr_FromText(self: TEXT): Expr_t;

PROCEDURE Expr_add(<*UNUSED*>left, right: Expr_t): Expr_t = BEGIN RETURN NIL; END expr_add;
PROCEDURE Expr_sub(<*UNUSED*>left, right: Expr_t): Expr_t = BEGIN RETURN NIL; END expr_sub;
PROCEDURE Expr_mult(<*UNUSED*>left, right: Expr_t): Expr_t = BEGIN RETURN NIL; END expr_mult;
*)

TYPE Var_t = M3CG.Var OBJECT
    self: T := NIL;
    used := FALSE;
    name: Name := 0;
    name_in_frame: Name := 0; (* if up_level, e.g. ".block1.foo" *)
    cgtype: CGType;
    type: Type_t := NIL;
    typeid: TypeUID := -1;
    points_to_cgtype: CGType; (* future *)
    type_text: TEXT := NIL; (* TODO replace with type:Type_t.text *)
    const := FALSE;
    imported := FALSE;
    exported := FALSE;
    global := FALSE;
    byte_size := -1; (* esp. for structs *)
    alignment := 0; (* in bytes, from declare_local; 0 if not given *)
    up_level := FALSE; (* local accessed from nested function *)
    is_static_link := FALSE; (* micro optimization -- uplevel but accessed directly *)
    next_in_block: Var_t := NIL;
    proc: Proc_t := NIL;
    block: Block_t := NIL;
    initAll := FALSE;
    store   := FALSE; (* has a store been seen, i.e. before a load? *)
    loadBeforeStore := FALSE;
    once_from: OnceItem_t := NIL; (* what is stored in it; see MarkOnce *)
    once_uses := 0;               (* loads of it *)
    once_seen := -1;

    METHODS
        Declare(): TEXT := Var_Declare;
        InFrameDeclare(): TEXT := Var_InFrameDeclare;
        Name(): TEXT := Var_Name;
        InFrameName(): TEXT := Var_Name;
        Type(): TEXT := Var_Type;
        InFrameType(): TEXT := Var_Type;
        Init(): Var_t := Var_Init;
END;

TYPE Param_t = Var_t OBJECT
    OVERRIDES
        Name := Param_Name;
        Type := Param_Type;
        Declare := Param_Declare;
END;

(* TYPE LocalVar = Var_t;  FUTURE *)
(* TYPE GlobalVar = Var_t;  FUTURE *)

PROCEDURE Var_Init(var: Var_t): Var_t =
BEGIN
    var.is_static_link := (var.name = var.self.static_link_id);
    var.name := Var_FixName(var.self, var.name, var.exported OR var.imported);
    RETURN var;
END Var_Init;

PROCEDURE VarNameT(v: M3CG.Var): TEXT =
BEGIN
    TYPECASE v OF
        NULL => RETURN "NIL"
        | Var_t(var) => RETURN Var_Name(var);
        ELSE RETURN "VarNotType"
    END;
END VarNameT;

TYPE Block_t = OBJECT
    sibling: Block_t := NIL;
    parent: Block_t := NIL;
    child: Block_t := NIL;
    proc: Proc_t := NIL;
    vars: Var_t := NIL;
    top_in_proc: Block_t := NIL;
    name: TEXT := NIL; (* for frame *)
END;

TYPE Proc_t = M3CG.Proc OBJECT
    name: Name := 0;
    pending_output := FALSE;
    output := FALSE;
    op_start := 0; (* M3CG_MultiPass.Replay range *)
    op_end := 0;   (* M3CG_MultiPass.Replay range *)
    parameter_count := 0; (* FUTURE: remove this (same as NUMBER(params^)) *)
    parameter_count_without_static_link := 0; (* FUTURE: remove this (same as NUMBER(params^) - ORD(add_static_link)) *)
    return_type: CGType;
    return_type_text: TEXT := NIL;
    level := 0;
    callingConvention: CallingConvention;
    exported := FALSE;
    imported := FALSE;
    external := FALSE;  (* <*EXTERNAL*>: C's conventions for records (#1539, #1218) *)
    c_result := -1;     (* external: the hidden "_return" parameter's index, if its
                           record result is returned as C returns it *)
    parent: Proc_t := NIL;
    params: REF ARRAY OF Var_t(*Param_t*);
    locals: RefSeq.T := NIL; (* Var_t *)
    uplevels := FALSE;
    is_RTHooks_Raise := FALSE;
    is_setjmp := FALSE;
    omit_prototype := FALSE;
    is_RTException_Raise := FALSE;
    no_return := FALSE;
    exit_proc_skipped := 0;
    add_static_link := FALSE;
    declared_frame_type := FALSE;
    forward_declared_frame_type := FALSE;
    self: T := NIL;
    blocks: RefSeq.T := NIL; (* Block_t *)
    block_stack: RefSeq.T := NIL; (* Block_t *)
    current_block: Block_t := NIL;
    needs_return := FALSE; (* Is this a non-void function without a return yet? *)
    has_try := FALSE; (* ex_stack: contains try/landing_pad, so declares _m3_caught *)
    calls_setjmp := FALSE; (* ex_frame: calls setjmp, so its automatics are volatile *)

    METHODS
        Locals_Size(): INTEGER := Proc_Locals_Size;
        Locals(i: INTEGER): Var_t := Proc_Locals;
        FrameName(): TEXT := Proc_FrameName;
        FrameType(): TEXT := Proc_FrameType;
        ForwardDeclareFrameType() := Proc_ForwardDeclareFrameType;
        Init(self: T): Proc_t := Proc_Init;
END;

PROCEDURE Proc_ForwardDeclareFrameType(proc: Proc_t) =
VAR self := proc.self;
    id := proc.FrameType();
BEGIN
    IF proc.forward_declared_frame_type THEN
        RETURN;
    END;
    print(self, "/*Proc_ForwardDeclareFrameType*/struct " & id & ";typedef struct " & id & " " & id & ";\n");
    proc.forward_declared_frame_type := TRUE;
END Proc_ForwardDeclareFrameType;

(*---------------------------------------------------------------------------*)

PROCEDURE Proc_Init(proc: Proc_t; self: T): Proc_t =
VAR name := proc.name;
    parameter_count := proc.parameter_count;
    is_common := proc.parent = NIL
                 AND (proc.exported = TRUE OR proc.imported = TRUE)
                 AND proc.level = 0;
    is_common_void := is_common AND proc.return_type = CGType.Void;
    is_common_not_void := is_common AND NOT is_common_void;
    is_RTHooks_ReportFault := is_common_void
                              AND name = self.RTHooks_ReportFault_id
                              AND parameter_count = 2;
    is_RTHooks_AssertFailed := is_common_void
                               AND name = self.RTHooks_AssertFailed_id
                               AND parameter_count = 3;
    is_setjmp := is_common_not_void AND parameter_count = 1 AND name = self.setjmp_id;
    is_alloca := is_common_not_void AND parameter_count = 1 AND name = self.alloca_id;
    is_ResumeRaise := FALSE;
BEGIN
    (* Omit a few prototypes that the frontend might have slightly wrong,
       e.g. alloca(unsigned int vs. unsigned long vs. unsigned long long)
            vs. compiler intrinsic
       e.g. setjmp(void* ) vs. setjmp(array of something) vs. compiler intrinsic
       setjmp must be referenced "inline", cannot be delegated to a C helper (except for a macro).
    *)
    proc.is_setjmp := is_setjmp;
    proc.omit_prototype := is_setjmp OR is_alloca;
                           (* TODO
                           - add CGType.Jmpbuf
                           - #include <setjmp.h> if there are any
                             instances of CGType.Jmpbuf
                           - render CGType.Jmpbuf as "jmp_buf" *)
    proc.is_RTHooks_Raise := is_common_void
                             AND name = self.RTHooks_Raise_id
                             AND parameter_count = 4;
    proc.is_RTException_Raise := is_common_void
                                 AND name = self.RTException_Raise_id
                                 AND parameter_count = 1;
    IF is_RTHooks_ReportFault THEN
        self.RTHooks_ReportFault_imported_or_declared := TRUE;
    END;
    (* ResumeRaise re-raises an exception from a FINALLY clause, or from
       the handlers of a TRY EXCEPT none of which matched it, and does not
       return, as Raise does not.  Without that the C compiler sees a path
       from every such TRY to the end of its function ("control reaches
       end of non-void function" where the function returns from inside
       the TRY). *)
    is_ResumeRaise := is_common_void AND parameter_count = 1
                      AND (name = self.RTHooks_ResumeRaise_id
                           OR name = self.RTException_ResumeRaise_id);
    proc.no_return := is_RTHooks_AssertFailed OR is_RTHooks_ReportFault OR proc.is_RTException_Raise OR proc.is_RTHooks_Raise OR is_ResumeRaise;
    IF proc.no_return THEN
        no_return(self);
    END;
    proc.self := self;
    proc.name := Proc_FixName(proc.self, name);
    name := proc.name;
    proc.parameter_count_without_static_link := parameter_count;
    proc.add_static_link := proc.level > 0;
    INC(proc.parameter_count, ORD(proc.add_static_link));
    proc.locals := NEW(RefSeq.T).init();
    proc.blocks := NEW(RefSeq.T).init();
    proc.block_stack := NEW(RefSeq.T).init();
    proc.params := NEW(REF ARRAY OF Var_t, proc.parameter_count);
    proc.ForwardDeclareFrameType(); (* TODO do not always do this *)

    IF is_setjmp THEN
      include_setjmp_h(self);
    END;

    RETURN proc;
END Proc_Init;

(*PROCEDURE Proc_FrameName(p: Proc_t): TEXT = BEGIN RETURN NameT(p.name) & "_Frame"; END Proc_FrameName;*)
PROCEDURE Proc_FrameName(<*UNUSED*>p: Proc_t): TEXT = BEGIN RETURN "_frame"; END Proc_FrameName;
PROCEDURE Proc_FrameType(p: Proc_t): TEXT = BEGIN RETURN NameT(p.name) & "_Frame_t"; END Proc_FrameType;
PROCEDURE Proc_Locals_Size(p: Proc_t): INTEGER = BEGIN RETURN p.locals.size(); END Proc_Locals_Size;
PROCEDURE Proc_Locals(p: Proc_t; i: INTEGER): Var_t = BEGIN RETURN NARROW(p.locals.get(i), Var_t); END Proc_Locals;

(*---------------------------------------------------------------------------*)

CONST Prefix = ARRAY OF TEXT {
(* It is unfortunate to #include anything -- slows down compilation;
   try to minimize/eliminate it. *)
"#ifdef __SUNPRO_C",
(*"#pragma error_messages(off, E_INIT_DOES_NOT_FIT)",*)
"#pragma error_messages(off, E_STATEMENT_NOT_REACHED)",
"#endif",

(* M3_ALIGNED(n) declares a variable or field n-byte aligned (Var_Align). *)
"#if defined(_MSC_VER)",
"#define M3_ALIGNED(n) __declspec(align(n))",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define M3_ALIGNED(n) __attribute__((aligned(n)))",
"#elif defined(__cplusplus) && __cplusplus >= 201103L",
"#define M3_ALIGNED(n) alignas(n)",
"#else",
"#define M3_ALIGNED(n) /* alignment not expressible */",
"#endif",

(* M3_OFFSETOF(t, f): offsetof, for record_define's layout checks, without
   <stddef.h> where the compiler has it built in. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define M3_OFFSETOF(t, f) __builtin_offsetof(t, f)",
"#else",
"#include <stddef.h>",
"#define M3_OFFSETOF(t, f) offsetof(t, f)",
"#endif",

(* Modula-3 rounds the result of each floating-point operation to its type:
   the C compiler must not contract a*b+c into a fused multiply-add, which
   clang does by default where the target has one, as on ARM64 (p126). *)
"#if defined(__clang__)",
"#pragma clang fp contract(off)",
"#elif defined(__GNUC__)",
"#pragma GCC optimize (\"fp-contract=off\")",
"#elif defined(_MSC_VER)",
"#pragma fp_contract (off)",
"#endif",

"#define m3_eq(T, x, y) (((T)(x)) == ((T)(y)))",
"#define m3_ne(T, x, y) (((T)(x)) != ((T)(y)))",
"#define m3_gt(T, x, y) (((T)(x)) > ((T)(y)))",
"#define m3_ge(T, x, y) (((T)(x)) >= ((T)(y)))",
"#define m3_lt(T, x, y) (((T)(x)) < ((T)(y)))",
"#define m3_le(T, x, y) (((T)(x)) <= ((T)(y)))",
"#define m3_check_range(T, value, low, high) (((T)(value)) < ((T)(low)) || ((T)(high)) < ((T)(value)))",
"#define m3_xor(T, x, y) (((T)(x)) ^ ((T)(y)))",

(* *(T* )p, whose value the C compiler must keep, and not load again: another
   thread may have changed it.  See MarkOnce.  The load itself is an ordinary
   one; the asm, which is empty, may change the value for all the compiler
   knows.  Without optimization gcc and clang load only where the program
   does, and the asm would cost time and space.  Other compilers do a volatile
   load, as gcc and clang do for a floating-point type, which may not fit
   "r". *)
"#define m3_once_volatile(T, p) (*(volatile T*)(p))",
"#if (defined(__GNUC__) || defined(__clang__)) && !defined(__OPTIMIZE__)",
"#define m3_once(T, p) (*(T*)(p))",
"#elif defined(__GNUC__) || defined(__clang__)",
"#define m3_once(T, p) __extension__ ({ T m3_v = *(T*)(p); __asm__ (\"\" : \"+r\" (m3_v)); m3_v; })",
"#else",
"#define m3_once(T, p) m3_once_volatile(T, p)",
"#endif",

(* Helper needed by `loophole` because m3front does not guarantee that
 * `u` will be an rvalue.
 * Class vs. typename, C-style cast vs. reinterpret_cast to cater
 * to older compilers. (The main value of targeting C++ instead of C
 * is portable optimized exception handling.)
 * Reading `u` through a T* breaks the strict-aliasing rules, which gcc
 * and clang optimize on, so they copy the bits instead; the copy folds
 * to a register move, with no call even unoptimized.  MSVC does not
 * optimize on type-based aliasing, so it keeps the cast.
 *)
"#if defined(__GNUC__) || defined(__clang__)",
"template<class T, class U> inline T m3_loophole(U u) { T t; __builtin_memcpy(&t, &u, sizeof t); return t; }",
"#else",
"template<class T, class U> inline T m3_loophole(U u) { return *(T*)&u; }",
"#endif",

(* m3_vload_T reads a volatile automatic (Var_Volatile) of scalar type T
 * through a call.  Each read of a volatile object is a side effect, and
 * two unsequenced side effects on one object are undefined (C11 6.5p2;
 * C++ [intro.execution]), so an expression that names such a variable
 * twice is undefined, and a recent clang says so (-Wunsequenced-volatile,
 * #1683).  A called function's body is indeterminately sequenced with the
 * rest of the expression, not unsequenced, so reads through m3_vload_T
 * are defined.  It inlines to the same single load.  Plain C, one function
 * per scalar type, made by M3_VLOAD after EXTENDED's typedef (Prefix_Print).
 *)
(* A unit uses few or none of them, so gcc and clang are told not to warn
 * of the rest (-Wunused-function, an error under Darwin's -Werror).  MSVC
 * does not warn of an unused inline function. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define M3_VLOAD(T) __attribute__((unused)) static inline T m3_vload_##T(const volatile T* p) { return *p; }",
"#else",
"#define M3_VLOAD(T) static inline T m3_vload_##T(const volatile T* p) { return *p; }",
"#endif",

"#ifdef _MSC_VER",
"#define _CRT_SECURE_NO_DEPRECATE 1",
"#define _CRT_NONSTDC_NO_DEPRECATE 1",
"// pragma warming(error) is documented as turning a diagnostic into an error but as of year2022 it does not work.",
"// Error 4739 catches m3front problems. See M3CG_MultiPass.TypeVersusSize.",
"#pragma warning(error:4739)   // reference to variable exceeds its storage space",
"#pragma warning(disable:4616) /* there is no warning x (unavoidable if targeting multiple compiler versions) */",
"#pragma warning(disable:4619) /* there is no warning x (unavoidable if targeting multiple compiler versions) */",
"#pragma warning(disable:4100) /* unused parameter */",
"#pragma warning(disable:4115) /* named type definition in parentheses */",
"#pragma warning(disable:4127) /* conditional expression is constant */",
"#pragma warning(disable:4146) /* unary minus operator applied to unsigned type, result still unsigned */",
"#pragma warning(disable:4201) /* nonstandard extension: nameless struct/union */",
"#pragma warning(disable:4214) /* nonstandard extension: bitfield other than int */",
"#pragma warning(disable:4209) /* nonstandard extension: benign re-typedef */",
"#pragma warning(disable:4226) /* nonstandard extension: __export */",
"#pragma warning(disable:4242) /* 'return': conversion from '' to '', possible loss of data */",
"#pragma warning(disable:4244) /* 'return': conversion from '' to '', possible loss of data */",
"#pragma warning(disable:4255) /* () change to (void) */",
"#pragma warning(disable:4310) /* cast truncates constant value */", (* TODO fix these UINT64/INT64 confusion *)
"#pragma warning(disable:4514) /* unused inline function removed */",
"#pragma warning(disable:4668) /* #if of undefined symbol */",
"#pragma warning(disable:4705) /* statement has no effect for merely using assert() at -W4 */",
"#pragma warning(disable:4715) /* not all control paths return a value */",
"#pragma warning(disable:4716) /* must return a value */",
"#pragma warning(disable:4820) /* padding inserted */",
"#pragma warning(disable:5045) /* Compiler will insert Spectre mitigation for memory load if /Qspectre switch specified */", (* TODO fix *)
"",
"#pragma warning(error:4700)   // unitialized local variable used",
"",
"#endif",
(* TODO ideally these are char* for K&R or ideally absent when strong
   typing and setjmp work done *)
"#define ADDRESS ADDRESS",
"typedef char* ADDRESS;",
"typedef char* STRUCT;",
"typedef signed char INT8;", (* m3core.h is a bit more portable here, via limits.h; TODO: C99 *)
"typedef unsigned char UINT8;",
"typedef short INT16;",
"typedef unsigned short UINT16;",
"typedef int INT32;",
"typedef unsigned int UINT32;",
"#if !defined(_LONGLONG) && (defined(_MSC_VER) || defined(__DECC) || defined(__DECCXX) || defined(__int64))", (* matches m3core.h *)
"typedef __int64 INT64;",
"typedef unsigned __int64 UINT64;",
"#define  INT64_(x) x##I64",
"#define UINT64_(x) x##UI64",
"#else",
"typedef long long INT64;",
"typedef unsigned long long UINT64;",
"#define  INT64_(x) x##LL",
"#define UINT64_(x) x##ULL",
"#endif",

(* This chunk can/should be moved to HelperFunctions i.e. memcmp | memmove |
   memcpy | memset | copy_n | zero | set_compare, esp. to reduce #include
   <stddef.h>.
   NOTE: While the vast majority of systems, except NT and VMS, have unsigned
   long the same size as size_t, size_t could also be unsigned int on 32bit
   systems or unsigned long long on 64bit systems, and the correct type
   should be used, unless we have an intermediate function and cast.
   NOTE: NT and likely VMS are the exception the previous -- 32bit long always.
*)
"#if defined(_WIN64)",
"typedef UINT64 size_t;",
"#elif defined(_WIN32)",
"typedef unsigned size_t;",
"#elif defined(__SIZE_TYPE__)", (* gcc, clang *)
"typedef __SIZE_TYPE__ size_t;",
"#elif defined(__APPLE__) /*|| defined(_LP64) || defined(__LP64__)*/",
"typedef unsigned long size_t;",
"#else",
(*"typedef unsigned int size_t;",*)
"#include <stddef.h>", (* try to remove this, it is slow -- need size_t *)
"#endif",

"/* http://c.knowcoding.com/view/23699-portable-alloca.html */",
"/* Find a good version of alloca. */",
"#ifndef alloca",
"# ifdef __GNUC__",
"#  define alloca __builtin_alloca",
(* This was thought to handle VMS but has never been tested.
"# elif !defined(__osf__) && (defined(__DECC) || defined(__DECCXX))",
"#  define alloca(x) __ALLOCA(x)", VMS?
*)
"# elif defined(_MSC_VER)",

"#ifdef __cplusplus",
"extern \"C\" {",
"#endif",

"   void * _alloca(size_t size);",

"#ifdef __cplusplus",
"} /* extern \"C\" */",
"#endif",

"#  define alloca _alloca",
"# else",
(* This is verified correct for Solaris, Tru64/OSF1, documented correct for AIX. TODO: Irix, HP-UX, etc. *)
"#  include <alloca.h>",
"# endif",
"#endif",

"#define REAL REAL",
"#define LONGREAL LONGREAL",
"#define EXTENDED EXTENDED",

(* Infinity and NaN, as floating-point constants print, are the
   compilers' built-ins where they have them: what
   std::numeric_limits<double> returns on gcc, clang and MSVC, without
   <limits>, which MSVC took more than half its compile time to parse in
   a typical unit. *)
"#if defined(__GNUC__) || defined(__clang__) || (defined(_MSC_VER) && _MSC_VER >= 1920)",
"#define INFINITY (__builtin_huge_val())",
"#define NAN (__builtin_nan(\"0\"))",
"#else",
"#include <limits>",
"#define INFINITY (std::numeric_limits<double>::infinity() )",
"#define NAN (std::numeric_limits<double>::quiet_NaN() )",
"#endif",
"#define Infinity INFINITY",
"#define NaN NAN",

"typedef float REAL;",
"typedef double LONGREAL;",

"#ifdef __cplusplus",
"extern \"C\" {",
"#endif",

(* see m3core.h for more about cdecl/stdcall *)
"#if !defined(_WIN32) && !defined(__CYGWIN__)",
"#undef __cdecl",
"#undef __stdcall",
"#define __cdecl /* nothing */",
"#define __stdcall /* nothing */",
"#endif",
"#define STRUCT(n) struct_##n##_t", (* TODO prune if not used *)
(* TODO struct1 and struct2 should not be needed.
   struct4 and struct8 can go away when we make open arrays and jmpbufs
   better typed, and then struct can go also *)
"#define STRUCT1(n) typedef struct { volatile char a[n]; }     STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT2(n) typedef struct { volatile short a[n/2]; }  STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT4(n) typedef struct { volatile int a[n/4]; }    STRUCT(n);", (* TODO prune if not used *)
"#define STRUCT8(n) typedef struct { volatile UINT64 a[n/8]; } STRUCT(n);", (* TODO prune if not used *)

(* Optimize memcpy, memset, etc.
* define as a form of forceinline. *)
"#if defined(__GNUC__) || defined(__clang__)",
"#define m3_memcmp __builtin_memcmp",
"#define m3_memcpy __builtin_memcpy",
"#define m3_memmove __builtin_memmove",
"#define m3_memset __builtin_memset",
"#elif defined(_MSC_VER)",
"int   memcmp(const void*, const void*, size_t);",
"void* memcpy(void*, const void* source, size_t);",
"void* memmove(void*, const void* source, size_t);",
"void* memset(void*, int, size_t);",
(* There is no memmove intrinsic. *)
"#pragma intrinsic(memcmp)",
"#pragma intrinsic(memcpy)",
"#pragma intrinsic(memset)",
"#define m3_memcmp memcmp",
"#define m3_memcpy memcpy",
"#define m3_memmove memmove",
"#define m3_memset memset",
"#else",
(* Other compilers. *)
"int  m3_memcmp(const void* a, const void* b, size_t n);",
"void m3_memcpy(void* dest, const void* source, size_t n);",
"void m3_memmove(void* dest, const void* source, size_t n);",
"void m3_memset(void* dest, int fill, size_t count);",
"#endif",
"} /* extern \"C\" */",
"struct _M3Exc { void* act; };",
"extern \"C\" {",

""};

<*NOWARN*>CONST Suffix = ARRAY OF TEXT {
"\n#ifdef __cplusplus",
"} /* extern \"C\" */",
"#endif"
};

CONST intLiteralPrefix = ARRAY CGType OF TEXT {
    "",  "((INT8)",             (* 0 1 *)
    "",  "((INT16)",            (* 2 2 *)
    "", "",                     (* 4 3 *)
    "UINT64_(", "INT64_(",      (* 6 7 *)
    NIL, ..  (* 8 REAL 9 LONGREAL A EXTENDED B ADDRESS C STRUCT D void *)
};

CONST intLiteralSuffix = ARRAY CGType OF TEXT {
    "U",  ")",  (* 0 1 UINT8  INT8 *)
    "U",  ")",  (* 2 3 UINT16 INT16 *)
    "U", "",    (* 4 5 UINT32 INT32 *)
    ")", ")",   (* 6 7 UINT64 INT64 *)
    NIL, ..     (* 8 REAL 9 LONGREAL A EXTENDED B ADDRESS C STRUCT D void *)
};

VAR cgtypeToText := ARRAY CGType OF TEXT {
    Text_uint8,  Text_int8,   (* 0 1 *)
    Text_uint16, Text_int16,  (* 2 3 *)
    Text_uint32, Text_int32,  (* 4 5 *)
    Text_uint64, Text_int64,  (* 6 7 *)
    "float",  (* REAL *)        (* 8 *)
    "double", (* LONGREAL *)    (* 9 *)
    "EXTENDED", (* EXTENDED *)    (* A *)
    Text_address,               (* B *)
    "STRUCT",                   (* C *)
    "void"                      (* D *)
};

(* Mainly ADDRESS -> void* to avoid warnings but also cleanups *)
VAR cgtypeToParamText := ARRAY CGType OF TEXT {
    "unsigned char",  "signed char",
    "unsigned short", "short",
    "unsigned", "int",
    "UINT64", "INT64",
    "float", "double", "EXTENDED",
    "void*",
    NIL,
    NIL
 };

TYPE IntegerTypes = [CGType.Word8 .. CGType.Int64];

CONST minMaxPossiblyValidForType = ARRAY CGType OF MinMaxBool_t {
    minMaxTrue, minMaxTrue, (* 8 *)
    minMaxTrue, minMaxTrue, (* 16 *)
    minMaxTrue, minMaxTrue, (* 32 *)
    minMaxTrue, minMaxTrue, (* 64 *)
    minMaxFalse, minMaxFalse, minMaxFalse, (* real, longreal, extended *)
    minMaxFalse, minMaxFalse, minMaxFalse (* address, struct, void *)
};
CONST cgtypeIsUnsignedInt = ARRAY CGType OF BOOLEAN {
    TRUE, FALSE, (* 8 *)
    TRUE, FALSE, (* 16 *)
    TRUE, FALSE, (* 32 *)
    TRUE, FALSE, (* 64 *)
    FALSE, FALSE, FALSE, (* real, longreal, extended *)
    FALSE, FALSE, FALSE (* address, struct, void *)
};
CONST cgtypeIsSignedInt = ARRAY CGType OF BOOLEAN {
    FALSE, TRUE, (* 8 *)
    FALSE, TRUE, (* 16 *)
    FALSE, TRUE, (* 32 *)
    FALSE, TRUE, (* 64 *)
    FALSE, FALSE, FALSE, (* real, longreal, extended *)
    FALSE, FALSE, FALSE (* address, struct, void *)
};
<*UNUSED*>CONST cgtypeSizeBits = ARRAY CGType OF [0..64] {
    8, 8, 16, 16, 32, 32, 64, 64,
    32, 64, 64, (* real, longreal, extended *)
    0, 0, 0 (* address, struct, void *)
};
CONST cgtypeSizeBytes = ARRAY CGType OF [0..8] {
    1, 1, 2, 2, 4, 4, 8, 8,
    4, 8, 8, (* real, longreal, extended *)
    0, 0, 0 (* address, struct, void *)
};

CONST Min = 0;
CONST Max = 1;
TYPE MinOrMax = [Min..Max];
TYPE MinMaxInt_t = ARRAY MinOrMax OF Target.Int;
TYPE MinMaxBool_t = ARRAY MinOrMax OF BOOLEAN;

CONST minMaxFalse = MinMaxBool_t { FALSE, FALSE };
CONST minMaxTrue = MinMaxBool_t { TRUE, TRUE };
CONST int32MinMax = MinMaxInt_t{TInt.Min32, TInt.Max32};
CONST int64MinMax = MinMaxInt_t{TInt.Min64, TInt.Max64};

CONST typeMinMax = ARRAY CGType OF MinMaxInt_t {
    MinMaxInt_t{ TInt.Zero,  TWord.Max8  }, (* UINT8 *)
    MinMaxInt_t{ TInt.Min8,  TInt.Max8   }, (*  INT8 *)
    MinMaxInt_t{ TInt.Zero,  TWord.Max16 }, (* UINT16 *)
    MinMaxInt_t{ TInt.Min16, TInt.Max16  }, (*  INT16 *)
    MinMaxInt_t{ TInt.Zero,  TWord.Max32 }, (* UINT32 *)
    int32MinMax,
    MinMaxInt_t{ TInt.Zero,  TWord.Max64 }, (* UINT64 *)
    int64MinMax,
    (* The rest are not used, but provided for convenience. *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }, (* real *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }, (* longreal *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }, (* extended  *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }, (* address  *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }, (* struct  *)
    MinMaxInt_t{ TInt.Zero,  TInt.Zero   }  (* void  *)
};
CONST typeToUnsigned = ARRAY IntegerTypes OF IntegerTypes {
    CGType.Word8, CGType.Word8,
    CGType.Word16, CGType.Word16,
    CGType.Word32, CGType.Word32,
    CGType.Word64, CGType.Word64
};
CONST CompareOpC = ARRAY CompareOp OF TEXT { "==", "!=", ">", ">=", "<", "<=" };
CONST ConvertOpName = ARRAY ConvertOp OF TEXT { "round", "trunc", "floor", "ceil" };
CONST CompareOpName = ARRAY CompareOp OF TEXT { "eq", "ne", "gt", "ge", "lt", "le" };

(*---------------------------------------------------------------------------*)

PROCEDURE ExprClone (e: Expr_t): Expr_t =
BEGIN
  RETURN NEW (Expr_t,
              self := e.self,
              expr_type := e.expr_type,
              current_proc := e.current_proc,
              points_to_cgtype := e.points_to_cgtype,
              refers_to_typeid := e.refers_to_typeid,
              float_value := e.float_value,
              text_value := e.text_value,
              minmax_valid := e.minmax_valid,
              minmax := e.minmax,
              cgtype := e.cgtype,
              typeid := e.typeid,
              type := e.type,
              c_text := e.c_text,
              c_unop_text := e.c_unop_text,
              c_binop_text := e.c_binop_text,
              left := e.left,
              right := e.right,
              type_text := e.type_text);
END ExprClone;

PROCEDURE paren(expr: Expr_t): Expr_t =
VAR e2 := ExprClone (expr);
BEGIN
(* It is possible we can reduce parens, but it is not as simple as it seems.
e.g. naive approach:
   ((ADDRESS)(1 + 2))
=> (ADDRESS)(1 + 2)
=> ADDRESS)(1 + 2
oops
The correct approach requires verifying the parens match.
*)
  e2.c_text := "(" & expr.CText() & ")";
  RETURN e2;
END paren;

PROCEDURE pop(self: T; n: CARDINAL := 1) =
BEGIN
    FOR i := 1 TO n DO
        EVAL self.stack.remlo();
    END;
END pop;

PROCEDURE push(self: T; <*UNUSED*>type: CGType; expression: Expr_t) =
BEGIN
    self.stack.addlo(expression);
END push;

PROCEDURE get(self: T; n: CARDINAL := 0): Expr_t =
BEGIN
    RETURN NARROW(self.stack.get(n), Expr_t);
END get;

PROCEDURE SuppressLineDirective(self: T; adjust: INTEGER; <*UNUSED*>reason: TEXT) =
BEGIN
    INC(self.suppress_line_directive, adjust);
END SuppressLineDirective;

PROCEDURE print(self: T; text: TEXT) = <*FATAL ANY*>
VAR length := 0;
    text_last_char := '\000';
BEGIN
    IF text = NIL THEN
        RETURN;
    END;

    length := Text.Length(text);
    IF length = 0 THEN
        RETURN;
    END;

    text_last_char := Text.GetChar(text, length - 1);

    IF output_extra_newlines AND Text.FindChar(text, '\n') = -1 THEN
        Wr.PutText(self.c, text & "\n");
        self.last_char_was_newline := TRUE;
    ELSE
        Wr.PutText(self.c, text);
        self.last_char_was_newline := FALSE;
    END;

    IF text = self.line_directive OR text = self.nl_line_directive THEN
        self.width := 0;
        self.last_char_was_newline := TRUE;
        RETURN;
    END;

    IF (*self.suppress_line_directive < 1 AND*) text_last_char = '\n' THEN
        Wr.PutText(self.c, self.line_directive);
        self.width := 0;
        self.last_char_was_newline := TRUE;
        RETURN;
    END;

    IF Text.FindChar(text, '\n') # -1 THEN
        self.width := 0; (* roughly *)
        Wr.PutText(self.c, self.nl_line_directive);
        self.last_char_was_newline := TRUE;
        RETURN;
    END;

    INC(self.width, length);
    IF self.width < 1000 THEN
        self.last_char_was_newline := FALSE;
        RETURN;
    END;

    self.width := 0;
    IF self.last_char_was_newline THEN
        Wr.PutText(self.c, self.line_directive);
    ELSE
        Wr.PutText(self.c, self.nl_line_directive);
    END;
    self.last_char_was_newline := TRUE;
END print;

(*---------------------------------------------------------------------------*)

PROCEDURE NewInternal (cfile: Wr.T): T =
VAR self := NEW (T);
BEGIN
    (* The CHAR typename exists to satisfy DeclareTypes dependency walk, but should not be
     * actually typedefed. It conflicts with windows.h. UCHAR replaces it right after this. *)
    self.const_INTEGER := M3ID.Add("const_INTEGER"); (* special case *)
    self.typeidToType := NEW(IntRefTbl.Default).init(); (* FUTURE? *)
    self.multipass := NEW(Multipass_t).Init();
    self.multipass.reuse_refs := TRUE; (* TODO: change them all to integers *)
    self.multipass.self := self;
    self.c := cfile;
    self.fields := NEW(TextSeq.T).init();
    self.initializer := NEW(TextSeq.T).init();
    self.debug_initializer := NEW(CharSeq.T).init();
    self.stack := NEW(RefSeq.T).init(); (* Expr_t *)
    self.params := NEW(RefSeq.T).init(); (* TODO Expr_t *)
    self.pendingTypes := NEW(RefSeq.T).init();
    self.dummy_proc := NEW(Proc_t);             (* avoid null derefs for indirect calls *)
    self.proc_being_called := self.dummy_proc;  (* avoid null derefs for indirect calls *)
    self.imported_procs := NEW(RefSeq.T).init();
    self.declared_procs := NEW(RefSeq.T).init();
    self.procs_pending_output := NEW(RefSeq.T).init();
    RETURN self;
END NewInternal;

PROCEDURE New0 (cfile: Wr.T): M3CG.T =
VAR self := NewInternal (cfile);
BEGIN
    RETURN self.multipass;
END New0;

PROCEDURE TextRemoveAtEnd (VAR t: TEXT; a: TEXT): BOOLEAN =
VAR result := TextUtils.EndsWith (t, a);
BEGIN
  IF result THEN
    t := Text.Sub (t, 0, Text.Length (t) - Text.Length (a));
  END;
  RETURN result;
END TextRemoveAtEnd;

<*UNUSED*>PROCEDURE TextSubstituteAtEnd (VAR t: TEXT; a, b: TEXT): BOOLEAN =
VAR result := TextRemoveAtEnd (t, a);
BEGIN
  IF result THEN
    t := t & b;
  END;
  RETURN result;
END TextSubstituteAtEnd;

PROCEDURE TextToId (VAR t: TEXT) =
BEGIN
  t := TextUtils.Substitute (t, ".", "_");
  t := TextUtils.Substitute (t, "-", "_");
  (* TODO more ways to turn into valid identifier prefix? Handle in m3front. *)
END TextToId;

PROCEDURE New (<*UNUSED*>library (* or program *): TEXT;
               <*UNUSED*>source (* lacks extension .m3 or .i3 *): Name;
               cfile: Wr.T;
               target_name: TEXT): M3CG.T =
VAR self := NewInternal (cfile);
BEGIN
  EVAL TextRemoveAtEnd (target_name, "3.c") OR TextRemoveAtEnd (target_name, "3.cpp");
  TextToId (target_name);
  (* library is like "cm3"
   * source is like "Arg" unfortunately without module or interface indicated.
   * target_name is like "Arg.i3.c"
   *
   * We want to be able to concatenate m3c output files across a static link.
   * m3front gives us unnamed linked symbols like segments.
   * self.unique and an incrementing counter is used to generate unique symbols.
   *
   * TODO m3front should satisfy these requirements instead.
   *)
  self.unique := target_name & "_";
  RETURN self.multipass;
END New;

(*---------------------------------------------------------------------------*)

(* Poorly defined types that are just ADDRESS *)
(* TODO Some/all of these can be better typed *)

TYPE AddressType_t = Type_CanBeDefinedTrue_t OBJECT
OVERRIDES
    define := addressType_define;
END;

PROCEDURE addressType_define(type: AddressType_t; self: T) =
BEGIN
    ifndef (self, type.text);
    print(self, "/*1addressType_define*/typedef ADDRESS " & type.text & ";\n");
    endif (self);

    IF type.text # type.base_text THEN
      ifndef (self, type.base_text);
      print(self, "/*2addressType_define*/typedef ADDRESS " & type.base_text & ";\n");
      endif (self);
    END;
END addressType_define;

(*---------------------------------------------------------------------------*)

PROCEDURE DeclareBuiltinTypes(self: T) =
VAR widechar_target_type: Target.CGType;
    widechar_last := 0;
    type: Type_t := NIL;
BEGIN
    (* Builtin/base types start out as state := Type_State.CanBeDefined or Defined  *)

    (* This will produce either typedef INT32 T1234.. or typedef INT64 T1234...
     * and then typedef T1234... INTEGER.
     *)
    type := NEW (Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Integer.cg_type, typeid := UID_INTEGER);
    self.Type_Init(type);
    EVAL declare_typename_replace (self, type.typeid, M3ID.Add ("INTEGER"));
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("CARDINAL")); (* TODO remove this *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "INTEGER"; (* more readable output (fewer hashes) *)
    type.text := "INTEGER"; (* more readable output (fewer hashes) *)

    (* TODO: We do not have to define UID_WORD ourselves. m3front describes
     * it as a subrange of INTEGER. But we rename it or readability,
     * and maybe we have the signedness wrong.
     *)
    type := NEW (Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Word.cg_type, typeid := UID_WORD);
    self.Type_Init (type);
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("WORD_T")); (* TODO rename this? *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "WORD_T"; (* more readable output (fewer hashes) *)
    type.text := "WORD_T"; (* more readable output (fewer hashes) *)

    type := NEW (Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Int64.cg_type, typeid := UID_LONGINT);
    self.Type_Init (type);
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("LONGINT")); (* TODO remove this *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "INT64"; (* more readable output (fewer hashes) *)
    type.text := "INT64"; (* more readable output (fewer hashes) *)

    type := NEW (Float_t, class := "Float_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Real.cg_type, typeid := UID_REEL);
    self.Type_Init (type);
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("REAL")); (* TODO remove this *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "float"; (* more readable output (fewer hashes) *)
    type.text := "float"; (* more readable output (fewer hashes) *)

    type := NEW(Float_t, class := "Float_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Longreal.cg_type, typeid := UID_LREEL);
    self.Type_Init (type);
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("LONGREAL")); (* TODO remove this *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "double"; (* more readable output (fewer hashes) *)
    type.text := "double"; (* more readable output (fewer hashes) *)

    type := NEW(Float_t, class := "Float_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Extended.cg_type, typeid := UID_XREEL);
    self.Type_Init (type);
    EVAL declare_typename_no_replace (self, type.typeid, M3ID.Add ("EXTENDED")); (* TODO remove this *)
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "EXTENDED"; (* more readable output (fewer hashes) *)
    type.text := "EXTENDED"; (* more readable output (fewer hashes) *)

    (* TODO: We do not have to predeclare BOOLEAN, m3front provides it.
     * But after it is declared, we should find it and rename it.
     * We might need to rename the members, or do not let them be defined.
     *)
    type := NEW (Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Word8.cg_type, typeid := UID_BOOLEAN (* ,max := IntToTarget(self, 1), *));
    self.Type_Init (type);
    EVAL declare_typename_replace (self, type.typeid, M3ID.Add ("BOOLEAN"));
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "BOOLEAN"; (* more readable output (fewer hashes) *)
    type.text := "BOOLEAN"; (* more readable output (fewer hashes) *)

    (* TODO: We do not have to predeclare CHAR, m3front provides it.
     * We should tolerate enums that get no elements defined.
     * But after it is declared, we should find it and rename it.
     *)
    type := NEW(Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Word8.cg_type, typeid := UID_CHAR (* ,max := IntToTarget(self, 16_FF), *));
    self.Type_Init (type);
    EVAL declare_typename_replace (self, type.typeid, M3ID.Add("UCHAR"));
    EVAL DeclareTypes_FlushOnce (self);
    type.base_text := "UCHAR"; (* more readable output (fewer hashes) *)
    type.text := "UCHAR"; (* more readable output (fewer hashes) *)

    widechar_target_type := Target.Word16.cg_type;
    widechar_last := 16_FFFF; (* The defaults. *)
    IF self.multipass.op_counts[M3CG_Binary.Op.widechar_size] > 0 THEN
      WITH op_widechar_size_list = self.multipass.op_data[M3CG_Binary.Op.widechar_size] DO
        TYPECASE op_widechar_size_list[LAST(op_widechar_size_list^)]
        OF NULL =>
        | M3CG_MultiPass.widechar_size_t (op_widechar_size) =>
          IF op_widechar_size.size = 32 THEN
            widechar_target_type := Target.Word32.cg_type;
            widechar_last := 16_10FFFF;
          END;
        ELSE
        END;
      END;
    END;

    (* TODO: We do not have to predeclare WIDECHAR, m3front provides it.
     * We should tolerate enums that get no elements defined.
     * But after it is declared, we should find it and rename it.
     *)
    type := NEW (Integer_t, class := "Integer_t", self := self, state := Type_State.CanBeDefined, cgtype := widechar_target_type,
                 typeid := UID_WIDECHAR, (* max := IntToTarget(self, widechar_last), *) text := "WIDECHAR");
    self.Type_Init (type);

    TYPE AddressTypeInit_t = RECORD
        typeid: TypeUID := 0;
        text: TEXT := NIL;
    END;
    VAR addressTypes := ARRAY [0..6] OF AddressTypeInit_t {
        AddressTypeInit_t {UID_MUTEX, "MUTEX"},
        AddressTypeInit_t {UID_TEXT, "TEXT"},
        AddressTypeInit_t {UID_ROOT, "ROOT"},
        AddressTypeInit_t {UID_UNTRACED_ROOT, "UNTRACED_ROOT"},
        AddressTypeInit_t {UID_REFANY, "REFANY"},
        AddressTypeInit_t {UID_ADDR, Text_address},
        AddressTypeInit_t {UID_NULL, "M3_NULL_T"}
    };
    BEGIN
        FOR i := FIRST(addressTypes) TO LAST(addressTypes) DO
            WITH a = addressTypes[i] DO
                type := NEW(AddressType_t, class := "AddressType_t", self := self, state := Type_State.CanBeDefined, cgtype := Target.Address.cg_type, typeid := a.typeid);
                self.Type_Init (type);
                EVAL declare_typename_replace (self, a.typeid, M3ID.Add (a.text));
                type.base_text := a.text; (* more readable output (fewer hashes) *)
                type.text := a.text; (* more readable output (fewer hashes) *)
            END;
        END;
    END;

END DeclareBuiltinTypes;

(*------------------------------------------------ READONLY configuration ---*)

PROCEDURE DefaultErrorHandler (msg: TEXT) =
<*FATAL Wr.Failure, Thread.Alerted*>
BEGIN
    Wr.PutText (Stdio.stdout, Wr.EOL & "** ERROR in M3C: " & msg & " **" & Wr.EOL);
    Process.Exit (1);
END DefaultErrorHandler;

PROCEDURE set_error_handler (<*NOWARN*>self: T; <*NOWARN*>p: ErrorHandler) =
BEGIN
    self.Err := p;
END set_error_handler;

(*----------------------------------------------------- compilation units ---*)


PROCEDURE CheckScalar (self: T;  name: TEXT;  t: CGType;  size, align: CARDINAL) =
  BEGIN
    print (self, "M3_CHECK_SCALAR(" & name & ", " & cgtypeToText[t] & ", "
                 & IntToDec (size DIV 8) & ", " & IntToDec (align DIV 8) & ")\n");
  END CheckScalar;

PROCEDURE Prefix_Print(self: T; multipass: Multipass_t) =
BEGIN
    self.comment("begin unit");
(*  This breaks portable distribution format.
    self.comment("M3_TARGET = ", Target.System_name);
    self.comment("M3_WORDSIZE = ", IntToDec(Target.Word.size));
*)
    self.static_link_id := M3ID.Add("_static_link");
    self.alloca_id := M3ID.Add("alloca");
    self.setjmp_id := M3ID.Add("m3_setjmp");
    self.RTHooks_ReportFault_id := M3ID.Add("RTHooks__ReportFault");
    self.RTHooks_Raise_id := M3ID.Add("RTHooks__Raise");
    self.RTException_Raise_id := M3ID.Add("RTException__Raise");
    self.RTHooks_ResumeRaise_id := M3ID.Add("RTHooks__ResumeRaise");
    self.RTException_ResumeRaise_id := M3ID.Add("RTException__ResumeRaise");
    self.RTHooks_AssertFailed_id := M3ID.Add("RTHooks__AssertFailed");
    self.RTStack_ThrowM3Exc_id := M3ID.Add("RTStack__ThrowM3Exc");
    self.RT0_ModulePtr_id := M3ID.Add("RT0__ModulePtr");
    SuppressLineDirective(self, 1, "begin_unit");
    IF NUMBER(multipass.op_data[M3CG_Binary.Op.case_jump]^) > 0 THEN
        IF CaseDefaultAssertFalse THEN
            print(self, "#include <assert.h>\n");
        END;
    END;
    FOR i := FIRST(Prefix) TO LAST(Prefix) DO
        print(self, Prefix[i] & "\n");
    END;
    IF Target.Extended.size = 128 THEN
      (* EXTENDED is the C compiler's long double where that is binary128
         (a 113-bit significand), with the C library's truncl, floorl and
         ceill; otherwise _Float128, with libquadmath's truncq, floorq and
         ceilq.  The choice is the C compiler's, not the target's name.
         M3_EXTENDED_MATH(trunc) names the one or the other.  g++ < 13 and
         clang++ have no _Float128 in C++; __float128 is the same IEEE
         binary128 type on x86-64, and libquadmath's own type. *)
      print(self, "#if defined(__LDBL_MANT_DIG__) && __LDBL_MANT_DIG__ == 113\n" &
                  "typedef long double EXTENDED;\n" &
                  "#define M3_EXTENDED_MATH(f) f##l\n" &
                  "#else\n");
      print(self, "#if defined(__cplusplus)\n" &
                  "#define _Float128 __float128\n" &
                  "#endif\n");
      print(self, "typedef _Float128 EXTENDED;\n" &
                  "#define M3_EXTENDED_MATH(f) f##q\n" &
                  "#endif\n");
    ELSE
      print(self,"typedef double EXTENDED;\n");
    END;
    (* The front end lays out every record and every module's data from
       Target's sizes and alignments; the C compiler lays out the same
       structs from its own.  Say so where they differ, at compile time,
       naming the type, rather than at run time (#1665).  The alignment is
       a struct member's (the offset after a char), as records use: on i386
       gcc's alignof(double) is 8 but a double member is 4-aligned. *)
    print(self, "#define M3_CHECK_SCALAR(N, T, s, a) "
      & "typedef struct { char c; T t; } m3_align_##N; "
      & "typedef char m3_size_##N[sizeof(T) == (s) ? 1 : -1]; "
      & "typedef char m3_alignment_##N[M3_OFFSETOF(m3_align_##N, t) == (a) ? 1 : -1];\n");
    CheckScalar (self, "INTEGER", Target.Integer.cg_type, Target.Integer.size, Target.Integer.align);
    CheckScalar (self, "LONGINT", Target.Longint.cg_type, Target.Longint.size, Target.Longint.align);
    CheckScalar (self, "REAL", Target.Real.cg_type, Target.Real.size, Target.Real.align);
    CheckScalar (self, "LONGREAL", Target.Longreal.cg_type, Target.Longreal.size, Target.Longreal.align);
    CheckScalar (self, "EXTENDED", Target.Extended.cg_type, Target.Extended.size, Target.Extended.align);
    CheckScalar (self, "ADDRESS", Target.Address.cg_type, Target.Address.size, Target.Address.align);
    (* m3_vload_T for each scalar type (VLoad), now that EXTENDED is declared *)
    FOR t := FIRST(CGType) TO CGType.Addr DO
        print(self, "M3_VLOAD(" & cgtypeToText[t] & ")");
    END;
    print(self, "\n");
END Prefix_Print;

PROCEDURE multipass_end_unit(self: Multipass_t) =
(* called at the end of the first pass -- we have everything
   in memory now, except for the end_unit itself.

   This function is in control of coordinating the passes.
 *)
VAR x := self.self;
    index := 0;
BEGIN
    x.typedef_defined := NEW(TextSetDef.T).init(251);
    M3CG_MultiPass.end_unit(self); (* let M3CG_MultiPass do its usual last step *)
    self.Replay(x, index, self.op_data[M3CG_Binary.Op.begin_unit]);
    self.Replay(x, index, self.op_data[M3CG_Binary.Op.set_error_handler]);
    Prefix_Print(x, self);

    (* declare/define types *)
    IF NOT DeclareTypes(self) THEN
      RETURN;
    END;

    HelperFunctions(self);
    GetStructSizes(self); (* TODO remove this when we finish strong typing *)

    (* forward declare functions/variables in this module and imports *)

    x.comment("begin: imports");
    self.Replay(NEW(Imports_t, self := x), index);
    x.comment("end: imports");

    (* discover all locals, including temps and params and check_* *)

    x.comment("begin: locals");
    x.temp_vars := NEW(REF ARRAY OF Var_t, NUMBER(self.data^));
    self.Replay(NEW(Locals_t, self := x), x.op_index);
    x.comment("end: locals");

    (* segments/globals *)

    x.comment("begin: segments/globals");
    self.Replay(NEW(Segments_t, self := x), index);
    x.comment("end: segments/globals");

    (* labels, variables, maybe procedures -- which are used *)
    MarkUsed(self);

    (* loads whose value is tested and then used *)
    MarkOnce(self);

    (* last pass *)

    self.Replay(x, x.op_index);
END multipass_end_unit;

PROCEDURE begin_unit(self: T; <*UNUSED*>optimize: INTEGER) =
(* The first call in a particular pass. *)
BEGIN
    self.in_proc := FALSE;
    self.current_proc := NIL;
    self.in_proc_call := FALSE;
    self.abort_in_call := FALSE;
END begin_unit;

PROCEDURE end_unit(self: T) =
(* The last call in a particular pass. *)
BEGIN
    self.comment("end unit");
    self.line_directive := ""; (* really suppress *)
    self.nl_line_directive := "\n"; (* really suppress *)
    SuppressLineDirective(self, 1, "end_unit");
    FOR i := FIRST(Suffix) TO LAST(Suffix) DO
        print(self, Suffix[i]);
        print(self, "\n");
    END;
    SuppressLineDirective(self, -1, "end_unit");
END end_unit;

(*------------------------------------------------ debugging line numbers ---*)

PROCEDURE set_source_file(self: T; file: TEXT) =
(* Sets the current source file name. Subsequent statements
   and expressions are associated with this source location. *)
BEGIN
    file := TextUtils.SubstChar(file, '\\', '/');
    file := Target.CleanupSourcePath(file);

    IF debug_verbose THEN
        self.comment("set_source_file file:", file);
    ELSIF debug THEN
        self.comment("set_source_file");
    END;
    self.file := file;
    SetLineDirective(self);
END set_source_file;

PROCEDURE set_source_line(self: T; line: INTEGER) =
(* Sets the current source line number. Subsequent statements
and expressions are associated with this source location. *)
BEGIN
    IF debug_verbose THEN
        self.comment("set_source_line ", IntToDec(line));
    ELSIF debug THEN
        self.comment("set_source_line");
    END;
    self.line := line;
    SetLineDirective(self);
END set_source_line;

(*------------------------------------------- debugging type declarations ---*)

PROCEDURE declare_typename_common (self: T; typeid: TypeUID; name: Name; replace: BOOLEAN): Typename_t =
VAR nameText1: TEXT := NIL;
    nameText2: TEXT := NIL;
    typename: Typename_t := NIL;
BEGIN
  IF name = M3ID.NoID THEN
    RETURN NIL;
  END;

  IF debug_types THEN
    self.comment("declare_typename_common typeid:" & TypeIDToText (typeid));
  END;

  typename := GetTypename (self, name);
  IF typename # NIL THEN
    IF debug_types THEN
      self.comment ("declare_typename_common skipping duplicate " & NameT (name));
    END;
    RETURN typename;
  END;

  nameText1 := NameT (name);
  nameText2 := nameText1;
  TextToId (nameText2);
  IF nameText1 # nameText2 THEN
    name := M3ID.Add (nameText2);
  END;

  typename := NEW (Typename_t, class := "Typename_t", self := self, text := nameText2, refers_to_typeid := typeid, name := name, replace := replace);
  IF debug_verbose THEN
    self.comment ("NEW Typename_t " & Type_Fmt (typename) &
                  " nameText1:" & nameText1 &
                  " nameText2:" & nameText2 &
                  " refers_to_typeid:" & TypeIDToText (typename.refers_to_typeid));
  END;
  self.Type_Init (typename);
  PutTypename (self, name, typename);
  RETURN typename;
END declare_typename_common;

PROCEDURE declare_typename_no_replace (self: T; typeid: TypeUID; name: Name): Typename_t =
BEGIN
  IF name = M3ID.NoID THEN RETURN NIL END;
  IF debug_verbose THEN
    self.comment ("declare_typename_no_replace typeid:" & TypeIDToText(typeid)
                  & " name:" & NameT(name));
  END;
  RETURN declare_typename_common (self, typeid, name, replace := FALSE);
END declare_typename_no_replace;

PROCEDURE declare_typename_replace (self: T; typeid: TypeUID; name: Name): Typename_t =
BEGIN
  IF name = M3ID.NoID THEN RETURN NIL END;
  IF debug_verbose THEN
    self.comment ("declare_typename_replace typeid:" & TypeIDToText(typeid)
                  & " name:" & NameT(name));
  END;
  RETURN declare_typename_common (self, typeid, name, replace := TRUE);
END declare_typename_replace;

PROCEDURE declare_typename_internal (self: T; typeid: TypeUID; name: Name) =
BEGIN
  ReplaceName (self, name);
  EVAL declare_typename_replace (self, typeid, name);
END declare_typename_internal;

<*NOWARN*>PROCEDURE declare_typename (declareTypes: DeclareTypes_t; typeid: TypeUID; name: Name) =
(*VAR self := declareTypes.self;*)
BEGIN
(* Global typenames turn out to not be useful.

  IF debug_verbose THEN
    self.comment ("declare_typename typeid:", TypeIDToText (typeid), " name:" & TextOrNIL (NameT(name)));
  ELSIF debug THEN
    self.comment ("declare_typename (ignored)");
  END;
  declare_typename_internal (self, typeid, name);
*)
END declare_typename;

PROCEDURE TypeIDToText (x: TypeUID): TEXT =
BEGIN
    RETURN "T" & UIntToHex(Word.And(16_FFFFFFFF, x));
END TypeIDToText;

PROCEDURE declare_array(self: DeclareTypes_t; typeid, index_typeid, element_typeid: TypeUID; bit_size: BitSize; <*UNUSED*>element_typename: Name) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_array typeid:" & TypeIDToText(typeid)
            & " index_typeid:" & TypeIDToText(index_typeid)
            & " element_typeid:" & TypeIDToText(element_typeid)
            & " bit_size:" & IntToDec(bit_size));
    ELSIF debug THEN
        x.comment("declare_array");
    END;

    x.Type_Init(NEW (FixedArray_t, class := "FixedArray_t", self := x, typeid := typeid, index_typeid := index_typeid, element_typeid := element_typeid, bit_size := bit_size));
  END declare_array;

PROCEDURE declare_open_array(self: DeclareTypes_t; typeid, element_typeid: TypeUID; bit_size: BitSize; <*UNUSED*>element_typename: Name) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_open_array typeid:" & TypeIDToText(typeid)
            & " element_typeid:" & TypeIDToText(element_typeid)
            & " bit_size:" & IntToDec(bit_size));
    ELSIF debug THEN
        x.comment("declare_open_array");
    END;
    <* ASSERT bit_size MOD 32 = 0 *>
    x.Type_Init(NEW (OpenArray_t,
        class := "OpenArray_t",
        self := x,
        typeid := typeid,
        element_typeid := element_typeid,
        bit_size := bit_size));
(*
    WITH element_type = TypeidToType_Get(element_typeid) DO
        IF element_type = NIL THEN
            RTIO.PutText("declare_array nil element_type\n");
            RTIO.Flush();
        END;
        ifndef (self, TypeIDToText (typeid), "//3"); (* ifdef so multiple files can be concatenated and compiled at once *)
        print(self, "/*declare_open_array*/typedef struct {");
        print(self, element_type.text);
        print(self, "* _elts; CARDINAL _size");
        IF bit_size > Target.Integer.size * 2 THEN
            print(self, "s[");
            print(self, IntToDec((bit_size - Target.Integer.size) DIV Target.Integer.size));
            print(self, "]");
        END;
        print(self, ";}" & element_type.text & ";");
        EVAL typeidToType.put(typeid, NEW (OpenArray_t,
                                           self := x,
                                           typeid := typeid,
                                           bit_size := bit_size,
                                           element_typeid := element_typeid,
                                           element_type := element_type));
        endif(self); (* ifdef so multiple files can be concatenated and compiled at once *)
    END;
*)
  END declare_open_array;

PROCEDURE declare_enum(self: DeclareTypes_t; typeid: TypeUID; element_count: INTEGER; bit_size: BitSize) =
VAR x := self.self;
    enum: Enum_t := NIL;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_enum typeid:" & TypeIDToText(typeid)
            & " bit_size:" & IntToDec(bit_size)
            & " element_count:" & IntToDec(element_count));
    ELSIF debug THEN
        x.comment("declare_enum");
    END;

    Assert (x, bit_size = 8 OR bit_size = 16 OR bit_size = 32, "bit_size = 8 OR bit_size = 16 OR bit_size = 32");
    Assert (x, element_count >= 0, "element_count >= 0");  (* {} has none *)
    Assert (x, self.enum = NIL, "self.enum = NIL");
    Assert (x, self.enum_value = -1, "self.enum_value = -1");

    enum := NEW(Enum_t,
                class := "Enum_t",
                self := x,
                typeid := typeid,
                min := TInt.Zero,
                max := IntToTarget(x, element_count - 1),
                names := NEW(REF ARRAY OF Name, element_count),
                cgtype := BitsToCGUInt[bit_size],
                hash_text := TypeIDToText(typeid));
    IF debug_types THEN
      self.comment ("new enum " & Type_Fmt (enum));
    END;
    Assert (x, self.enum = NIL, "self.enum = NIL");
    Assert (x, self.enum_value = -1, "self.enum_value = -1");
    IF element_count = 0 THEN
      (* no declare_enum_elt follows to complete it *)
      x.Type_Init(enum);
      RETURN;
    END;
    self.enum := enum;
    self.enum_element_count := element_count;
    self.enum_value := 0;
END declare_enum;

PROCEDURE declare_enum_elt(self: DeclareTypes_t; name: Name) =
VAR enum_value := self.enum_value;
    enum_element_count := self.enum_element_count;
    x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_enum_elt name:", NameT(name), "=", IntToDec(self.enum_value));
    ELSIF debug THEN
        x.comment("declare_enum_elt");
    END;

    IF enum_value < 0 OR enum_value >= enum_element_count THEN
        Err(x, "declare_enum_elt overflow");
        RETURN;
    END;

    Assert (x, self.enum # NIL, "self.enum # NIL");
    Assert (x, self.enum.names # NIL, "self.enum.names # NIL");

    IF debug THEN
      x.comment("declare_enum_elt: NUMBER(self.enum.names^):", IntToDec(NUMBER(self.enum.names^)));
      x.comment("declare_enum_elt: enum_element_count:", IntToDec(enum_element_count));
    END;
    Assert (x, NUMBER(self.enum.names^) = enum_element_count, "NUMBER(self.enum.names^) = enum_element_count");

    ReplaceName (x, name);

    self.enum.names[enum_value] := name;
    INC(enum_value);
    IF enum_value = enum_element_count THEN
        x.Type_Init(self.enum);
        self.enum := NIL;
        self.enum_value := -1;
        RETURN;
    END;
    self.enum_value := enum_value;
  END declare_enum_elt;

PROCEDURE declare_packed(self: DeclareTypes_t; typeid: TypeUID; bit_size: BitSize; base_typeid: TypeUID; <*UNUSED*>base_typename: Name) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_packed typeid:" & TypeIDToText(typeid)
            & " bit_size:" & IntToDec(bit_size)
            & " base:" & TypeIDToText(base_typeid));
    ELSIF debug THEN
        x.comment("declare_packed");
    END;
    x.Type_Init(NEW(Packed_t,
        class := "Packed_t",
        self := x,
        typeid := typeid,
        base_typeid := base_typeid,
        bit_size := bit_size));
END declare_packed;

TYPE DeclareTypes_t = M3CG_DoNothing.T OBJECT
    self: T := NIL;

    (* declare_enum, declare_enum_elt *)
    enum: Enum_t := NIL;
    enum_value := -1;
    enum_element_count := -1;

    (* declare_record, declare_field *)
    record: Record_t := NIL;
    previous_field: Field_t := NIL;
    field_count, field_index := 0;
    procType: ProcType_t := NIL;

OVERRIDES
    import_global := import_global;
    declare_typename := declare_typename;
    declare_enum := declare_enum;
    declare_enum_elt := declare_enum_elt;
    declare_record := declare_record;
    declare_field := declare_field;
    declare_pointer := declare_pointer;
    declare_set := declare_set;
    declare_packed := declare_packed;
    declare_exception := declare_exception;
    reveal_opaque := reveal_opaque;
    declare_array := declare_array;
    declare_open_array := declare_open_array;
    declare_indirect := declare_indirect;
    declare_proctype := declare_proctype;
    declare_formal := declare_formal;
    declare_raises := declare_raises;
    declare_object := declare_object;
    declare_method := declare_method;
    declare_opaque := declare_opaque;
    declare_subrange := declare_subrange;
END;

PROCEDURE DeclareTypes_FlushOnce(x: T): BOOLEAN =
VAR size := x.pendingTypes.size();
    result := FALSE;
BEGIN
  x.comment("DeclareTypes_FlushOnce size:" & Fmt.Int (size));
  FOR i := 1 TO size DO
    WITH type = NARROW(x.pendingTypes.remlo(), Type_t) DO
      IF debug_types THEN
        x.comment("DeclareTypes_FlushOnce try:" & Type_Fmt (type));
      END;
      IF type.IsDefined() THEN
        (* nothing *)
        IF debug_types THEN
          x.comment("DeclareTypes_FlushOnce IsDefined:" & Type_Fmt (type));
        END;
      ELSIF type.CanBeDefined(x) THEN
        IF debug_types THEN
          x.comment("DeclareTypes_FlushOnce CanBeDefined:" & Type_Fmt (type));
        END;
        type.Define(x);
        result := TRUE;
      ELSE
        IF debug_types THEN
          x.comment("DeclareTypes_FlushOnce pending:" & Type_Fmt (type));
        END;
        x.pendingTypes.addhi(type);
      END;
    END;
  END;
  RETURN result;
END DeclareTypes_FlushOnce;

PROCEDURE DeclareTypes(multipass: Multipass_t): BOOLEAN =
VAR x := multipass.self;
    self := NEW(DeclareTypes_t, self := x);
    index := 0;
    result := TRUE;
BEGIN
    x.comment("begin: DeclareTypes");
    DeclareBuiltinTypes(x); (* This must be before replay. *)
    multipass.Replay(self, index);

    WHILE DeclareTypes_FlushOnce (x) DO
    END;

    IF x.pendingTypes.size() > 0 THEN
      Err (x, "DeclareTypes not progressing");
      result := FALSE;
    END;

    x.comment("end: DeclareTypes");
    RETURN result;
END DeclareTypes;

PROCEDURE declare_record(self: DeclareTypes_t; typeid: TypeUID; bit_size: BitSize; field_count: INTEGER) =
VAR record: Record_t := NIL;
    x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_record typeid:" & TypeIDToText(typeid)
            & " bit_size:" & IntToDec(bit_size)
            & " field_count:" & IntToDec(field_count));
    ELSIF debug THEN
        x.comment("declare_record");
    END;
    IF typeid = -1 THEN
        RETURN;
    END;
    record := NEW(Record_t,
                  class := "Record_t",
                  self := x,
                  hash_text := TypeIDToText (typeid),
                  typeid := typeid,
                  bit_size := bit_size,
                  fields := NEW (RefSeq.T).init(field_count));
    self.comment ("new record " & Type_Fmt (record));
    self.previous_field := NIL;
    self.field_count := field_count;
    self.field_index := 0;
    IF field_count = 0 THEN
        Type_Init(x, record);
        self.record := NIL;
    ELSE
        self.record := record;
    END;
END declare_record;

PROCEDURE declare_field(self: DeclareTypes_t; name: Name; bit_offset: BitOffset; bit_size: BitSize; typeid: TypeUID; <*UNUSED*>typename: Name) =
VAR field: Field_t := NIL;
    previous_field := self.previous_field;
    x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_field " & NameT(name)
            & " bit_size:" & IntToDec(bit_size)
            & " bit_offset:" & IntToDec(bit_offset)
            & " typeid:" & TypeIDToText(typeid));
    ELSIF debug THEN
        x.comment("declare_field");
    END;
    IF self.field_index < 0 OR self.field_index >= self.field_count OR self.record = NIL THEN
        (* skip objects for now
        Err(x, "declare_field overflow");
        *)
        RETURN;
    END;

    ReplaceName(x, name);

    field := NEW(Field_t, bit_offset := bit_offset, bit_size := bit_size, typeid := typeid, name := name);
    self.record.fields.addhi(field);
    IF previous_field # NIL AND previous_field.bit_offset + previous_field.bit_size > bit_offset THEN
        Err(x, "declare_field: fields out of order");
        RETURN;
    END;
    INC(self.field_index);
    IF previous_field # NIL AND previous_field.bit_offset + previous_field.bit_size > bit_offset THEN
        Err(x, "declare_field: fields out of order");
        RETURN;
    END;
    previous_field := field;
    IF self.field_index = self.field_count THEN
        Type_Init(x, self.record);
        self.record := NIL;
        self.previous_field := NIL;
    END;
END declare_field;

PROCEDURE declare_set(self: DeclareTypes_t; typeid, domain_type: TypeUID; bit_size: BitSize; <*UNUSED*>domain_typename: Name) =
VAR x := self.self;
    integers := ARRAY [0..3] OF Target.Int_type { Target.Word8,
                                                  Target.Word16,
                                                  Target.Word32,
                                                  Target.Word64 };
BEGIN
    IF debug_verbose THEN
        x.comment("declare_set typeid:" & TypeIDToText(typeid)
            & " domain_type:" & TypeIDToText(domain_type)
            & " bit_size:" & IntToDec(bit_size));
    ELSIF debug THEN
        x.comment("declare_set");
    END;

    (* Fit in a single integer or array of integers
     * or single integer of any size.
     * Array of any size integer would also make sense.
     *)
    IF bit_size = Target.Integer.size THEN
        x.Type_Init(NEW(Integer_t, class := "Integer_t", self := x, cgtype := Target.Integer.cg_type, typeid := typeid));
    ELSIF bit_size > Target.Integer.size THEN
        <* ASSERT (bit_size MOD Target.Integer.size) = 0 *>
        self.declare_array(typeid, UID_WORD, UID_WORD, bit_size);
    ELSE
      (* Find smallest integer type that is larger than or equal in size.
       *)
      FOR i := FIRST(integers) TO LAST(integers) DO
        IF bit_size <= integers[i].size THEN
          x.Type_Init(NEW(Integer_t, class := "Integer_t", self := x, cgtype := integers[i].cg_type, typeid := typeid));
          RETURN;
        END;
      END;
      Err(x, "declare_set not representable as single any size integer or array of integers");
    END;

END declare_set;

PROCEDURE SubrangeIsSigned(READONLY min, max: Target.Int): BOOLEAN =
(* slightly strange logic -- see m3front/src/types/SubrangeType *)
BEGIN
    RETURN TInt.LT(min, TInt.Zero) OR TInt.LT(max, TInt.Zero);
END SubrangeIsSigned;

PROCEDURE SubrangeCGType(READONLY min, max: Target.Int; bit_size: BitSize): CGType =
(* slightly strange logic -- see m3front/src/types/SubrangeType
   m3front should pass us down cgtype directly, and not
   bother with bit_size, domain *)
BEGIN
    RETURN SignedAndBitsToCGType[SubrangeIsSigned(min, max)][bit_size];
END SubrangeCGType;

<*NOWARN*>PROCEDURE declare_subrange(self: DeclareTypes_t; typeid, domain_typeid: TypeUID; READONLY min, max: Target.Int; bit_size: BitSize; domain_typename: Name) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_subrange typeid:" & TypeIDToText(typeid)
            & " domain_type:" & TypeIDToText(domain_typeid)
            & " min:" & TInt.ToText(min)
            & " max:" & TInt.ToText(max)
            & " bit_size:" & IntToDec(bit_size));
    ELSIF debug THEN
        x.comment("declare_subrange");
    END;

    <* ASSERT bit_size = 8 OR bit_size = 16 OR bit_size = 32 OR bit_size = 64 *>
    <* ASSERT typeid # domain_typeid *>
    x.Type_Init(NEW (Subrange_t,
        class := "Subrange_t",
        self := x,
        min := min,
        max := max,
        typeid := typeid,
        domain_typeid := domain_typeid,
        bit_size := bit_size,
        cgtype := SubrangeCGType(min, max, bit_size)),
        (* Subranges have colliding typeids. m3front bug?
         * For example:
         * libm3\Formatter.m3:
         *    Int   = REF INTEGER;
         *    ints: ARRAY [-256..256] OF Int;
         *    declare_subrange typeid:T69A2A904 domain_type:T195C2A74 min:-256 max:256 bit_size:16 */
         * libm3\Sx.m3
         *    MinBoxedInt   = -100;
         *    MaxBoxedInt   = 100;
         *    BoxedInts  := ARRAY [MinBoxedInt .. MaxBoxedInt] OF REF INTEGER {NIL, ..};
         *    declare_subrange typeid:T69A2A904 domain_type:T195C2A74 min:-100 max:100 bit_size:8 */
         *
         * Partial workaround it here by appending the size to the type text.
         * We could further workaround by deferring the typedef until use, as in this
         * case, neither type is used. Just defined.
         *)
        (*type_text_tail*) "_" & IntToDec(bit_size));
END declare_subrange;

PROCEDURE declare_pointer_no_trace (x: T; typeid, target: TypeUID; target_typename: Name; brand: TEXT := NIL; traced: BOOLEAN := FALSE) =
VAR type: Pointer_t := NIL;
BEGIN
  type := NEW (Pointer_t,
               class := "Pointer_t",
               self := x,
               typeid := typeid,
               refers_to_typeid := target,
               refers_to_type := declare_typename_no_replace (x, target, target_typename),
               brand := brand,
               target_typename := NameT (target_typename),
               traced := traced);

  x.Type_Init(type);

END declare_pointer_no_trace;

PROCEDURE declare_pointer (self: DeclareTypes_t; typeid, target: TypeUID; brand: TEXT; traced: BOOLEAN; target_typename: Name) =
VAR x := self.self;
BEGIN
  IF typeid = target OR debug_verbose THEN
    debug_comment := TRUE; (* for typeid = target case *)
    x.comment("declare_pointer typeid:" & TypeIDToText(typeid)
              & " target:" & TypeIDToText(target)
              & " brand:" & TextOrNIL(brand)
              & " traced:" & BoolToText[traced]
              & " target_typename:" & TextOrNil (NameT (target_typename)));
  ELSIF debug THEN
    x.comment("declare_pointer");
  END;
  ReplaceName (x, target_typename);
  declare_pointer_no_trace (x, typeid, target, target_typename, brand, traced);
END declare_pointer;

PROCEDURE declare_indirect (self: DeclareTypes_t; typeid, target: TypeUID; target_typename: Name) =
VAR x := self.self;
BEGIN
  IF typeid = target OR debug_verbose THEN
    debug_comment := TRUE; (* for typeid = target case *)
    x.comment("declare_indirect typeid:", TypeIDToText(typeid),
              " target:" & TypeIDToText(target),
              " target_typename:" & TextOrNil(NameT(target_typename)));
  ELSIF debug THEN
    x.comment("declare_indirect");
  END;
  ReplaceName (x, target_typename);
  declare_pointer_no_trace (x, typeid, target, target_typename);
END declare_indirect;

PROCEDURE CallingConventionToText(callingConvention: CallingConvention): TEXT =
BEGIN
  IF callingConvention = NIL THEN RETURN "<NIL>" END;
  (* Return underlying __stdcall and __cdecl instead of aliases like WINAPI.
   * RETURN callingConvention.name;
   *)
  RETURN Target.ConventionFromID(callingConvention.m3cg_id).name;
END CallingConventionToText;

PROCEDURE declare_proctype (self: DeclareTypes_t; typeid: TypeUID; param_count: INTEGER; result: TypeUID; raise_count: INTEGER; callingConvention: CallingConvention; result_typename: Name) =
VAR x := self.self;
BEGIN
  IF debug_verbose THEN
    x.comment ("declare_proctype typeid:" & TypeIDToText (typeid)
      & " param_count:" & IntToDec (param_count)
      & " result:" & TypeIDToText (result)
      & " raise_count:" & IntToDec (raise_count)
      & " callingConvention:" & CallingConventionToText (callingConvention)
      & " result_typename:" & TextOrNil (NameT (result_typename)));
  ELSIF debug THEN
    x.comment("declare_proctype");
  END;
  ReplaceName (x, result_typename);
  self.procType := NEW (ProcType_t,
                        class := "ProcType_t",
                        self := x,
                        cgtype := Target.Address.cg_type,
                        index := 1,
                        callingConvention := callingConvention,
                        types := NEW (REF ARRAY OF Type_t, param_count + 1),    (* +1 because first is return type *)
                        typenames := NEW (REF ARRAY OF Name, param_count + 1),  (* +1 because first is return type *)
                        typeids := NEW (REF ARRAY OF TypeUID, param_count + 1), (* +1 because first is return type *)
                        typeid := typeid);
  self.procType.typeids [0] := result;
  self.procType.typenames [0] := result_typename;
  x.Type_Init(self.procType);
END declare_proctype;

PROCEDURE declare_formal (self: DeclareTypes_t; name: Name; typeid: TypeUID; typename: Name) =
VAR x := self.self;
    procType := self.procType;
BEGIN
  IF debug_verbose THEN
    x.comment ("declare_formal name:", NameT (name),
               " typeid:" & TypeIDToText (typeid),
               " typename:" & TextOrNil (NameT (typename)));
  ELSIF debug THEN
    x.comment ("declare_formal");
  END;

  ReplaceName (x, typename);
  procType.types [procType.index] := declare_typename_no_replace (x, typeid, typename);
  procType.typeids [procType.index] := typeid;
  procType.typenames [procType.index] := typename;
  INC (procType.index);
  IF procType.index = NUMBER (procType.types^) THEN
    self.procType := NIL;
  END;
END declare_formal;

PROCEDURE declare_raises(self: DeclareTypes_t; name: Name) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_raises name:", NameT(name));
    ELSIF debug THEN
        x.comment("declare_raises");
    END
    (* SuppressLineDirective(self, -1, "declare_raises"); *)
END declare_raises;

(* TODO check that objects are really described correctly; I think they are not,
 * in that base type layout is not always known at compile-time.
 *)
PROCEDURE declare_object(self: DeclareTypes_t; typeid, super: TypeUID; brand: TEXT; traced: BOOLEAN; field_count, method_count: INTEGER; field_size: BitSize; field_offset, method_offset : INTEGER; <*UNUSED*>super_typename: Name) =
VAR record: Record_t := NIL;
    x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_object typeid:" & TypeIDToText(typeid)
            & " super:" & TypeIDToText(super)
            & " brand:" & TextOrNIL(brand)
            & " traced:" & BoolToText[traced]
            & " field_count:" & IntToDec(field_count)
            & " method_count:" & IntToDec(method_count)
            & " field_offset:" & IntToDec(field_offset)
            & " method_offset:" & IntToDec(method_offset)
            & " field_size:" & IntToDec(field_size));
    ELSIF debug THEN
        x.comment("declare_object");
    END;
    (* SuppressLineDirective(self, field_count + method_count, "declare_object field_count + method_count"); *)

    record := NEW(Record_t,
                  class := "Record_t",
                  self := x,
                  text := TypeIDToText(typeid) & "_fields",
                  typeid := -1,
                  bit_size := field_size,
                  fields := NEW(RefSeq.T).init(field_count));
    self.comment ("new record " & Type_Fmt (record));
    self.previous_field := NIL;
    self.field_count := field_count;
    self.field_index := 0;
    IF field_count = 0 THEN
        Type_Init(x, record);
        self.record := NIL;
    ELSE
        self.record := record;
    END;
    x.Type_Init(
        NEW(Pointer_t,
            class := "Pointer_t",
            self := x,
            typeid := typeid,
            refers_to_type := record,
            refers_to_typeid := -1,
            brand := brand,
            traced := traced));
END declare_object;

PROCEDURE declare_method(self: DeclareTypes_t; name: Name; signature: TypeUID) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_method name:", NameT(name),
            " signature:", TypeIDToText(signature));
    ELSIF debug THEN
        x.comment("declare_method");
    END;
    SuppressLineDirective(x, -1, "declare_method");
END declare_method;

PROCEDURE declare_opaque(self: DeclareTypes_t; typeid, super: TypeUID) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_opaque typeid:", TypeIDToText(typeid),
            " super:", TypeIDToText(super));
    ELSIF debug THEN
        x.comment("declare_opaque");
    END;
    (* TODO Stronger types *)
    x.Type_Init(NEW(AddressType_t, class := "AddressType_t", self := x, cgtype := Target.Address.cg_type, typeid := typeid)); (* TODO? *)
END declare_opaque;

PROCEDURE reveal_opaque(self: DeclareTypes_t; lhs, rhs: TypeUID) =<*NOWARN*>
(* VAR x := self.self; *)
BEGIN
    (* m3front does not always reveal_opaque in the same order,
     * damaging ability to diff output. So do not output the comment.
     * This needs further attention.
     *
     * IF debug_verbose THEN
     *  x.comment("reveal_opaque lhs:", TypeIDToText(lhs),
     *      " rhs:" & TypeIDToText(rhs));
     * ELSIF debug THEN
     *  x.comment("reveal_opaque");
     * END;
     *)
END reveal_opaque;

PROCEDURE declare_exception(self: DeclareTypes_t; name: Name; arg_type: TypeUID; raise_proc: BOOLEAN; base: M3CG.Var; offset: INTEGER) =
VAR x := self.self;
BEGIN
    IF debug_verbose THEN
        x.comment("declare_exception name:" & NameT(name)
            & " arg_type:" & TypeIDToText(arg_type)
            & " raise_proc:" & BoolToText[raise_proc]
            & " base:" & VarNameT(base)
            & " offset:" & IntToDec(offset));
    ELSIF debug THEN
        x.comment("declare_exception");
    END;
END declare_exception;

PROCEDURE include_setjmp_h(self: T) =
(* Upon importing setjmp, include setjmp.h
 *
 * setjmp and maybe jmp_buf, longjmp must be properly declared.
 * For example Visual C++ has an intrinsic setjmp with a
 * compiler-produced second parameter that is only passed
 * if you include setjmp.h, and without it, longjmp crashes.
 *
 * Avoid including setjmp.h unless needed, to speed up compilation.
 *
 * On 64-bit MinGW, setjmp (env) is _setjmp (env, <this frame>), and longjmp
 * then has Windows unwind the stack to that frame.  A bug in gcc's unwind
 * data can make that crash.  Given 0 for the frame, longjmp just restores the
 * registers and jumps, as on other targets; Modula-3 runs FINALLY clauses
 * itself.
 *
 * In future, replace exception handling with optimized C++.
 * _setjmp sort of does not work in Solaris. The headers
 * put it in std:: for C++.
 *)
BEGIN
  (* This is messy. See CsetjmpC.c. *)
  IF NOT self.done_include_setjmp_h THEN
    print(self,
        "#include <setjmp.h>\n" &
        "#if defined(__MINGW32__) && defined(__x86_64__)\n" &
        "#define m3_setjmp(env) (_setjmp((env), 0))\n" & (* see above *)
        "#elif defined(_WIN32) || defined(__CYGWIN__) || defined(__MINGW__)\n" &
        "#define m3_setjmp(env) (setjmp(env))\n" &
        "#elif defined(__sun) || defined(__DJGPP__)\n" &
        "#define m3_setjmp(env) (sigsetjmp((env), 0))\n" &
        "#else\n" &
        "#define m3_setjmp(env) (_setjmp(env))\n" &
        "#endif\n");
    self.done_include_setjmp_h := TRUE;
  END;
END include_setjmp_h;

(*--------------------------------------------------------- runtime hooks ---*)

PROCEDURE set_runtime_proc(multipass: Multipass_t; name: Name; <*UNUSED*>p: M3CG.Proc) =
VAR self := multipass.self;
BEGIN
    IF debug_verbose THEN
        self.comment("set_runtime_proc name:", NameT(name));
    ELSIF debug THEN
        self.comment("set_runtime_proc");
    END
END set_runtime_proc;

(*------------------------------------------------- variable declarations ---*)

PROCEDURE import_global (declareTypes: DeclareTypes_t; name: Name; byte_size: ByteSize; alignment: Alignment; cgtype: CGType; typeid: TypeUID; typename: Name): M3CG.Var =
(* In this earlier pass, only produce the Typename_t, to be resolved before later use. *)
VAR self := declareTypes.self;
BEGIN
  IF typename # 0 AND typename = self.const_INTEGER AND typeid = 0 THEN
    typeid := UID_INTEGER; (* hack *)
  END;
  IF debug_verbose THEN
    self.comment ("import_global name:" & TextOrNIL (NameT (name))
                        & " byte_size:" & IntToDec (byte_size)
                        & " alignment:" & IntToDec (alignment)
                        &    " cgtype:" & cgtypeToText [cgtype]
                        &    " typeid:" & TypeIDToText(typeid)
                        &  " typename:" & TextOrNil (NameT (typename)));
  ELSIF debug THEN
    self.comment("import_global");
  END;
  <* ASSERT (byte_size MOD alignment) = 0 *>
  declare_typename_internal (self, typeid, typename); (* TODO change to declare_typename_no_replace? *)

  (* Multipass optionally remembers/reuses refs across passes. NIL means
   * the Var is unused through this pass, produced in a later one. *)
  RETURN NIL;
END import_global;

PROCEDURE Imports_import_global (imports: Imports_t; name: Name; byte_size: ByteSize; alignment: Alignment; cgtype: CGType; typeid: TypeUID; typename: Name): M3CG.Var =
VAR self := imports.self;
    var := NEW (Var_t, self := self, cgtype := cgtype, typeid := typeid, name := name, imported := TRUE).Init();
BEGIN
  <* ASSERT (byte_size MOD alignment) = 0 *>
  <* ASSERT NOT self.in_proc *>
  IF typename # M3ID.NoID THEN
    print (self, "extern " & NameT (typename) & " " & NameT (var.name) & ";\n");
  ELSE
    print (self, "extern " & cgtypeToText [cgtype] & " " & NameT (var.name) & ";\n");
  END;
  RETURN var;
END Imports_import_global;

PROCEDURE Locals_declare_segment(self: Locals_t; name: Name; typeid: TypeUID; const: BOOLEAN): M3CG.Var =
BEGIN
    RETURN declare_segment(self.self, name, typeid, const);
END Locals_declare_segment;

PROCEDURE declare_segment(self: T; name: Name; typeid: TypeUID; const: BOOLEAN): M3CG.Var =
(* A segment is a block of memory: without cgtype := Struct, it would be
   Word8 by default, and load would read a one-byte value at offset 0 as
   the whole segment (p109). *)
VAR var := NEW (Var_t, self := self, cgtype := CGType.Struct, name := name, typeid := typeid, const := const).Init();
    fixed_name := var.name;
    text: TEXT := NIL;
    length := 0;
BEGIN
    self.comment("declare_segment name:" & TextOrNIL(NameT(name))
        & " typeid:" & TypeIDToText(typeid)
        & " const:" & BoolToText[const]);

    (* TODO clean this up and/or document it *)
    IF name # 0 THEN
        text := NameT(name);
        length := Text.Length(text);
        IF length > 2 THEN
            <* ASSERT Text.GetChar(text, 0) # '_' *>
            <* ASSERT Text.GetChar(text, 1) = '_' OR Text.GetChar(text, 2) = '_' *>
            text := Text.Sub(text, 2);
            WHILE Text.GetChar(text, 0) = '_' DO
                text := Text.Sub(text, 1);
            END;
            self.unit_name := text;
        END;
    END;
    text := NameT(fixed_name);
    print(self, "/*declare_segment*/struct " & text & "_t;\n");
    print(self, "/*declare_segment*/typedef struct " & text & "_t " & text & "_t;\n");
    RETURN var;
  END declare_segment;

PROCEDURE Segments_bind_segment(
    segments: Segments_t;
    v: M3CG.Var;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    exported: BOOLEAN;
    inited: BOOLEAN) =
VAR self := segments.self;
    var := NARROW(v, Var_t);
BEGIN
    IF debug_verbose THEN
        self.comment("bind_segment var:" & Var_Name(var)
            & " byte_size:" & IntToDec(byte_size)
            & " cgtype:" & cgtypeToText[cgtype]
            & " exported:" & BoolToText[exported]
            & " inited:" & BoolToText[inited]);
    ELSIF debug THEN
        self.comment("bind_segment");
    END;

    <* ASSERT (byte_size MOD alignment) = 0 *>
    var.byte_size := byte_size;
END Segments_bind_segment;

PROCEDURE Segments_declare_global(
    segments: Segments_t;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    exported: BOOLEAN;
    inited: BOOLEAN;
    typename: Name): M3CG.Var =
VAR self := segments.self;
BEGIN
    IF debug_verbose THEN
        self.comment("declare_global name:" & TextOrNIL(NameT(name))
            & " byte_size:" & IntToDec(byte_size)
            & " cgtype:" & cgtypeToText[cgtype]
            & " typeid:" & TypeIDToText(typeid)
            & " exported:" & BoolToText[exported]
            & " inited:" & BoolToText[inited]);
    ELSIF debug THEN
        self.comment("declare_global");
    END;
    ReplaceName (self, name);
    ReplaceName (self, typename);
    RETURN DeclareGlobal(self, name, byte_size, alignment, cgtype, typeid, exported, inited, FALSE, typename);
END Segments_declare_global;

PROCEDURE declare_constant(
    self: T;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    exported: BOOLEAN;
    inited: BOOLEAN;
    typename: Name): M3CG.Var =
BEGIN
    IF debug_verbose THEN
        self.comment("declare_global name:" & NameT(name)
            & " byte_size:" & IntToDec(byte_size)
            & " cgtype:" & cgtypeToText[cgtype]
            & " typeid:" & TypeIDToText(typeid)
            & " exported:" & BoolToText[exported]
            & " inited:" & BoolToText[inited]);
    ELSIF debug THEN
        self.comment("declare_constant");
    END;
    ReplaceName (self, name);
    ReplaceName (self, typename);
    RETURN DeclareGlobal(self, name, byte_size, alignment, cgtype, typeid, exported, inited, TRUE, typename);
END declare_constant;

PROCEDURE Segments_declare_constant(
    self: Segments_t;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    exported: BOOLEAN;
    inited: BOOLEAN;
    typename: Name): M3CG.Var =
BEGIN
    RETURN declare_constant(self.self, name, byte_size, alignment, cgtype, typeid, exported, inited, typename);
END Segments_declare_constant;

PROCEDURE DeclareGlobal(
    self: T;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    exported: BOOLEAN;
    inited: BOOLEAN;
    const: BOOLEAN;
    <*UNUSED*>typename: Name): M3CG.Var =
CONST DeclTag = ARRAY BOOLEAN OF TEXT { "declare_global", "declare_constant" };
VAR var := NEW(Var_t,
        self := self,
        cgtype := cgtype,
        name := name,
        const := const,
        typeid := typeid,
        (*inited := inited, TODO?
        alignment := alignment, TODO? *)
        exported := exported,
        global := TRUE,
        proc := self.current_proc,
        byte_size := byte_size).Init();
BEGIN
    self.comment(DeclTag [const]);
    <* ASSERT (byte_size MOD alignment) = 0 *>
    IF inited THEN
        (* Its initializer follows (begin_init .. end_init, as for -Z's
           coverage table), and end_init defines it, with a struct of its
           own, as it does a segment.  A declaration here as well would
           define it twice, with two types, which C++ refuses.  Name the
           struct now, as declare_segment does. *)
        WITH text = NameT(var.name) DO
            print(self, "/*declare_global*/struct " & text & "_t;\n");
            print(self, "/*declare_global*/typedef struct " & text & "_t " & text & "_t;\n");
        END;
    ELSE
        print(self, var.Declare() & ";\n");
    END;
    RETURN var;
END DeclareGlobal;

(* pass: MarkUsed
 *
 * frontend creates unreferenced labels, that gcc -Wall complains about;
 * the point of this pass is to mark which labels are actually used,
 * so that later set_label ignores unused labels
 *
 * frontend creates unreferenced variables, that gcc -Wall complains about;
 * the point of this pass is to mark which variables are actually used,
 * so that later code ignores unused variables
 *
 * pass: ReadBeforeWrite, merged with MarkUsed
 *
 * Some variables are read before they are written.
 * This is not as bad as it sounds. It is related to bitfields.
 * Entire variable is read, bits inserted, and then later
 * only those bits are read. So at the bit level, there
 * is no use of uninitialized data.
 *
 * For now, we initialize such variables to avoid warning/error
 * from C++ compiler.
 *
 * In future we should model Modula3 bitfields as C++ bitfields.
 *
 * i.e.
 * prior:
 *   const unsigned width = 20;
 *   const unsigned offset = 0;
 *   unsigned foo;
 *   foo = insert(other, foo, width, offset);
 *   extract(foo, width, offset)
 *
 * currently:
 *   unsigned foo={0}; //workaround
 *   foo = insert(other, foo, width, offset); //same
 *   extract(foo, width, offset) // same
 *
 * later:
 *   struct {
 *     unsigned value:width;
 *   } foo;
 *
 *   foo.value = other;
 *   foo;
 *
 * TODO: Doing this only for packed types would make sense but did not work.
 * This knowingly imagines the IR runs in order, without branches around.
 *)
PROCEDURE MarkUsed_var(var: Var_t) =
BEGIN
    var.used := TRUE;
    IF NOT var.store THEN
      var.loadBeforeStore := TRUE;
    END;
END MarkUsed_var;

PROCEDURE MarkUsed_load(
    <*UNUSED*>self: MarkUsed_t;
    var: M3CG.Var;
    <*UNUSED*>offset: ByteOffset;
    <*UNUSED*>mtype: MType;
    <*UNUSED*>ztype: ZType) =
BEGIN
    MarkUsed_var(var);
END MarkUsed_load;

PROCEDURE MarkUsed_load_address(
    <*UNUSED*>self: MarkUsed_t;
    var: M3CG.Var;
    <*UNUSED*>offset: ByteOffset) =
BEGIN
    (* LoadAddress is ambiguous as to if heading for load or a store.
     * We unfortunately conservatively assume load.
     * TODO: IR should have load_address_for_store and load_address_for_load.
     * though really loadBeforeStore should be removed.
     *)
    MarkUsed_var(var);
END MarkUsed_load_address;

PROCEDURE MarkUsed_store(
    <*UNUSED*>self: MarkUsed_t;
    v: M3CG.Var;
    <*UNUSED*>offset: ByteOffset;
    <*UNUSED*>ztype: ZType;
    <*UNUSED*>mtype: MType) =
VAR var := NARROW(v, Var_t);
BEGIN
    var.store := TRUE;
    MarkUsed_var(var);
END MarkUsed_store;

TYPE CountUsedLabels_t = M3CG_DoNothing.T OBJECT
    count := 0;
OVERRIDES
    case_jump := CountUsedLabels_case_jump;
END;

TYPE MarkUsed_t = M3CG_DoNothing.T OBJECT
    self: T;
    labels: REF ARRAY OF Label := NIL;
    index := 0;
    labels_min := LAST(Label);
    labels_max := FIRST(Label);
OVERRIDES
    jump := MarkUsed_label;
    if_true := MarkUsed_if_true;
    if_false := MarkUsed_if_true;
    if_compare := MarkUsed_if_compare;
    case_jump := MarkUsed_case_jump;
    invoke_direct := MarkUsed_invoke_direct;
    invoke_indirect := MarkUsed_invoke_indirect;
    load := MarkUsed_load;
    load_address := MarkUsed_load_address;
    store := MarkUsed_store;

    (* procedures *)
    init_proc := MarkUsed_init_proc;
    start_call_direct := MarkUsed_start_call_direct;
    load_procedure := MarkUsed_load_procedure;
END;

PROCEDURE MarkUsed_label(self: MarkUsed_t; label: Label) =
BEGIN
    self.labels_min := MIN(self.labels_min, label);
    self.labels_max := MAX(self.labels_max, label);
    self.labels[self.index] := label;
    INC(self.index);
END MarkUsed_label;

PROCEDURE MarkUsed_if_true(self: MarkUsed_t; <*UNUSED*>itype: IType; label: Label; <*UNUSED*>frequency: Frequency) =
BEGIN
    MarkUsed_label(self, label);
END MarkUsed_if_true;

PROCEDURE MarkUsed_if_compare(
    self: MarkUsed_t;
    <*UNUSED*>ztype: ZType;
    <*UNUSED*>op: CompareOp;
    label: Label;
    <*UNUSED*>frequency: Frequency) =
BEGIN
    MarkUsed_label(self, label);
END MarkUsed_if_compare;

PROCEDURE MarkUsed_case_jump(self: MarkUsed_t; <*UNUSED*>itype: IType; READONLY labels: ARRAY OF Label) =
BEGIN
    FOR i := FIRST(labels) TO LAST(labels) DO
        MarkUsed_label(self, labels[i]);
    END;
END MarkUsed_case_jump;

<*NOWARN*>PROCEDURE MarkUsed_invoke_direct(self: MarkUsed_t; <*UNUSED*>proc: M3CG.Proc; <*UNUSED*>type: CGType; <*UNUSED*>next: Label; handler: Label) =
BEGIN
    MarkUsed_label(self, handler);
END MarkUsed_invoke_direct;

<*NOWARN*>PROCEDURE MarkUsed_invoke_indirect(self: MarkUsed_t; <*UNUSED*>type: CGType; <*UNUSED*>cc: CallingConvention; <*UNUSED*>next: Label; handler: Label) =
BEGIN
    MarkUsed_label(self, handler);
END MarkUsed_invoke_indirect;

PROCEDURE CountUsedLabels_case_jump(self: CountUsedLabels_t; <*UNUSED*>itype: IType; READONLY labels: ARRAY OF Label) =
BEGIN
    INC(self.count, NUMBER(labels));
END CountUsedLabels_case_jump;

PROCEDURE MarkUsed(self: Multipass_t) =
(* frontend creates unreferenced labels and variables
   that gcc -Wall complains about; find out which are used and mark them,
   so we can skip others later
   for procedures, I'd just like to suppress declaring unused imports
*)
TYPE Op = M3CG_Binary.Op;
CONST LabelOps = ARRAY OF Op{
    (* operands that goto a label -- marking the label as used
       Except for case_jump, invoke_direct, invoke_indirect, these ops use one label each.
       case_jump uses an array; invoke_direct and invoke_indirect each use two labels. *)
        Op.jump,
        Op.if_true,
        Op.if_false,
        Op.if_compare,
        Op.case_jump
    };
CONST VarProcOps = ARRAY OF Op{
    (* operands that use a variable -- marking the variable as used *)
        Op.load,
        Op.load_address,
        Op.store,

    (* operands that use procedures *)
        Op.start_call_direct,
        Op.load_procedure,
        Op.init_proc
    };
VAR x := self.self;
    pass := NEW(MarkUsed_t, self := x);
    count_pass := NEW(CountUsedLabels_t);
    index := 0;
BEGIN
    x.comment("begin: mark used");

    (* First estimate label count via op count.
       This is correct, except for case_jump.
    *)
    FOR i := FIRST(LabelOps) TO LAST(LabelOps) DO
        INC(pass.index, self.op_counts[LabelOps[i]]);
    END;
    (* Subtract off case_jump, and then count it accurately. *)
    DEC(pass.index, self.op_counts[Op.case_jump]);
    index := 0;
    self.Replay(count_pass, index, self.op_data[Op.case_jump]);
    INC(pass.index, count_pass.count);

    (* invoke_direct and invoke_indirect each use 2 labels (next and handler). *)
    INC(pass.index, 2 * self.op_counts[Op.invoke_direct]);
    INC(pass.index, 2 * self.op_counts[Op.invoke_indirect]);

    IF pass.index # 0 THEN
        pass.labels := NEW(REF ARRAY OF Label, pass.index);
        pass.index := 0;
        FOR i := FIRST(LabelOps) TO LAST(LabelOps) DO
            index := 0;
            self.Replay(pass, index, self.op_data[LabelOps[i]]);
        END;
        index := 0;
        self.Replay(pass, index, self.op_data[Op.invoke_direct]);
        index := 0;
        self.Replay(pass, index, self.op_data[Op.invoke_indirect]);
        x.labels := NEW(REF ARRAY OF BOOLEAN, pass.labels_max - pass.labels_min + 1);
        x.labels_min := pass.labels_min;
        x.labels_max := pass.labels_max;
        FOR i := FIRST(x.labels^) TO LAST(x.labels^) DO
            x.labels[i] := FALSE;
        END;
        FOR i := 0 TO pass.index - 1 DO
            x.labels[pass.labels[i] - pass.labels_min] := TRUE;
        END;
    END;

    index := 0;
    FOR i := FIRST(VarProcOps) TO LAST(VarProcOps) DO
        self.Replay(pass, index, self.op_data[VarProcOps[i]]);
    END;

   x.comment("end: mark used");
END MarkUsed;

(* pass: MarkOnce
 *
 * In a safe module a race may give a wrong value, and nothing worse
 * (docs/notes/memory-model.md), so a value that passed a check must be the
 * value that is then used.  But C lets a compiler load an ordinary variable
 * again instead of keeping the value it loaded, as gcc does for some
 * switch statements: the check and the use could then see different values.
 *
 * This pass finds the loads, from memory that another thread could write, of
 * a value that is tested, itself or in a computation, and used again; load
 * and load_indirect then use m3_once.  It walks the ops with the same stack
 * as the last pass does.  A variable of the frame counts as one value: it is
 * tested if it is tested anywhere, and holds all that is stored in it.
 *
 * What a record holds, or a parameter or a result, is not followed.
 *
 * After an error in the program the ops may leave values on the stack, or
 * take more than there are.  The error is reported, here it does not matter.
 *)
TYPE OnceItem_t = REF RECORD
    (* what a value on the stack, or in a variable, was computed from *)
    load := -1;                  (* the op_index of a load of shared memory *)
    var: Var_t := NIL;           (* a load of a variable of the frame *)
    frame := FALSE;              (* an address in the frame *)
    left, right: OnceItem_t := NIL;
END;

TYPE OnceTest_t = REF RECORD
    item: OnceItem_t;
    again: BOOLEAN;              (* the value is used after the test *)
    next: OnceTest_t;
END;

CONST Floats = SET OF CGType{CGType.Reel, CGType.LReel, CGType.XReel};

TYPE Once_t = M3CG_DoNothing.T OBJECT
    index := 0;
    stack: RefSeq.T;
    tests: OnceTest_t := NIL;
METHODS
    pops(n := 1) := Once_pops;
    push(item: OnceItem_t := NIL) := Once_push;
    combine(n: CARDINAL) := Once_combine;
    test(n: CARDINAL; again: BOOLEAN) := Once_test;
OVERRIDES
    if_true := Once_if_true;
    if_false := Once_if_true;
    if_compare := Once_if_compare;
    case_jump := Once_case_jump;
    exit_proc := Once_exit_proc;
    load := Once_load;
    load_address := Once_load_address;
    load_indirect := Once_load_indirect;
    store := Once_store;
    store_indirect := Once_store_indirect;
    load_nil := Once_load_nil;
    load_integer := Once_load_integer;
    load_float := Once_load_float;
    compare := Once_compare;
    add := Once_binary;
    subtract := Once_binary;
    multiply := Once_binary;
    divide := Once_divide;
    max := Once_max;
    min := Once_max;
    abs := Once_abs;
    div := Once_div;
    mod := Once_div;
    set_union := Once_set_union;
    set_difference := Once_set_union;
    set_intersection := Once_set_union;
    set_sym_difference := Once_set_union;
    set_member := Once_set_member;
    set_compare := Once_set_compare;
    set_range := Once_set_range;
    set_singleton := Once_set_singleton;
    and := Once_word;
    or := Once_word;
    xor := Once_word;
    shift := Once_word;
    shift_left := Once_word;
    shift_right := Once_word;
    rotate := Once_word;
    rotate_left := Once_word;
    rotate_right := Once_word;
    extract := Once_extract;
    extract_n := Once_extract_n;
    insert := Once_insert;
    insert_n := Once_insert_n;
    insert_mn := Once_insert_mn;
    swap := Once_swap;
    pop := Once_pop;
    copy_n := Once_copy_n;
    copy := Once_copy;
    zero_n := Once_zero_n;
    zero := Once_zero;
    check_nil := Once_check_nil;
    check_lo := Once_check_lo;
    check_hi := Once_check_lo;
    check_range := Once_check_range;
    check_index := Once_check_index;
    check_eq := Once_check_eq;
    index_address := Once_index_address;
    call_direct := Once_call_direct;
    call_indirect := Once_call_indirect;
    invoke_direct := Once_invoke_direct;
    invoke_indirect := Once_invoke_indirect;
    landing_pad := Once_landing_pad;
    pop_param := Once_pop_param;
    pop_struct := Once_pop_struct;
    pop_static_link := Once_pop_static_link;
    load_procedure := Once_load_procedure;
    load_static_link := Once_load_procedure;
    store_ordered := Once_store_ordered;
    load_ordered := Once_load_ordered;
    exchange := Once_exchange;
    compare_exchange := Once_compare_exchange;
    fetch_and_op := Once_fetch_and_op;
END;

PROCEDURE MarkOnce(self: Multipass_t) =
VAR x := self.self;
    pass := NEW(Once_t, stack := NEW(RefSeq.T).init());
    t: OnceTest_t;
BEGIN
    x.once := NEW(REF ARRAY OF BOOLEAN, NUMBER(self.data^));
    FOR i := FIRST(x.once^) TO LAST(x.once^) DO
        x.once[i] := FALSE;
    END;
    self.Replay(pass, pass.index);
    t := pass.tests;
    WHILE t # NIL DO
        OnceVisit(x, t.item, t.again);
        t := t.next;
    END;
END MarkOnce;

PROCEDURE OnceVisit(x: T; item: OnceItem_t; again: BOOLEAN) =
(* The value of item is tested; again: and it is used elsewhere too. *)
BEGIN
    WHILE item # NIL DO
        IF item.load >= 0 AND again THEN
            x.once[item.load] := TRUE;
        END;
        IF item.var # NIL THEN
            WITH a = again OR item.var.once_uses > 1 DO
                IF item.var.once_seen < ORD(a) THEN
                    item.var.once_seen := ORD(a);
                    OnceVisit(x, item.var.once_from, a);
                END;
            END;
        END;
        OnceVisit(x, item.left, again);
        item := item.right;
    END;
END OnceVisit;

PROCEDURE Once_get(self: Once_t; n := 0): OnceItem_t =
BEGIN
    IF n >= self.stack.size() THEN RETURN NIL END;
    RETURN self.stack.get(n);
END Once_get;

PROCEDURE Once_pops(self: Once_t; n := 1) =
BEGIN
    FOR i := 1 TO MIN(n, self.stack.size()) DO
        EVAL self.stack.remlo();
    END;
END Once_pops;

PROCEDURE Once_push(self: Once_t; item: OnceItem_t := NIL) =
BEGIN
    self.stack.addlo(item);
END Once_push;

PROCEDURE Once_combine(self: Once_t; n: CARDINAL) =
(* Replace the top n values by one computed from them. *)
VAR item := Once_get(self);
BEGIN
    self.pops();
    FOR i := 2 TO n DO
        IF item = NIL THEN
            item := Once_get(self);
        ELSIF Once_get(self) # NIL THEN
            item := NEW(OnceItem_t, left := Once_get(self), right := item);
        END;
        self.pops();
    END;
    self.push(item);
END Once_combine;

PROCEDURE Once_test(self: Once_t; n: CARDINAL; again: BOOLEAN) =
(* The value at depth n is tested. *)
BEGIN
    IF Once_get(self, n) # NIL THEN
        self.tests := NEW(OnceTest_t, item := Once_get(self, n), again := again, next := self.tests);
    END;
END Once_test;

PROCEDURE Once_if_true(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>label: Label; <*UNUSED*>frequency: Frequency) =
BEGIN
    self.test(0, FALSE);
    self.pops();
END Once_if_true;

PROCEDURE Once_if_compare(self: Once_t; type: ZType; <*UNUSED*>op: CompareOp; <*UNUSED*>label: Label; <*UNUSED*>frequency: Frequency) =
BEGIN
    Once_compare2(self, type);
    self.pops(2);
END Once_if_compare;

PROCEDURE Once_compare2(self: Once_t; type: ZType) =
(* Nothing checks a floating-point value before using it. *)
BEGIN
    IF NOT type IN Floats THEN
        self.test(0, FALSE);
        self.test(1, FALSE);
    END;
END Once_compare2;

PROCEDURE Once_case_jump(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>READONLY labels: ARRAY OF Label) =
(* The C compiler may test the value, and then use it to index a table. *)
BEGIN
    self.test(0, TRUE);
    self.pops();
END Once_case_jump;

PROCEDURE Once_exit_proc(self: Once_t; type: Type) =
BEGIN
    IF type # CGType.Void THEN
        self.pops();
    END;
END Once_exit_proc;

PROCEDURE Once_InFrame(var: Var_t): BOOLEAN =
BEGIN
    RETURN var.proc # NIL AND NOT var.global;
END Once_InFrame;

PROCEDURE Once_load(self: Once_t; v: M3CG.Var; <*UNUSED*>offset: ByteOffset; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType) =
VAR var := NARROW(v, Var_t);
BEGIN
    IF Once_InFrame(var) THEN
        INC(var.once_uses);
        self.push(NEW(OnceItem_t, var := var));
    ELSIF var.const THEN
        self.push();
    ELSE
        self.push(NEW(OnceItem_t, load := self.index));
    END;
END Once_load;

PROCEDURE Once_load_address(self: Once_t; v: M3CG.Var; <*UNUSED*>offset: ByteOffset) =
BEGIN
    IF Once_InFrame(v) THEN
        self.push(NEW(OnceItem_t, frame := TRUE));
    ELSE
        self.push();
    END;
END Once_load_address;

PROCEDURE Once_load_indirect(self: Once_t; <*UNUSED*>offset: ByteOffset; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType) =
VAR address := Once_get(self);
BEGIN
    self.pops();
    IF address # NIL AND address.frame THEN
        self.push();
    ELSE
        self.push(NEW(OnceItem_t, load := self.index));
    END;
END Once_load_indirect;

PROCEDURE Once_store(self: Once_t; v: M3CG.Var; <*UNUSED*>offset: ByteOffset; <*UNUSED*>ztype: ZType; <*UNUSED*>mtype: MType) =
VAR var := NARROW(v, Var_t);
    item := Once_get(self);
BEGIN
    IF item # NIL AND Once_InFrame(var) THEN
        IF var.once_from = NIL THEN
            var.once_from := item;
        ELSE
            var.once_from := NEW(OnceItem_t, left := item, right := var.once_from);
        END;
    END;
    self.pops();
END Once_store;

PROCEDURE Once_store_indirect(self: Once_t; <*UNUSED*>offset: ByteOffset; <*UNUSED*>ztype: ZType; <*UNUSED*>mtype: MType) =
BEGIN
    self.pops(2);
END Once_store_indirect;

PROCEDURE Once_load_nil(self: Once_t) =
BEGIN
    self.push();
END Once_load_nil;

PROCEDURE Once_load_integer(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>READONLY i: Target.Int) =
BEGIN
    self.push();
END Once_load_integer;

PROCEDURE Once_load_float(self: Once_t; <*UNUSED*>type: RType; <*UNUSED*>READONLY f: Target.Float) =
BEGIN
    self.push();
END Once_load_float;

PROCEDURE Once_compare(self: Once_t; ztype: ZType; <*UNUSED*>itype: IType; <*UNUSED*>op: CompareOp) =
BEGIN
    Once_compare2(self, ztype);
    self.pops(2);
    self.push();
END Once_compare;

PROCEDURE Once_binary(self: Once_t; <*UNUSED*>type: AType) =
BEGIN
    self.combine(2);
END Once_binary;

PROCEDURE Once_divide(self: Once_t; <*UNUSED*>type: RType) =
BEGIN
    self.combine(2);
END Once_divide;

PROCEDURE Once_word(self: Once_t; <*UNUSED*>type: IType) =
BEGIN
    self.combine(2);
END Once_word;

PROCEDURE Once_max(self: Once_t; type: ZType) =
(* The larger is found by a test, and then used. *)
BEGIN
    IF NOT type IN Floats THEN
        self.test(0, TRUE);
        self.test(1, TRUE);
    END;
    self.combine(2);
END Once_max;

PROCEDURE Once_abs(self: Once_t; type: AType) =
BEGIN
    IF NOT type IN Floats THEN
        self.test(0, TRUE);
    END;
END Once_abs;

PROCEDURE Once_div(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>a, b: Sign) =
BEGIN
    self.combine(2);
END Once_div;

PROCEDURE Once_set_union(self: Once_t; <*UNUSED*>byte_size: ByteSize) =
BEGIN
    self.pops(3);
END Once_set_union;

PROCEDURE Once_set_member(self: Once_t; <*UNUSED*>byte_size: ByteSize; <*UNUSED*>type: IType) =
BEGIN
    self.pops(2);
    self.push();
END Once_set_member;

PROCEDURE Once_set_compare(self: Once_t; <*UNUSED*>byte_size: ByteSize; <*UNUSED*>op: CompareOp; <*UNUSED*>type: IType) =
BEGIN
    self.pops(2);
    self.push();
END Once_set_compare;

PROCEDURE Once_set_range(self: Once_t; <*UNUSED*>byte_size: ByteSize; <*UNUSED*>type: IType) =
BEGIN
    self.pops(3);
END Once_set_range;

PROCEDURE Once_set_singleton(self: Once_t; <*UNUSED*>byte_size: ByteSize; <*UNUSED*>type: IType) =
BEGIN
    self.pops(2);
END Once_set_singleton;

PROCEDURE Once_extract(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>sign: BOOLEAN) =
BEGIN
    self.combine(3);
END Once_extract;

PROCEDURE Once_extract_n(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>sign: BOOLEAN; <*UNUSED*>n: CARDINAL) =
BEGIN
    self.combine(2);
END Once_extract_n;

PROCEDURE Once_insert(self: Once_t; <*UNUSED*>type: IType) =
BEGIN
    self.combine(4);
END Once_insert;

PROCEDURE Once_insert_n(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>n: CARDINAL) =
BEGIN
    self.combine(3);
END Once_insert_n;

PROCEDURE Once_insert_mn(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>m, n: CARDINAL) =
BEGIN
    self.combine(2);
END Once_insert_mn;

PROCEDURE Once_swap(self: Once_t; <*UNUSED*>a, b: Type) =
VAR s1 := Once_get(self, 1);
BEGIN
    IF self.stack.size() < 2 THEN RETURN END;
    self.stack.put(1, Once_get(self));
    self.stack.put(0, s1);
END Once_swap;

PROCEDURE Once_pop(self: Once_t; <*UNUSED*>type: Type) =
BEGIN
    self.pops();
END Once_pop;

PROCEDURE Once_pop_param(self: Once_t; <*UNUSED*>type: MType) =
BEGIN
    self.pops();
END Once_pop_param;

PROCEDURE Once_copy_n(self: Once_t; <*UNUSED*>itype: IType; <*UNUSED*>mtype: MType; <*UNUSED*>overlap: BOOLEAN) =
BEGIN
    self.pops(3);
END Once_copy_n;

PROCEDURE Once_copy(self: Once_t; <*UNUSED*>n: INTEGER; <*UNUSED*>mtype: MType; <*UNUSED*>overlap: BOOLEAN) =
BEGIN
    self.pops(2);
END Once_copy;

PROCEDURE Once_zero_n(self: Once_t; <*UNUSED*>itype: IType; <*UNUSED*>mtype: MType) =
BEGIN
    self.pops(2);
END Once_zero_n;

PROCEDURE Once_zero(self: Once_t; <*UNUSED*>n: INTEGER; <*UNUSED*>mtype: MType) =
BEGIN
    self.pops();
END Once_zero;

PROCEDURE Once_check_nil(self: Once_t; <*UNUSED*>code: RuntimeError) =
BEGIN
    self.test(0, TRUE);
END Once_check_nil;

PROCEDURE Once_check_lo(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>READONLY i: Target.Int; <*UNUSED*>code: RuntimeError) =
BEGIN
    self.test(0, TRUE);
END Once_check_lo;

PROCEDURE Once_check_range(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>READONLY a, b: Target.Int; <*UNUSED*>code: RuntimeError) =
BEGIN
    self.test(0, TRUE);
END Once_check_range;

PROCEDURE Once_check_index(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>code: RuntimeError) =
BEGIN
    self.test(0, FALSE);
    self.test(1, TRUE);
    self.pops();
END Once_check_index;

PROCEDURE Once_check_eq(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>code: RuntimeError) =
BEGIN
    self.test(0, FALSE);
    self.test(1, FALSE);
    self.pops(2);
END Once_check_eq;

PROCEDURE Once_index_address(self: Once_t; <*UNUSED*>type: IType; <*UNUSED*>size: INTEGER) =
VAR address := Once_get(self, 1);
BEGIN
    IF address # NIL AND address.frame THEN
        self.pops(); (* still an address in the frame *)
    ELSE
        self.combine(2);
    END;
END Once_index_address;

PROCEDURE Once_call_direct(self: Once_t; <*UNUSED*>p: M3CG.Proc; type: Type) =
BEGIN
    IF type # CGType.Void THEN
        self.push();
    END;
END Once_call_direct;

PROCEDURE Once_call_indirect(self: Once_t; type: Type; <*UNUSED*>cc: CallingConvention) =
BEGIN
    self.pops();
    IF type # CGType.Void THEN
        self.push();
    END;
END Once_call_indirect;

PROCEDURE Once_invoke_direct(self: Once_t; p: M3CG.Proc; type: Type; <*UNUSED*>next, handler: Label) =
BEGIN
    Once_call_direct(self, p, type);
END Once_invoke_direct;

PROCEDURE Once_invoke_indirect(self: Once_t; type: Type; cc: CallingConvention; <*UNUSED*>next, handler: Label) =
BEGIN
    Once_call_indirect(self, type, cc);
END Once_invoke_indirect;

PROCEDURE Once_landing_pad(self: Once_t; <*UNUSED*>type: ZType; <*UNUSED*>handler: Label; <*UNUSED*>READONLY catches: ARRAY OF TypeUID) =
BEGIN
    self.push();
END Once_landing_pad;

PROCEDURE Once_pop_struct(self: Once_t; <*UNUSED*>typeid: TypeUID; <*UNUSED*>byte_size: ByteSize; <*UNUSED*>alignment: Alignment) =
BEGIN
    self.pops();
END Once_pop_struct;

PROCEDURE Once_pop_static_link(self: Once_t) =
BEGIN
    self.pops();
END Once_pop_static_link;

PROCEDURE Once_load_procedure(self: Once_t; <*UNUSED*>p: M3CG.Proc) =
BEGIN
    self.push();
END Once_load_procedure;

(* The C compiler does not repeat an atomic operation. *)

PROCEDURE Once_store_ordered(self: Once_t; <*UNUSED*>ztype: ZType; <*UNUSED*>mtype: MType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    self.pops(2);
END Once_store_ordered;

PROCEDURE Once_load_ordered(self: Once_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    self.pops();
    self.push();
END Once_load_ordered;

PROCEDURE Once_exchange(self: Once_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    self.pops(2);
    self.push();
END Once_exchange;

PROCEDURE Once_compare_exchange(self: Once_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>r: IType; <*UNUSED*>success, failure: MemoryOrder) =
BEGIN
    self.pops(3);
    self.push();
END Once_compare_exchange;

PROCEDURE Once_fetch_and_op(self: Once_t; <*UNUSED*>atomic_op: AtomicOp; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    self.pops(2);
    self.push();
END Once_fetch_and_op;

(* endpass: MarkUsed *)

TYPE Segments_t = M3CG_DoNothing.T OBJECT
(* The goal of this pass is to build up segments/globals before they are used.
   Specifically, we used to do this:
       struct foo_t; typedef struct foo_t foo_t;
       [const] [static] foo_t foo; /* foo_t not yet defined */
       void F1(int);
       void F2(void) { F1(*(int*)(8 + &foo)); }
       struct foo_t { int a,b,c,d; };
       [const] [static] foo_t foo = { 1,2,3,4 };
    which is legal C but invalid C++.

    It is, I believe, sufficient to:
       struct foo_t { int a,b,c,d; };
       typedef struct foo_t foo_t;
       [const] [static] foo_t foo;
       void F1(int);
       void F2(void) { F1(*(int* )(8 + (char* )&foo)); } /* F1(foo.b); */
       [const] [static] foo_t foo = { 1,2,3,4 };

    However we now produce the clearly valid:
       struct foo_t { int a,b,c,d; };
       typedef struct foo_t foo_t;
       [const] [static] foo_t foo = { 1,2,3,4 };
       void F1(int);
       void F2(void) { F1(*(int*)(8 + (char*)&foo)); } /* F1(foo.b); */
*)
    self: T := NIL;
OVERRIDES
    bind_segment := Segments_bind_segment;
    begin_init := Segments_begin_init;
    end_init := Segments_end_init;
    init_int := Segments_init_int;
    init_proc := Segments_init_proc;
    init_label := Segments_init_label;
    init_var := Segments_init_var;
    init_offset := Segments_init_offset;
    init_chars := Segments_init_chars;
    init_float := Segments_init_float;
    declare_constant := Segments_declare_constant;
    declare_global := Segments_declare_global;
END;

PROCEDURE HelperFunctions(self: Multipass_t) =
(* We output several helper functions into the .c files.
   They are static.
   gcc -Wall complains about unused static functions.
   The goal of this pass is to discover exactly which
   functions we use and output only those.
*)
TYPE Op = M3CG_Binary.Op;
CONST Ops = ARRAY OF Op{
    (* These are operations that use helper functions. *)
        Op.div,
        Op.mod,
        Op.abs,
        Op.max,
        Op.min,
        Op.cvt_int,
        Op.set_compare,
        Op.shift,
        Op.shift_left,
        Op.shift_right,
        Op.rotate,
        Op.rotate_left,
        Op.rotate_right,
        Op.extract,
        Op.extract_n,
        Op.extract_mn,
        Op.insert,
        Op.insert_n,
        Op.insert_mn,
        Op.pop,
        Op.copy,
        Op.copy_n,
        Op.fence,
        Op.store_ordered,
        Op.load_ordered,
        Op.exchange,
        Op.compare_exchange,
        Op.fetch_and_op,
        Op.zero,
        Op.check_range,
        Op.xor,
        Op.compare,
        Op.if_compare,
        Op.if_true,
        Op.if_false
    };
CONST OpsThatCanFault = ARRAY OF Op{
        Op.abort,
        Op.check_nil,
        Op.check_lo,
        Op.check_hi,
        Op.check_range,
        Op.check_index,
        Op.check_eq
    };
TYPE T1 = RECORD op: Op; text: TEXT END;
CONST setData = ARRAY OF T1{
    T1{Op.set_union, "static void __stdcall m3_set_union(WORD_T n_words,WORD_T*c,WORD_T*b,WORD_T*a){WORD_T i=0;for(;i<n_words;++i)a[i]=b[i]|c[i];}"},
    T1{Op.set_difference, "static void __stdcall m3_set_difference(WORD_T n_words,WORD_T*c,WORD_T*b,WORD_T*a){WORD_T i=0;for(;i<n_words;++i)a[i]=b[i]&(~c[i]);}"},
    T1{Op.set_intersection, "static void __stdcall m3_set_intersection(WORD_T n_words,WORD_T*c,WORD_T*b,WORD_T*a){WORD_T i=0;for(;i<n_words;++i)a[i]=b[i]&c[i];}"},
    T1{Op.set_sym_difference, "static void __stdcall m3_set_sym_difference(WORD_T n_words,WORD_T*c,WORD_T*b,WORD_T*a){WORD_T i=0;for(;i<n_words;++i)a[i]=b[i]^c[i];}"},
    T1{Op.set_range,
          "#define M3_HIGH_BITS(a) ((~(WORD_T)0) << (a))\n"
        & "#define M3_LOW_BITS(a)  ((~(WORD_T)0) >> (SET_GRAIN - (a) - 1))\n"
        & "static void __stdcall m3_set_range(WORD_T b, WORD_T a, WORD_T* s)\n"
        & "{\n"
        & "  if (a > b) {\n"
        & "    /* no bits to set */\n"
        & "  } else {\n"
        & "    WORD_T i = 0;\n"
        & "    WORD_T const a_word = a / SET_GRAIN;\n"
        & "    WORD_T const b_word = b / SET_GRAIN;\n"
        & "    WORD_T const high_bits = M3_HIGH_BITS(a % SET_GRAIN);\n"
        & "    WORD_T const low_bits = M3_LOW_BITS(b % SET_GRAIN);\n"
        & "    if (a_word == b_word)\n"
        & "    {\n"
        & "      s[a_word] |= (high_bits & low_bits);\n"
        & "    }\n"
        & "    else\n"
        & "    {\n"
        & "      s[a_word] |= high_bits;\n"
        & "      for (i = a_word + 1; i < b_word; ++i)\n" (* could use memset here *)
        & "        s[i] = ~(WORD_T)0;\n"
        & "      s[b_word] |= low_bits;\n"
        & "    }\n"
        & "  }\n"
        & "}"
        },
    T1{Op.set_singleton, "static void __stdcall m3_set_singleton(WORD_T a,WORD_T*s){s[a/SET_GRAIN]|=(((WORD_T)1)<<(a%SET_GRAIN));}"},
    T1{Op.set_member, "static WORD_T __stdcall m3_set_member(WORD_T elt,WORD_T*set){return(set[elt/SET_GRAIN]&(((WORD_T)1)<<(elt%SET_GRAIN)))!=0;}"}
    };
VAR x := self.self;
    helperFunctions := NEW(HelperFunctions_t).Init(x);
    index := 0;
    setAny := FALSE;
BEGIN
    x.comment("begin: helper functions");

    IF self.op_counts[Op.set_compare] > 0 THEN
        print(x, "typedef WORD_T* SET;\n#define SET_GRAIN (sizeof(WORD_T) * 8)\n");
        setAny := TRUE;
    END;
    FOR i := FIRST(setData) TO LAST(setData) DO
        IF self.op_counts[setData[i].op] > 0 THEN
            IF NOT setAny THEN
                print(x, "typedef WORD_T* SET;\n#define SET_GRAIN (sizeof(WORD_T) * 8)\n"); (* in M3C.m3 and hand.c *)
                setAny := TRUE;
            END;
            ifndef(x, "m3set" & M3CG_Binary.OpText(setData[i].op), "//4");
            print(x, setData[i].text);
            endif(x);
        END;
    END;
    FOR i := FIRST(OpsThatCanFault) TO LAST(OpsThatCanFault) DO
        IF self.op_counts[OpsThatCanFault[i]] > 0 THEN
            no_return(x);
            x.report_fault_used := TRUE;
            EXIT;
        END;
    END;
    FOR i := FIRST(Ops) TO LAST(Ops) DO
        self.Replay(helperFunctions, index, self.op_data[Ops[i]]);
    END;
    x.comment("end: helper functions");
END HelperFunctions;

(* Helper functions are only output if needed, to avoid warnings about unused functions.
 * This pass determines which helper functions are needed and outputs them. *)
TYPE HelperFunctions_t = M3CG_DoNothing.T OBJECT
    self: T := NIL;
    data: RECORD
        pos, floor, ceil, atomics,
        set_le, set_lt, extract := FALSE;
        cvt_int := ARRAY ConvertOp OF BOOLEAN{FALSE, ..};
        shift, rotate, rotate_left, rotate_right, div, mod, min, max, abs,
        insert, sign_extend, pop, check_range, xor := SET OF CGType{};
        compare := ARRAY CompareOp OF SET OF CGType{ SET OF CGType{}, .. };
    END;
METHODS
    Init(outer: T): HelperFunctions_t := HelperFunctions_Init;
OVERRIDES
    div := HelperFunctions_div;
    mod := HelperFunctions_mod;
    abs := HelperFunctions_abs;
    max := HelperFunctions_max;
    min := HelperFunctions_min;
    cvt_int := HelperFunctions_cvt_int;
    set_compare := HelperFunctions_set_compare;
    shift := HelperFunctions_shift;
    rotate := HelperFunctions_rotate;
    rotate_left := HelperFunctions_rotate_left;
    rotate_right := HelperFunctions_rotate_right;
    extract := HelperFunctions_extract;
    extract_n := HelperFunctions_extract_n;
    extract_mn := HelperFunctions_extract_mn;
    insert := HelperFunctions_insert;
    insert_n := HelperFunctions_insert_n;
    insert_mn := HelperFunctions_insert_mn;
    pop := HelperFunctions_pop;
    fence := HelperFunctions_fence;
    store_ordered := HelperFunctions_store_ordered;
    load_ordered := HelperFunctions_load_ordered;
    exchange := HelperFunctions_exchange;
    compare_exchange := HelperFunctions_compare_exchange;
    fetch_and_op := HelperFunctions_fetch_and_op;
END;

PROCEDURE HelperFunctions_Init(self: HelperFunctions_t; outer: T): HelperFunctions_t =
BEGIN
    self.self := outer;
    RETURN self;
END HelperFunctions_Init;

PROCEDURE HelperFunctions_print_array(self: HelperFunctions_t; READONLY text: ARRAY OF TEXT) =
VAR x := self.self;
BEGIN
    IF NOT x.last_char_was_newline THEN
        print(x, "\n");
    END;
    FOR i := FIRST(text) TO LAST(text) DO
        IF text[i] # NIL THEN
            print(x, text[i]);
            print(x, "\n");
        END;
    END;
END HelperFunctions_print_array;

PROCEDURE HelperFunctions_helper_with_boolean_and_array(self: HelperFunctions_t; VAR already_printed: BOOLEAN; READONLY text: ARRAY OF TEXT) =
BEGIN
    IF NOT already_printed THEN
        HelperFunctions_print_array(self, text);
        already_printed := TRUE;
    END;
END HelperFunctions_helper_with_boolean_and_array;

PROCEDURE HelperFunctions_helper_with_boolean(self: HelperFunctions_t; VAR already_printed: BOOLEAN; text: TEXT) =
BEGIN
    HelperFunctions_helper_with_boolean_and_array(self, already_printed, ARRAY OF TEXT{text});
END HelperFunctions_helper_with_boolean;

PROCEDURE HelperFunctions_helper_with_type_and_array(
    self: HelperFunctions_t; op: TEXT; type: CGType; VAR types_already_printed: SET OF CGType; READONLY first: ARRAY OF TEXT) =
BEGIN
    (* Print the prefix array before any type-specific content. *)
    IF types_already_printed = SET OF CGType{} THEN
        HelperFunctions_print_array(self, first);
    END;

    (* Print per-type content. Remember what types are printed to avoid duplication. *)
    IF NOT type IN types_already_printed THEN
        ifndef(self.self, "m3_" & op & "_" & cgtypeToText[type], "//5");
        print(self.self, "m3_" & op & "_T(" & cgtypeToText[type] & ")");
        endif(self.self);
        types_already_printed := types_already_printed + SET OF CGType{type};
    END;
END HelperFunctions_helper_with_type_and_array;

PROCEDURE HelperFunctions_helper_with_type(self: HelperFunctions_t; op: TEXT; type: CGType; VAR types_already_printed: SET OF CGType; first: TEXT := NIL) =
BEGIN
    HelperFunctions_helper_with_type_and_array(self, op, type, types_already_printed, ARRAY OF TEXT{first});
END HelperFunctions_helper_with_type;

PROCEDURE HelperFunctions_pos(self: HelperFunctions_t) =
CONST text = ARRAY OF TEXT{
"/* return positive form of a negative value, avoiding overflow */",
"/* T should be an unsigned type */",
"#define M3_POS(T, a) (((T)-((a) + 1)) + 1)"
};
BEGIN
    HelperFunctions_helper_with_boolean_and_array(self, self.data.pos, text);
END HelperFunctions_pos;

PROCEDURE HelperFunctions_div(self: HelperFunctions_t; type: IType; a, b: Sign) =
CONST text = ARRAY OF TEXT{
"#define m3_div_T(T) static T __stdcall m3_div_##T(T a, T b) \\",
"{ \\",
"  int aneg = (a < 0); \\",
"  int bneg = (b < 0); \\",
"  if (aneg == bneg || a == 0 || b == 0) \\",
"    return (a / b); \\",
"  else \\",
"  { \\",
"    /* round negative result down by rounding positive result up */ \\",
"    /* unsigned math is much better defined, see gcc -Wstrict-overflow=4 */ \\",
"    U##T ua = (aneg ? M3_POS(U##T, a) : (U##T)a); \\",
"    U##T ub = (bneg ? M3_POS(U##T, b) : (U##T)b); \\",
"    return -(T)((ua + ub - 1) / ub); \\",
"  } \\",
"}"
};
BEGIN
    IF NOT (((a = b) AND (a # Sign.Unknown)) OR cgtypeIsUnsignedInt[type]) THEN
        HelperFunctions_pos(self);
        HelperFunctions_helper_with_type_and_array(self, "div", type, self.data.div, text);
    END;
END HelperFunctions_div;

PROCEDURE HelperFunctions_mod(self: HelperFunctions_t; type: IType; a, b: Sign) =
CONST text = ARRAY OF TEXT{
"#define m3_mod_T(T) static T __stdcall m3_mod_##T(T a, T b) \\",
"{ \\",
"  int aneg = (a < 0); \\",
"  int bneg = (b < 0); \\",
"  if (aneg == bneg || a == 0 || b == 0) \\",
"    return (a % b); \\",
"  else \\",
"  { \\",
"    U##T ua = (aneg ? M3_POS(U##T, a) : (U##T)a); \\",
"    U##T ub = (bneg ? M3_POS(U##T, b) : (U##T)b); \\",
"    a = (T)(ub - 1 - (ua + ub - 1) % ub); \\",
"    return (bneg ? -a : a); \\",
"  } \\",
"}"
};
BEGIN
    IF NOT (((a = b) AND (a # Sign.Unknown)) OR cgtypeIsUnsignedInt[type]) THEN
        HelperFunctions_pos(self);
        HelperFunctions_helper_with_type_and_array(self, "mod", type, self.data.mod, text);
    END;
END HelperFunctions_mod;

PROCEDURE HelperFunctions_abs(self: HelperFunctions_t; type: AType) =
CONST text = "#define m3_abs_T(T) static T __stdcall m3_abs_##T(T a) { return ((a < 0) ? (-a) : a); }";
BEGIN
    HelperFunctions_helper_with_type(self, "abs", type, self.data.abs, text);
END HelperFunctions_abs;

PROCEDURE HelperFunctions_max(self: HelperFunctions_t; type: ZType) =
CONST text = "#define m3_max_T(T) static T __stdcall m3_max_##T(T a, T b) { return ((a > b) ? a : b); }";
BEGIN
    HelperFunctions_helper_with_type(self, "max", type, self.data.max, text);
END HelperFunctions_max;

PROCEDURE HelperFunctions_min(self: HelperFunctions_t; type: ZType) =
CONST text = "#define m3_min_T(T) static T __stdcall m3_min_##T(T a, T b) { return ((a < b) ? a : b); }";
BEGIN
    HelperFunctions_helper_with_type(self, "min", type, self.data.min, text);
END HelperFunctions_min;

(* ROUND breaks ties by FloatMode.RoundDefault, NearestElseEven on the
   targets the C backend serves, so halves go to the even neighbour; C's
   round() would take them away from zero.  f - trunc(f) and f / 2 are
   exact, so the tie test is too. *)
PROCEDURE HelperFunctions_cvt_int(self: HelperFunctions_t; <*UNUSED*>rtype: RType; <*UNUSED*>itype: IType; op: ConvertOp) =
VAR text : ARRAY ConvertOp OF TEXT;
BEGIN
    IF Target.Extended.size = 128 THEN
      text[ConvertOp.Round] :=
        "#ifndef m3_round\n#define m3_round m3_round\n" &
        "EXTENDED M3_EXTENDED_MATH(trunc)(EXTENDED);\n" &
        "static INT64 __stdcall m3_round(EXTENDED f) {\n" &
        " EXTENDED t = M3_EXTENDED_MATH(trunc)(f), d = f - t;\n" &
        " int odd = t != 2 * M3_EXTENDED_MATH(trunc)(t / 2);\n" &
        " if (d > 0.5 || (d == 0.5 && odd)) t += 1;\n" &
        " else if (d < -0.5 || (d == -0.5 && odd)) t -= 1;\n" &
        " return (INT64)t; }\n" &
        "#endif";
      text[ConvertOp.Trunc] :=
        "#ifndef m3_trunc\n#define m3_trunc m3_trunc\n" &
        "EXTENDED M3_EXTENDED_MATH(trunc)(EXTENDED);\n" &
        "static INT64 __stdcall m3_trunc(EXTENDED f) {\n" &
        " return (INT64)M3_EXTENDED_MATH(trunc)(f); }\n" &
        "#endif";
      text[ConvertOp.Floor] :=
        "#ifndef m3_floor\n#define m3_floor m3_floor\n" &
        "EXTENDED M3_EXTENDED_MATH(floor)(EXTENDED);\n" &
        "static INT64 __stdcall m3_floor(EXTENDED f) {\n" &
        " return (INT64)M3_EXTENDED_MATH(floor)(f); }\n" &
        "#endif";
      text[ConvertOp.Ceiling] :=
        "#ifndef m3_ceil\n#define m3_ceil m3_ceil\n" &
        "EXTENDED M3_EXTENDED_MATH(ceil)(EXTENDED);\n" &
        "static INT64 __stdcall m3_ceil(EXTENDED f) {\n" &
        " return (INT64)M3_EXTENDED_MATH(ceil)(f); }\n" &
        "#endif";
    ELSE
      text[ConvertOp.Round] :=
        "#ifndef m3_round\n#define m3_round m3_round\n" &
        "double trunc(double);\n" &
        "static INT64 __stdcall m3_round(EXTENDED f) {\n" &
        " EXTENDED t = trunc(f), d = f - t;\n" &
        " int odd = t != 2 * trunc(t / 2);\n" &
        " if (d > 0.5 || (d == 0.5 && odd)) t += 1;\n" &
        " else if (d < -0.5 || (d == -0.5 && odd)) t -= 1;\n" &
        " return (INT64)t; }\n" &
        "#endif";
      text[ConvertOp.Trunc] :=
        "#ifndef m3_trunc\n#define m3_trunc m3_trunc\n" &
        "double trunc(double);\n" &
        "static INT64 __stdcall m3_trunc(EXTENDED f) {\n" &
        " return (INT64)trunc(f); }\n" &
        "#endif";
      text[ConvertOp.Floor] :=
        "#ifndef m3_floor\n#define m3_floor m3_floor\n" &
        "double floor(double);\n" &
        "static INT64 __stdcall m3_floor(EXTENDED f) {\n" &
        " return (INT64)floor(f); }\n" &
        "#endif";
      text[ConvertOp.Ceiling] :=
        "#ifndef m3_ceil\n#define m3_ceil m3_ceil\n" &
        "double ceil(double);\n" &
        "static INT64 __stdcall m3_ceil(EXTENDED f) {\n" &
        " return (INT64)ceil(f); }\n" &
        "#endif";
    END;

    HelperFunctions_helper_with_boolean(self, self.data.cvt_int[op], text[op]);
END HelperFunctions_cvt_int;

PROCEDURE HelperFunctions_set_compare(self: HelperFunctions_t; <*UNUSED*>byte_size: ByteSize; op: CompareOp; <*UNUSED*>type: IType) =
CONST text_le = "static WORD_T __stdcall m3_set_le(WORD_T n_words,WORD_T*b,WORD_T*a){WORD_T i=0;for(;i<n_words;++i)if(a[i]&(~b[i]))return 0;return 1;}";
CONST text_lt = "static WORD_T __stdcall m3_set_lt(WORD_T n_words,WORD_T*b,WORD_T*a){WORD_T i=0,eq=0;for(;i<n_words;++i)if(a[i]&(~b[i]))return 0;else eq|=(a[i]^b[i]);return(eq!=0);}";
BEGIN
    CASE op OF
        | CompareOp.EQ, CompareOp.NE => (* nothing *)
        | CompareOp.GE, CompareOp.LE =>
            HelperFunctions_helper_with_boolean(self, self.data.set_le, text_le);
        | CompareOp.GT, CompareOp.LT =>
            HelperFunctions_helper_with_boolean(self, self.data.set_lt, text_lt);
    END;
END HelperFunctions_set_compare;

PROCEDURE HelperFunctions_shift(self: HelperFunctions_t; type: IType) =
CONST text = "#define m3_shift_T(T) static T m3_shift_##T(T value,INTEGER shift){if((shift>=(INTEGER)(sizeof(T)*8))||(shift<=(INTEGER)-(sizeof(T)*8)))value=0;else if(shift>0)value<<=shift;else if(shift<0)value>>=-shift;return value;}";
BEGIN
    HelperFunctions_helper_with_type(self, "shift", type, self.data.shift, text);
END HelperFunctions_shift;

PROCEDURE HelperFunctions_rotate(self: HelperFunctions_t; type: IType) =
CONST text = "#define m3_rotate_T(T) static T __stdcall m3_rotate_##T(T a,int b){b&=((sizeof(a)*8)-1);if(b>0)a=m3_rotate_left_##T(a,b);else if(b<0)a=m3_rotate_right_##T(a,-b);return a;}";
BEGIN
    HelperFunctions_rotate_left(self, type);
    HelperFunctions_rotate_right(self, type);
    HelperFunctions_helper_with_type(self, "rotate", type, self.data.rotate, text);
END HelperFunctions_rotate;

PROCEDURE HelperFunctions_rotate_left(self: HelperFunctions_t; type: IType) =
CONST text = "#define m3_rotate_left_T(T) static T __stdcall m3_rotate_left_##T(T a,int b){return((a<<b)|(a>>((sizeof(a)*8)-b)));}";
BEGIN
    HelperFunctions_helper_with_type(self, "rotate_left", type, self.data.rotate_left, text);
END HelperFunctions_rotate_left;

PROCEDURE HelperFunctions_rotate_right(self: HelperFunctions_t; type: IType) =
CONST text = "#define m3_rotate_right_T(T) static T __stdcall m3_rotate_right_##T(T a,int b){return((a>>b)|(a<<((sizeof(a)*8)-b)));}";
BEGIN
    HelperFunctions_helper_with_type(self, "rotate_right", type, self.data.rotate_right, text);
END HelperFunctions_rotate_right;

PROCEDURE HelperFunctions_extract(self: HelperFunctions_t; type: IType; sign_extend: BOOLEAN) =
(* A count of the full width (Word.Extract (x, 0, BITSIZE (x))) or an offset
   of it (count 0) must not become a shift by the width, which C leaves
   undefined (and hardware takes modulo the width, making the mask 0).  T is
   unsigned and at most 64 bits wide; the function evaluates each argument
   once. *)
CONST text = ARRAY OF TEXT {
"static UINT64 __stdcall m3_extract_bits(UINT64 v,WORD_T offset,WORD_T count){return count?(v>>offset)&((~(UINT64)0)>>(64-count)):0;}",
"#define m3_extract(T, value, offset, count) ((T)m3_extract_bits((UINT64)(T)(value),(WORD_T)(offset),(WORD_T)(count)))" };
CONST text_sign_extend = "#define m3_sign_extend_T(T) static T __stdcall m3_sign_extend_##T(T value,WORD_T count){return(value|((value&(((T)-1)<<(count-1)))?(((T)-1)<<(count-1)):0));}";
BEGIN
    HelperFunctions_helper_with_boolean_and_array(self, self.data.extract, text);
    IF sign_extend THEN
        HelperFunctions_helper_with_type(self, "sign_extend", type, self.data.sign_extend, text_sign_extend);
    END;
END HelperFunctions_extract;

PROCEDURE HelperFunctions_extract_n(self: HelperFunctions_t; type: IType; sign_extend: BOOLEAN; <*UNUSED*>count: CARDINAL) =
BEGIN
    HelperFunctions_extract(self, type, sign_extend);
END HelperFunctions_extract_n;

PROCEDURE HelperFunctions_extract_mn(self: HelperFunctions_t; type: IType; sign_extend: BOOLEAN; <*UNUSED*>offset: CARDINAL; <*UNUSED*>count: CARDINAL) =
BEGIN
    HelperFunctions_extract(self, type, sign_extend);
END HelperFunctions_extract_mn;

PROCEDURE HelperFunctions_insert(self: HelperFunctions_t; type: IType) =
(* As m3_extract: no shift by the full width, for count = BITSIZE (T) or
   offset = BITSIZE (T) (count 0); the mask is built unsigned, since T may
   be signed. *)
CONST text = "#define m3_insert_T(T) static T __stdcall m3_insert_##T(T x,T y,WORD_T offset,WORD_T count){UINT64 mask;if(!count)return x;mask=((~(UINT64)0)>>(64-count))<<offset;return(T)((((UINT64)y<<offset)&mask)|((UINT64)x&~mask));}";
BEGIN
    HelperFunctions_helper_with_type(self, "insert", type, self.data.insert, text);
END HelperFunctions_insert;

PROCEDURE HelperFunctions_insert_n(self: HelperFunctions_t; type: IType; <*UNUSED*>count: CARDINAL) =
BEGIN
    HelperFunctions_insert(self, type);
END HelperFunctions_insert_n;

PROCEDURE HelperFunctions_insert_mn(self: HelperFunctions_t; type: IType; <*UNUSED*>offset: CARDINAL; <*UNUSED*>count: CARDINAL) =
BEGIN
    HelperFunctions_insert(self, type);
END HelperFunctions_insert_mn;

PROCEDURE HelperFunctions_pop(self: HelperFunctions_t; type: CGType) =
(* The value goes into a volatile local, so that it is still computed (e.g. a
   load done only for its nil check); C++20 deprecates a volatile parameter. *)
CONST text = "#define m3_pop_T(T) static void __stdcall m3_pop_##T(T a) { volatile T b = a; (void)b; }";
BEGIN
    HelperFunctions_helper_with_type(self, "pop", type, self.data.pop, text);
END HelperFunctions_pop;

PROCEDURE HelperFunctions_atomics(self: HelperFunctions_t) =
(* The C for the atomic operations: GCC and clang have the __atomic builtins,
   which take a memory order; for MSVC, the _Interlocked intrinsics, which are
   full barriers on x86 and x64 and come in _nf, _acq and _rel forms on ARM64.
   No windows.h.  Printed once, for the first atomic operation in the unit. *)
CONST text = ARRAY OF TEXT{
"/* Atomics: m3_atomic_OP(N, T, ...) operates on the N-byte integer type T,",
"   with memory order m3_relaxed .. m3_seq_cst. */",
"#ifndef m3_atomic_load",
"#if defined(_MSC_VER) && !defined(__clang__)",
"/* MSVC: the _Interlocked intrinsics.  On x86 and x64 every locked instruction",
"   is a full barrier, so they ignore the order.  The processor lets only a",
"   load pass an earlier store, so an m3_seq_cst store is an exchange, and every",
"   load and every other store is a plain one, which only the compiler must not",
"   move things past.  On ARM64 the order picks the",
"   _nf (relaxed), _acq, _rel or full-barrier form, loads use ldar and stores",
"   stlr.  A compare-exchange takes the stronger of its two orders. */",
"#include <intrin.h>",
"#define m3_relaxed 0",
"#define m3_acquire 2",
"#define m3_release 3",
"#define m3_acq_rel 4",
"#define m3_seq_cst 5",
"typedef char m3_msvc_t1;",
"typedef short m3_msvc_t2;",
"typedef long m3_msvc_t4;",
"typedef __int64 m3_msvc_t8;",
"#if defined(_M_ARM64) && !defined(_M_ARM64EC)",
"#define M3_MSVC_ARM64 1",
"#endif",
"#if defined(_M_IX86) || (defined(_M_X64) && !defined(_M_ARM64EC))",
"#define M3_MSVC_X86 1",
"#endif",
"/* A full fence, as winnt.h's MemoryBarrier, without windows.h. */",
"#if defined(M3_MSVC_ARM64)",
"#define m3_msvc_fence() __dmb(_ARM64_BARRIER_ISH)",
"#elif defined(_M_X64) && !defined(_M_ARM64EC)",
"#define m3_msvc_fence() __faststorefence()",
"#else",
"static __forceinline void m3_msvc_fence(void) { long b = 0; _InterlockedOr(&b, 0); }",
"#endif",
"#ifdef M3_MSVC_ARM64",
"#define M3_MSVC_ORD(o, lhs, f, args) switch (o) { case m3_relaxed: lhs f##_nf args; break; case m3_acquire: lhs f##_acq args; break; case m3_release: lhs f##_rel args; break; default: lhs f args; break; }",
"#else",
"#define M3_MSVC_ORD(o, lhs, f, args) (void)(o); lhs f args;",
"#endif",
"#define M3_MSVC_CASORD(s, f) ((f) == m3_seq_cst ? m3_seq_cst : (s) == m3_release && (f) == m3_acquire ? m3_acq_rel : (s) == m3_relaxed && (f) == m3_acquire ? m3_acquire : (s))",
"#define M3_MSVC_RMW(N, name, intrin) static __forceinline m3_msvc_t##N m3_msvc_##name##N(volatile void* p, m3_msvc_t##N v, int o) { m3_msvc_t##N r; M3_MSVC_ORD(o, r =, intrin, ((volatile m3_msvc_t##N*)p, v)) return r; }",
"#define M3_MSVC_CAS(N, intrin) static __forceinline int m3_msvc_cas##N(volatile void* p, void* e, m3_msvc_t##N d, int o) { m3_msvc_t##N x = *(m3_msvc_t##N*)e, r; M3_MSVC_ORD(o, r =, intrin, ((volatile m3_msvc_t##N*)p, d, x)) if (r == x) return 1; *(m3_msvc_t##N*)e = r; return 0; }",
"#ifdef M3_MSVC_ARM64",
"#define M3_MSVC_LOAD(N, B) static __forceinline m3_msvc_t##N m3_msvc_load##N(volatile void* p, int o) { if (o == m3_relaxed) return (m3_msvc_t##N)__iso_volatile_load##B((const volatile __int##B*)p); return (m3_msvc_t##N)__load_acquire##B((const volatile unsigned __int##B*)p); }",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { if (o == m3_relaxed) __iso_volatile_store##B((volatile __int##B*)p, (__int##B)v); else __stlr##B((volatile unsigned __int##B*)p, (unsigned __int##B)v); }",
"M3_MSVC_STORE(1, 8)",
"M3_MSVC_STORE(2, 16)",
"M3_MSVC_STORE(4, 32)",
"M3_MSVC_STORE(8, 64)",
"#else",
"#ifdef M3_MSVC_X86",
"#define M3_MSVC_ORDER_LOAD(o) (void)(o); _ReadWriteBarrier();",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { if (o == m3_seq_cst) (void)m3_msvc_xchg##N(p, v, o); else { _ReadWriteBarrier(); *(volatile m3_msvc_t##N*)p = v; } }",
"#else",
"#define M3_MSVC_ORDER_LOAD(o) (void)(o); m3_msvc_fence();",
"#define M3_MSVC_STORE(N, B) static __forceinline void m3_msvc_store##N(volatile void* p, m3_msvc_t##N v, int o) { (void)m3_msvc_xchg##N(p, v, o); }",
"#endif",
"#define M3_MSVC_LOAD(N, B) static __forceinline m3_msvc_t##N m3_msvc_load##N(volatile void* p, int o) { m3_msvc_t##N v = *(volatile m3_msvc_t##N*)p; M3_MSVC_ORDER_LOAD(o) return v; }",
"#endif",
"M3_MSVC_RMW(1, xchg, _InterlockedExchange8)",
"M3_MSVC_RMW(2, xchg, _InterlockedExchange16)",
"M3_MSVC_RMW(4, xchg, _InterlockedExchange)",
"M3_MSVC_RMW(1, add, _InterlockedExchangeAdd8)",
"M3_MSVC_RMW(2, add, _InterlockedExchangeAdd16)",
"M3_MSVC_RMW(4, add, _InterlockedExchangeAdd)",
"M3_MSVC_RMW(1, or, _InterlockedOr8)",
"M3_MSVC_RMW(2, or, _InterlockedOr16)",
"M3_MSVC_RMW(4, or, _InterlockedOr)",
"M3_MSVC_RMW(1, and, _InterlockedAnd8)",
"M3_MSVC_RMW(2, and, _InterlockedAnd16)",
"M3_MSVC_RMW(4, and, _InterlockedAnd)",
"M3_MSVC_RMW(1, xor, _InterlockedXor8)",
"M3_MSVC_RMW(2, xor, _InterlockedXor16)",
"M3_MSVC_RMW(4, xor, _InterlockedXor)",
"M3_MSVC_CAS(1, _InterlockedCompareExchange8)",
"M3_MSVC_CAS(2, _InterlockedCompareExchange16)",
"M3_MSVC_CAS(4, _InterlockedCompareExchange)",
"M3_MSVC_CAS(8, _InterlockedCompareExchange64)",
"M3_MSVC_LOAD(1, 8)",
"M3_MSVC_LOAD(2, 16)",
"M3_MSVC_LOAD(4, 32)",
"#ifndef M3_MSVC_ARM64",
"M3_MSVC_STORE(1, 8)",
"M3_MSVC_STORE(2, 16)",
"M3_MSVC_STORE(4, 32)",
"#endif",
"#ifdef _M_IX86",
"/* 32-bit x86 has only an 8-byte compare-exchange; the read-modify-writes loop",
"   on it.  An aligned 8-byte load is atomic (SSE2), and unlike the",
"   compare-exchange it does not write, so it works on read-only memory. */",
"#define M3_MSVC_RMW8(name, expr) static m3_msvc_t8 m3_msvc_##name##8(volatile void* p, m3_msvc_t8 v, int o) { m3_msvc_t8 o8 = *(volatile m3_msvc_t8*)p, x; (void)o; for (;;) { x = _InterlockedCompareExchange64((volatile m3_msvc_t8*)p, (expr), o8); if (x == o8) return o8; o8 = x; } }",
"M3_MSVC_RMW8(xchg, v)",
"M3_MSVC_RMW8(add, o8 + v)",
"M3_MSVC_RMW8(or, o8 | v)",
"M3_MSVC_RMW8(and, o8 & v)",
"M3_MSVC_RMW8(xor, o8 ^ v)",
"static __forceinline m3_msvc_t8 m3_msvc_load8(volatile void* p, int o) { m3_msvc_t8 v; _ReadWriteBarrier(); _mm_storel_epi64((__m128i*)&v, _mm_loadl_epi64((const __m128i*)(const void*)p)); M3_MSVC_ORDER_LOAD(o) return v; }",
"static __forceinline void m3_msvc_store8(volatile void* p, m3_msvc_t8 v, int o) { (void)m3_msvc_xchg8(p, v, o); }",
"#else",
"M3_MSVC_RMW(8, xchg, _InterlockedExchange64)",
"M3_MSVC_RMW(8, add, _InterlockedExchangeAdd64)",
"M3_MSVC_RMW(8, or, _InterlockedOr64)",
"M3_MSVC_RMW(8, and, _InterlockedAnd64)",
"M3_MSVC_RMW(8, xor, _InterlockedXor64)",
"M3_MSVC_LOAD(8, 64)",
"#ifndef M3_MSVC_ARM64",
"M3_MSVC_STORE(8, 64)",
"#endif",
"#endif",
"#define m3_atomic_load(N, T, p, o) ((T)m3_msvc_load##N((p), (o)))",
"#define m3_atomic_store(N, T, p, v, o) m3_msvc_store##N((p), (m3_msvc_t##N)(T)(v), (o))",
"#define m3_atomic_exchange(N, T, p, v, o) ((T)m3_msvc_xchg##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_compare_exchange(N, T, p, e, d, s, f) m3_msvc_cas##N((p), (e), (m3_msvc_t##N)(T)(d), M3_MSVC_CASORD((s), (f)))",
"#define m3_atomic_fetch_add(N, T, p, v, o) ((T)m3_msvc_add##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_sub(N, T, p, v, o) ((T)m3_msvc_add##N((p), (m3_msvc_t##N)(T)(0 - (T)(v)), (o)))",
"#define m3_atomic_fetch_or(N, T, p, v, o) ((T)m3_msvc_or##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_and(N, T, p, v, o) ((T)m3_msvc_and##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_atomic_fetch_xor(N, T, p, v, o) ((T)m3_msvc_xor##N((p), (m3_msvc_t##N)(T)(v), (o)))",
"#define m3_fence(o) m3_msvc_fence()",
"#else",
"#define m3_relaxed __ATOMIC_RELAXED",
"#define m3_release __ATOMIC_RELEASE",
"#define m3_acquire __ATOMIC_ACQUIRE",
"#define m3_acq_rel __ATOMIC_ACQ_REL",
"#define m3_seq_cst __ATOMIC_SEQ_CST",
"#define m3_atomic_load(N, T, p, o) __atomic_load_n((volatile T*)(p), (o))",
"#define m3_atomic_store(N, T, p, v, o) __atomic_store_n((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_exchange(N, T, p, v, o) __atomic_exchange_n((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_compare_exchange(N, T, p, e, d, s, f) __atomic_compare_exchange_n((volatile T*)(p), (T*)(e), (T)(d), 0, (s), (f))",
"#define m3_atomic_fetch_add(N, T, p, v, o) __atomic_fetch_add((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_sub(N, T, p, v, o) __atomic_fetch_sub((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_or(N, T, p, v, o) __atomic_fetch_or((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_and(N, T, p, v, o) __atomic_fetch_and((volatile T*)(p), (T)(v), (o))",
"#define m3_atomic_fetch_xor(N, T, p, v, o) __atomic_fetch_xor((volatile T*)(p), (T)(v), (o))",
"#define m3_fence(o) __atomic_thread_fence(o)",
"#endif",
"#endif"
};
BEGIN
    HelperFunctions_helper_with_boolean_and_array(self, self.data.atomics, text);
END HelperFunctions_atomics;

PROCEDURE HelperFunctions_fence(self: HelperFunctions_t; <*UNUSED*>order: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_fence;

PROCEDURE HelperFunctions_store_ordered(self: HelperFunctions_t; <*UNUSED*>ztype: ZType; <*UNUSED*>mtype: MType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_store_ordered;

PROCEDURE HelperFunctions_load_ordered(self: HelperFunctions_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_load_ordered;

PROCEDURE HelperFunctions_exchange(self: HelperFunctions_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_exchange;

PROCEDURE HelperFunctions_compare_exchange(self: HelperFunctions_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; <*UNUSED*>result_type: IType;
                                           <*UNUSED*>success, failure: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_compare_exchange;

PROCEDURE HelperFunctions_fetch_and_op(self: HelperFunctions_t; <*UNUSED*>atomic_op: AtomicOp; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType;
                                       <*UNUSED*>order: MemoryOrder) =
BEGIN
    HelperFunctions_atomics(self);
END HelperFunctions_fetch_and_op;

TYPE Locals_t = M3CG_DoNothing.T OBJECT
    self: T := NIL;
OVERRIDES
    declare_segment := Locals_declare_segment; (* declare_segment is needed, to get the unit name, to check for exception handlers *)
    declare_procedure := declare_procedure;
    begin_procedure := Locals_begin_procedure;
    end_procedure := Locals_end_procedure;
    declare_param := Locals_declare_param;
    declare_local := Locals_declare_local;
    declare_temp := Locals_declare_temp;
    begin_block := Locals_begin_block;   (* FUTURE: for unions in frame struct *)
    end_block := Locals_end_block;       (* FUTURE: for unions in frame struct *)
    pop_static_link := Locals_pop_static_link;  (* pop_static_link is needed because it calls declare_temp *)
    start_try := Locals_start_try;      (* to declare _m3_caught *)
    landing_pad := Locals_landing_pad;  (* to declare _m3_caught *)
    call_direct := Locals_call_direct;  (* to find the procedures that call setjmp *)

    check_lo := AllocateTemps_check_lo;
    check_hi := AllocateTemps_check_hi;
    check_index := AllocateTemps_check_index;
    check_range := AllocateTemps_check_range;
    check_nil := AllocateTemps_check_nil;

    (* An atomic operation that produces a value is a statement, done where
       it occurs; its value goes into a temp. *)
    load_ordered := AllocateTemps_load_ordered;
    exchange := AllocateTemps_exchange;
    compare_exchange := AllocateTemps_compare_exchange;
    fetch_and_op := AllocateTemps_fetch_and_op;
END;

PROCEDURE Locals_declare_param(
    self: Locals_t;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    typeid: TypeUID;
    <*UNUSED*>in_memory: BOOLEAN;
    up_level: BOOLEAN;
    <*UNUSED*>frequency: Frequency;
    typename: Name): M3CG.Var =
BEGIN
    ReplaceName (self.self, name);
    ReplaceName (self.self, typename);
    RETURN declare_param(
        self.self,
        name,
        byte_size,
        alignment,
        type,
        typeid,
        up_level,
        typename);
END Locals_declare_param;

PROCEDURE Locals_declare_local(
    self: Locals_t;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    typeid: TypeUID;
    <*UNUSED*>in_memory: BOOLEAN;
    up_level: BOOLEAN;
    <*UNUSED*>frequency: Frequency;
    typename: Name): M3CG.Var =
BEGIN
    ReplaceName (self.self, name);
    ReplaceName (self.self, typename);
    RETURN declare_local(self.self, name, byte_size, alignment, type, typeid, up_level, typename);
END Locals_declare_local;

TYPE AllocateTemps_t = Locals_t;

PROCEDURE AllocateTemps_common(self: AllocateTemps_t; type: CGType) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_common");
    WITH t = internal_declare_temp(x, CG_Bytes[type], CG_Bytes[type], type) DO
        (* backend generated temporaries do not get initialized by m3front. Be conservative
           and always initialize them. *)
        t.initAll := TRUE;
        t.used := TRUE;
        x.temp_vars[x.op_index] := t;
    END;
END AllocateTemps_common;

PROCEDURE AllocateTemps_check_nil(self: AllocateTemps_t; <*UNUSED*>code: RuntimeError) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_check_nil");
    AllocateTemps_common(self, CGType.Addr);
END AllocateTemps_check_nil;

PROCEDURE AllocateTemps_check_lo(self: AllocateTemps_t; type: IType; <*UNUSED*>READONLY i: Target.Int; <*UNUSED*>code: RuntimeError) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_check_lo");
    AllocateTemps_common(self, type);
END AllocateTemps_check_lo;

PROCEDURE AllocateTemps_check_hi(self: AllocateTemps_t; type: IType; <*UNUSED*>READONLY i: Target.Int; <*UNUSED*>code: RuntimeError) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_check_hi");
    AllocateTemps_common(self, type);
END AllocateTemps_check_hi;

PROCEDURE AllocateTemps_check_range(self: AllocateTemps_t; type: IType; <*UNUSED*>READONLY low: Target.Int; <*UNUSED*>READONLY high: Target.Int; <*UNUSED*>code: RuntimeError) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_check_range");
    AllocateTemps_common(self, type);
END AllocateTemps_check_range;

PROCEDURE AllocateTemps_check_index(self: AllocateTemps_t; type: IType; <*UNUSED*>code: RuntimeError) =
VAR x := self.self;
BEGIN
    x.comment("AllocateTemps_check_index");
    AllocateTemps_common(self, type);
END AllocateTemps_check_index;

PROCEDURE AllocateTemps_load_ordered(self: AllocateTemps_t; <*UNUSED*>mtype: MType; ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    IF NOT OnlyTested(self.self) THEN
        AllocateTemps_common(self, ztype);
    END;
END AllocateTemps_load_ordered;

PROCEDURE AllocateTemps_exchange(self: AllocateTemps_t; <*UNUSED*>mtype: MType; ztype: ZType; <*UNUSED*>order: MemoryOrder) =
BEGIN
    AllocateTemps_common(self, ztype);
END AllocateTemps_exchange;

PROCEDURE AllocateTemps_compare_exchange(self: AllocateTemps_t; <*UNUSED*>mtype: MType; <*UNUSED*>ztype: ZType; result_type: IType;
                                         <*UNUSED*>success, failure: MemoryOrder) =
BEGIN
    AllocateTemps_common(self, result_type);
END AllocateTemps_compare_exchange;

PROCEDURE AllocateTemps_fetch_and_op(self: AllocateTemps_t; <*UNUSED*>atomic_op: AtomicOp; <*UNUSED*>mtype: MType; ztype: ZType;
                                     <*UNUSED*>order: MemoryOrder) =
BEGIN
    AllocateTemps_common(self, ztype);
END AllocateTemps_fetch_and_op;

TYPE Imports_t = M3CG_DoNothing.T OBJECT
    self: T;
OVERRIDES
    import_procedure := Imports_import_procedure;
    declare_param := Imports_declare_param;
    import_global := Imports_import_global;
END;

PROCEDURE Imports_import_procedure(
    self: Imports_t;
    name: Name;
    parameter_count: INTEGER;
    return_type: CGType;
    callingConvention: CallingConvention;
    return_typeid: TypeUID;
    return_typename: Name;
    external: BOOLEAN): M3CG.Proc =
BEGIN
    ReplaceName (self.self, name);
    ReplaceName (self.self, return_typename);
    RETURN import_procedure(self.self, name, parameter_count, return_type, callingConvention, return_typeid, return_typename, external);
END Imports_import_procedure;

PROCEDURE Imports_declare_param(
    self: Imports_t;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    typeid: TypeUID;
    <*UNUSED*>in_memory: BOOLEAN;
    up_level: BOOLEAN;
    <*UNUSED*>frequency: Frequency;
    typename: Name): M3CG.Var =
BEGIN
    ReplaceName (self.self, name);
    ReplaceName (self.self, typename);
    RETURN declare_param(
        self.self,
        name,
        byte_size,
        alignment,
        type,
        typeid,
        up_level,
        typename);
END Imports_declare_param;

TYPE GetStructSizes_t = M3CG_DoNothing.T OBJECT
    sizes: REF ARRAY OF INTEGER := NIL;
    count := 0;
METHODS
    Declare(type: CGType; byte_size: ByteSize; alignment: Alignment): M3CG.Var := GetStructSizes_Declare;
OVERRIDES
    declare_constant := GetStructSizes_declare_constant;
    declare_global := GetStructSizes_declare_global;
    declare_local := GetStructSizes_declare_local;
    declare_param := GetStructSizes_declare_param;
    declare_temp := GetStructSizes_declare_temp;
    import_global := GetStructSizes_import_global;
END;

PROCEDURE GetStructSizes(self: Multipass_t) =
CONST Ops = ARRAY OF M3CG_Binary.Op{
    (* These are all the operations that can introduce a struct size. *)
        M3CG_Binary.Op.declare_constant,
        M3CG_Binary.Op.declare_global,
        M3CG_Binary.Op.declare_local,
        M3CG_Binary.Op.declare_param,
        M3CG_Binary.Op.declare_temp,
        M3CG_Binary.Op.import_global};
CONST units = ARRAY OF INTEGER{8,4,2,1};
VAR size := 0;
    count := 0;
    prev := 0;
    getStructSizes := NEW(GetStructSizes_t);
    sizes: REF ARRAY OF INTEGER := NIL;
    x := self.self;
    index := 0;
    sizestr: TEXT;
BEGIN

    (* RETURN; *) (* TODO *)

    (* count up how many ops we are going to walk *)

    FOR i := FIRST(Ops) TO LAST(Ops) DO
        INC(count, NUMBER(self.op_data[Ops[i]]^));
    END;

    (* make worst case array -- if all the ops declare a struct *)

    sizes := NEW(REF ARRAY OF INTEGER, count);

    (* replay the ops through this little pass *)

    getStructSizes.sizes := sizes;
    FOR i := FIRST(Ops) TO LAST(Ops) DO
        self.Replay(getStructSizes, index, self.op_data[Ops[i]]);
    END;

    (* sort, unique, output *)

    IntArraySort.Sort(SUBARRAY(sizes^, 0, getStructSizes.count));
    prev := -1;
    FOR i := 0 TO getStructSizes.count - 1 DO
        size := sizes[i];

        <* ASSERT (size > 0) AND (size >= prev) *>

        IF (size > 0) AND (size # prev) THEN
            prev := size;
            FOR unit := FIRST(units) TO LAST(units) DO
                IF (size MOD units[unit]) = 0 THEN
                    sizestr := IntToDec(size);
                    ifndef(x, "struct_" & sizestr & "_t", "//6"); (* see define STRUCT *)
                    print(x, "STRUCT" & IntToDec(units[unit]) & "(" & sizestr & ")");
                    endif(x);
                    EXIT;
                END;
            END;
        END;
    END;

END GetStructSizes;

PROCEDURE GetStructSizes_Declare(self: GetStructSizes_t; type: CGType; byte_size: ByteSize; alignment: Alignment): M3CG.Var =
BEGIN

    <* ASSERT byte_size >= 0 *>
    <* ASSERT (byte_size MOD alignment) = 0 *>

    IF type = CGType.Struct THEN
        self.sizes[self.count] := MAX(byte_size, 1);
        INC(self.count);
    END;
    RETURN NIL;
END GetStructSizes_Declare;

PROCEDURE GetStructSizes_declare_temp(
    self: GetStructSizes_t;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>in_memory:BOOLEAN;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_declare_temp;

PROCEDURE GetStructSizes_declare_global(
    self: GetStructSizes_t;
    <*UNUSED*>name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>typeid: TypeUID;
    <*UNUSED*>exported: BOOLEAN;
    <*UNUSED*>inited: BOOLEAN;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_declare_global;

PROCEDURE GetStructSizes_import_global(
    self: GetStructSizes_t;
    <*UNUSED*>name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>typeid: TypeUID;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_import_global;

PROCEDURE GetStructSizes_declare_constant(
    self: GetStructSizes_t;
    <*UNUSED*>name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>typeid: TypeUID;
    <*UNUSED*>exported: BOOLEAN;
    <*UNUSED*>inited: BOOLEAN;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_declare_constant;

PROCEDURE GetStructSizes_declare_local(
    self: GetStructSizes_t;
    <*UNUSED*>name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>typeid: TypeUID;
    <*UNUSED*>in_memory: BOOLEAN;
    <*UNUSED*>up_level: BOOLEAN;
    <*UNUSED*>frequency: Frequency;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_declare_local;

PROCEDURE GetStructSizes_declare_param(
    self: GetStructSizes_t;
    <*UNUSED*>name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>typeid: TypeUID;
    <*UNUSED*>in_memory: BOOLEAN;
    <*UNUSED*>up_level: BOOLEAN;
    <*UNUSED*>frequency: Frequency;
    <*UNUSED*>typename: Name): M3CG.Var =
BEGIN
    RETURN self.Declare(type, byte_size, alignment);
END GetStructSizes_declare_param;

PROCEDURE Struct(size: INTEGER): TEXT =
BEGIN
    <* ASSERT size >= 0 *>
    size := MAX(size, 1);
    RETURN "STRUCT(" & IntToDec(size) & ")";
END Struct;

PROCEDURE Var_Type(var: Var_t): TEXT =
BEGIN
    IF var.type_text # NIL THEN
        RETURN " /* Var_Type1 */ " & var.type_text;
    END;
    IF var.cgtype # CGType.Struct THEN
        RETURN " /* Var_Type2 */ " & cgtypeToText[var.cgtype];
    END;
    RETURN " /* Var_Type3 */ " & Struct(var.byte_size);
END Var_Type;

PROCEDURE Var_Name(var: Var_t): TEXT =
BEGIN
    RETURN NameT(var.name);
END Var_Name;

PROCEDURE Var_Align(var: Var_t): TEXT =
(* The front end may align a local more strictly than C would.  M3C's
   struct for a record only pads the field offsets, so C aligns it as its
   members' C types, and a member that M3C declares as bytes (a packed
   field, say) brings no alignment of its own.  (Before #1647 a record
   with a LONGREAL field was also one: the front end aligned it to 8 on
   I386_LINUX, where C aligns a double member to 4.)  Ask for the
   alignment the front end assumed. *)
BEGIN
    IF var.alignment > Target.Integer.bytes THEN
        RETURN "M3_ALIGNED(" & IntToDec(var.alignment) & ") ";
    END;
    RETURN "";
END Var_Align;

PROCEDURE Var_Volatile(var: Var_t): TEXT =
(* "volatile " for an automatic object (local, temporary, parameter or
   up-level frame field) of a procedure that calls setjmp, as ex_frame's
   TRY does; else "".  C11 7.13.2.1: after longjmp, such an object that is
   not volatile and was changed after the setjmp is indeterminate, and at
   -O2 an EXCEPT handler can read a stale value (#1638).  The declarations
   put it after the type, to qualify the object itself (a pointer, not
   what it points to); load and store also access it as volatile, because
   gcc does not keep a store through a non-volatile lvalue.  A parameter
   is not declared volatile (C++20 deprecates it: -Wvolatile, which
   MinGW's g++ reports): the body uses a volatile local copy of it under
   its name (Param_Shadowed).  An access
   through the variable's address (load_address, then load_indirect or
   store_indirect) is not volatile: the address is an ADDRESS. *)
BEGIN
    IF var.proc # NIL AND var.proc.calls_setjmp AND NOT var.global THEN
        RETURN "volatile ";
    END;
    RETURN "";
END Var_Volatile;

PROCEDURE Var_Declare(var: Var_t): TEXT =
BEGIN
    RETURN ARRAY BOOLEAN OF TEXT{"", "static "}[var.global AND NOT var.exported] & Var_Align(var) & var.Type() & " " & Var_Volatile(var) & var.Name();
END Var_Declare;

PROCEDURE Var_InFrameDeclare(var: Var_t): TEXT =
(* InFrame means in frame struct for uplevels. *)
VAR struct := " ";
BEGIN
    <* ASSERT NOT (var.global OR var.exported) *> (* only locals/params for now *)
    IF PassStructsByValue AND var.cgtype = CGType.Struct AND var.up_level THEN
        struct := "*";
        RETURN var.InFrameType() & struct & Var_Volatile(var) & var.InFrameName();
    END;
    RETURN Var_Align(var) & var.InFrameType() & struct & Var_Volatile(var) & var.InFrameName();
END Var_InFrameDeclare;

PROCEDURE Param_Type(var: Var_t): TEXT =
BEGIN
    IF var.type_text # NIL THEN
        RETURN " /* Param_Type1 */ " & var.type_text;
    END;
    RETURN " /* Param_Type2 */ " & cgtypeToText[var.cgtype];
END Param_Type;

PROCEDURE ExternalByValue (var: Var_t): BOOLEAN =
(* A record VALUE parameter of an <*EXTERNAL*> procedure, a C function,
   is passed by value, as C passes it (#1539).  A fixed array or a set
   wider than a word, also a Struct, is not: C takes an array as a pointer
   to its first element, and has no sets. *)
BEGIN
    RETURN var.cgtype = CGType.Struct AND var.proc # NIL AND var.proc.external
           AND NOT IsArrayTypeid (var.self, var.typeid);
END ExternalByValue;

PROCEDURE IsArrayTypeid (self: T; typeid: TypeUID): BOOLEAN =
(* Is 'typeid' a fixed array, perhaps packed?  declare_set declares a set
   wider than a word as an array of words. *)
VAR type: Type_t;
BEGIN
    FOR i := 1 TO 10 DO  (* a packed type's base; no cycles, but bounded *)
        type := NIL;
        IF NOT ResolveType (self, typeid, type) THEN RETURN FALSE END;
        TYPECASE type OF
        | Array_t => RETURN TRUE;
        | Packed_t (packed) => typeid := packed.base_typeid;
        ELSE RETURN FALSE;
        END;
    END;
    RETURN FALSE;
END IsArrayTypeid;

PROCEDURE Param_Name(var: Var_t): TEXT =
VAR struct := "";
BEGIN
    IF var.cgtype = CGType.Struct AND NOT PassStructsByValue AND NOT ExternalByValue (var) THEN
        struct := "_param_struct_pointer_";
    ELSIF Param_Shadowed(var) THEN
        struct := "_param_volatile_";
    END;
    RETURN struct & NameT(var.name);
END Param_Name;

PROCEDURE Param_Shadowed(var: Var_t): BOOLEAN =
(* Is the parameter, in a procedure that calls setjmp, copied on entry into
   a volatile local of its name, which the body uses (Var_Volatile)?  Not if
   it is up-level (its frame field is volatile) or a record passed by pointer
   (its local copy is). *)
BEGIN
    RETURN Text.Length(Var_Volatile(var)) > 0 AND NOT var.up_level
           AND NOT (var.cgtype = CGType.Struct AND NOT PassStructsByValue AND NOT ExternalByValue (var));
END Param_Shadowed;

PROCEDURE Param_Declare(var: Var_t): TEXT =
VAR struct := " ";
BEGIN
    IF NOT PassStructsByValue AND var.cgtype = CGType.Struct AND NOT ExternalByValue (var) THEN
        struct := "*";
    END;
    RETURN var.Type() & struct & var.Name();
END Param_Declare;

PROCEDURE declare_local(
    self: T;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    up_level: BOOLEAN;
    typename := M3ID.NoID): Var_t =
VAR var: Var_t := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("declare_local name:" & TextOrNil(NameT(name))
            & " typeid:" & TypeIDToText(typeid)
            & " cgtype:" & cgtypeToText[cgtype]
            & " up_level:" & BoolToText[up_level]
            & " byte_size:" & IntToDec(byte_size));
    ELSIF debug THEN
        self.comment("declare_local");
    END;

    ReplaceName (self, name);
    ReplaceName (self, typename);
    var := NEW(Var_t, self := self, cgtype := cgtype, name := name, up_level := up_level,
               byte_size := byte_size, alignment := alignment, typeid := typeid,
               proc := self.current_proc).Init();

    <* ASSERT self.current_proc # NIL *>
    <* ASSERT self.current_proc.locals # NIL *>

    IF up_level THEN
        self.current_proc.uplevels := TRUE;
    END;

    (* TODO: This belongs in var.init *)
    IF ResolveType(self, typeid, var.type) AND var.type # NIL AND var.type.text # NIL THEN
        var.type_text := var.type.text;
    ELSE
        IF typeid # -1 AND typeid # 0 THEN
            Err(self, "declare_local: unknown typeid:" & TypeIDToText(typeid) & " type:" & cgtypeToText[cgtype] & "\n");
        ELSE
            (* RTIO.PutText("warning: declare_local: unknown typeid:" & TypeIDToText(typeid) & " type:" & cgtypeToText[cgtype] & "\n");
            RTIO.Flush(); *) (* TODO: this occurs frequently *)
        END;
    END;
    self.current_proc.locals.addhi(var);
    RETURN var;
END declare_local;

TYPE FunctionPrototype_t = { Declare, Define };

PROCEDURE function_prototype(proc: Proc_t; kind: FunctionPrototype_t): TEXT =
VAR params := proc.params;
    text := proc.return_type_text & "\n" &
            CallingConventionToText(proc.callingConvention) & "\n" &
            NameT(proc.name);
    after_param: TEXT := NIL;
    ansi := TRUE;
    define_kr := NOT ansi AND kind = FunctionPrototype_t.Define;
    kr_part2 := "";
BEGIN
    IF proc.omit_prototype THEN
      RETURN "";
    END;
    IF NUMBER (params^) - ORD (proc.c_result >= 0) = 0 THEN
        text := text & "(void)";
    ELSIF NOT ansi AND NOT define_kr THEN
        text := text & "()";
    ELSE
        text := text & "(\n  ";
        FOR i := FIRST(params^) TO LAST(params^) DO
          IF i # proc.c_result THEN  (* an external's record result: returned *)
            WITH param = params[i] DO
                IF i # LAST(params^) AND NOT (i + 1 = LAST(params^) AND proc.c_result = i + 1) THEN
                    after_param := ",\n  ";
                ELSE
                    after_param := ")";
                END;
                IF ansi THEN
                    text := text & param.Declare() & after_param;
                ELSIF define_kr THEN
                    text := text & param.Name() & after_param;
                    kr_part2 := kr_part2 & "    " & param.Type() & " " & param.Name() & ";\n";
                END;
            END;
          END;
        END;
    END;
    RETURN text & kr_part2;
END function_prototype;

PROCEDURE no_return(self: T) =
(* note that a no_return function has been seen *)
CONST text = ARRAY OF TEXT {
(* see Darwin /usr/include/stdlib.h abort exit /usr/include/sys/cdefs.h __dead2 *)
"\n#if __GNUC__ > 2 || __GNUC__ == 2 && __GNUC_MINOR__ >= 5",
"#define M3_ATTRIBUTE_NO_RETURN __attribute__((__noreturn__))",
"#else",
"#define M3_ATTRIBUTE_NO_RETURN",
"#endif"
};
BEGIN
    IF NOT self.no_return THEN
        self.no_return := TRUE;
        FOR i := FIRST(text) TO LAST(text) DO
            print(self, text[i] & "\n");
        END;
    END;
END no_return;

PROCEDURE IsReturnName (name: Name): BOOLEAN =
VAR t := NameT (name);
BEGIN
    RETURN t # NIL AND (Text.Equal (t, "_return")
                        OR Text.Length (t) > 10 AND Text.Equal (Text.Sub (t, 0, 10), "_return_L_"));
END IsReturnName;

PROCEDURE ExternalResult (self: T;  proc: Proc_t) =
(* An <*EXTERNAL*> procedure is a C function: a record it returns, which
   m3front passes back through the hidden "_return" parameter (of an
   indirect type to the record), is the C function's own result (#1218). *)
VAR type: Type_t := NIL;
BEGIN
    IF proc.return_type # CGType.Void THEN RETURN END;
    FOR i := FIRST (proc.params^) TO LAST (proc.params^) DO
        WITH param = proc.params[i] DO
            (* m3front's "_return", which M3C has made unique ("_return_L_34") *)
            IF IsReturnName (param.name) AND param.cgtype = CGType.Addr
              AND ResolveType (self, param.typeid, type)
              AND ISTYPE (type, PointerOrTypename_t) THEN
                WITH ptr = NARROW (type, PointerOrTypename_t) DO
                    (* the record's type: linked, or only named so far *)
                    IF ptr.refers_to_type # NIL AND ptr.refers_to_type.text # NIL THEN
                        proc.return_type_text := ptr.refers_to_type.text;
                    ELSIF ptr.refers_to_typeid # 0 THEN
                        proc.return_type_text := TypeIDToText (ptr.refers_to_typeid);
                    ELSE
                        RETURN;
                    END;
                    proc.c_result := i;
                    RETURN;
                END;
            END;
        END;
    END;
END ExternalResult;

PROCEDURE last_param(self: T) =
(* TODO do this later, after MarkUsed *)
VAR proc := self.param_proc;
    prototype: TEXT := NIL;
    param: Var_t := NIL;
BEGIN
    IF proc.no_return THEN
        no_return(self);
    END;
    IF proc.add_static_link THEN
        param := NARROW(internal_declare_param(
            self,
            self.static_link_id,
            CG_Bytes[CGType.Addr], (* size *)
            CG_Bytes[CGType.Addr], (* alignment *)
            CGType.Addr,
            -1, (* typeid *)
            TRUE, (* up_level, sort of -- needs to be stored, but is never written, can be read from direct parameter
                     This gets it stored in begin_function. *)
            NARROW(proc.parent, Proc_t).FrameType() & "*",
            M3ID.NoID (* typename TODO combine with previous *)), Var_t);
        param.used := TRUE;
    END;

    IF proc.external THEN ExternalResult (self, proc) END;

    prototype := function_prototype(proc, FunctionPrototype_t.Declare) & ARRAY BOOLEAN OF TEXT{";\n", " M3_ATTRIBUTE_NO_RETURN;\n"}[proc.no_return];

    <* ASSERT NOT self.in_proc *>

    IF NOT proc.omit_prototype THEN
      print(self, prototype);
    END;
    self.param_proc := NIL;
END last_param;

PROCEDURE internal_declare_param(
    self: T;
    name: Name;
    byte_size: ByteSize;
    <*UNUSED*>alignment: Alignment;
    cgtype: CGType;
    typeid: TypeUID;
    up_level: BOOLEAN;
    type_text: TEXT;
    typename: Name): M3CG.Var =
VAR function := self.param_proc;
    var: Var_t := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("internal_declare_param name:" & TextOrNIL(NameT(name))
            & " cgtype:" & cgtypeToText[cgtype]
            & " typeid:" & TypeIDToText(typeid)
            & " up_level:" & BoolToText[up_level]
            & " type_text:" & TextOrNIL(type_text)
            & " typename:" & TextOrNil(NameT(typename)));
    ELSIF debug THEN
        self.comment("internal_declare_param");
    END;

    ReplaceName (self, name);
    ReplaceName (self, typename);

    (* m3front misses a lot declare_typename? *)
    EVAL declare_typename_no_replace (self, typeid, typename);

    type_text := TypeText (self, cgtype, typeid, typename, type_text);

    var := NEW(Param_t,
        self := self,
        name := name,
        cgtype := cgtype,
        typeid := typeid,
        byte_size := byte_size,
        up_level := up_level,
        proc := function,
        type_text := type_text).Init();
    function.params[self.param_count] := var;
    function.uplevels := function.uplevels OR up_level;
    SuppressLineDirective(self, -1, "declare_param");
    INC(self.param_count);
    IF name # self.static_link_id AND self.param_count = function.parameter_count_without_static_link THEN
        last_param(self);
    END;
    RETURN var;
END internal_declare_param;

PROCEDURE
declare_param(
    self: T;
    name: Name;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    typeid: TypeUID;
    up_level: BOOLEAN;
    typename: Name): M3CG.Var =
BEGIN
    ReplaceName (self, name);
    ReplaceName (self, typename);
    IF self.param_proc = NIL THEN
        RETURN NIL;
    END;
    RETURN internal_declare_param(
        self,
        name,
        byte_size,
        alignment,
        type,
        typeid,
        up_level,
        NIL, (* typetext *)
        typename);
END declare_param;

PROCEDURE
internal_declare_temp(
(* returns derived Var_t instead of base M3CG.Var *)
    self: T;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType): Var_t =
BEGIN
    IF debug_verbose THEN
        self.comment("declare_temp byte_size:", IntToDec(byte_size),
            " cgtype:", cgtypeToText[type]);
    ELSIF debug THEN
        self.comment("declare_temp");
    END;
    RETURN declare_local(self, 0, byte_size, alignment, type, -1, FALSE);
END internal_declare_temp;

PROCEDURE Locals_declare_temp(
    self: Locals_t;
    byte_size: ByteSize;
    alignment: Alignment;
    type: CGType;
    <*UNUSED*>in_memory:BOOLEAN;
    typename: Name): M3CG.Var =
BEGIN
    ReplaceName (self.self, typename);
    RETURN internal_declare_temp(self.self, byte_size, alignment, type);
END Locals_declare_temp;

PROCEDURE free_temp(self: T; <*NOWARN*>v: M3CG.Var) =
BEGIN
    self.comment("free_temp");
END free_temp;

(*---------------------------------------- static variable initialization ---*)

PROCEDURE begin_init(self: T; <*UNUSED*>v: M3CG.Var) =
BEGIN
    self.comment("begin_init");
    self.current_offset := 0;
    self.initializer_comma := "";
    SuppressLineDirective(self, 1, "begin_init");
END begin_init;

PROCEDURE Segments_begin_init(self: Segments_t; v: M3CG.Var) =
BEGIN
    begin_init(self.self, v);
END Segments_begin_init;

PROCEDURE initializer_addhi(self: T; text: TEXT) =
VAR initializer := self.initializer;
BEGIN
    initializer.addhi(self.initializer_comma);
    initializer.addhi(text);
    IF text = Text_left_brace THEN
        self.initializer_comma := "";
    ELSE
        self.initializer_comma := ",";
    END;
END initializer_addhi;

PROCEDURE end_init(self: T; v: M3CG.Var) =
VAR var := NARROW(v, Var_t);
    fields := self.fields;
    initializer := self.initializer;
    var_name := NameT(var.name);
    const := ARRAY BOOLEAN OF TEXT{"", " const "}[var.const];
BEGIN
    self.comment("end_init");
    init_to_offset(self, var.byte_size);
    end_init_helper(self);

    print(self, "struct " & var_name & "_t{");
    WHILE fields.size() > 0 DO
        print(self, fields.remlo());
    END;
    print(self, "};\n");

    print(self, "static " & const & var_name & "_t " & var_name & "={");
    WHILE initializer.size() > 0 DO
        print(self, initializer.remlo());
    END;
    print(self, "};\n");

    IF NOT var.const AND self.report_fault_used THEN (* See M3x86.m3 *)

        <* ASSERT self.no_return *>

        no_return(self);
        self.report_fault := NameT(var.name) & "_CRASH";
        IF NOT self.RTHooks_ReportFault_imported_or_declared THEN
            print(self, "void RTHooks__ReportFault(ADDRESS, WORD_T) M3_ATTRIBUTE_NO_RETURN;\n");
        END;
        print(self, "static void " & self.report_fault & "(WORD_T code) M3_ATTRIBUTE_NO_RETURN;\n");
        print(self, "static void " & self.report_fault & "(WORD_T code){RTHooks__ReportFault((ADDRESS)&" & NameT(var.name) & ",code);}");
    END;

    SuppressLineDirective(self, -1, "end_init");
END end_init;

PROCEDURE Segments_end_init(self: Segments_t; v: M3CG.Var) =
BEGIN
    end_init(self.self, v);
END Segments_end_init;

PROCEDURE init_to_offset(self: T; offset: ByteOffset) =
VAR pad := offset - self.current_offset;
BEGIN
    (* self.comment("init_to_offset offset=", IntToDec(offset)); *)

    <* ASSERT offset >= self.current_offset *>
    <* ASSERT pad >= 0 *>
    <* ASSERT self.current_offset >= 0 *>

    IF pad > 0 THEN
        end_init_helper(self);
        self.fields.addhi("char " & GenerateNameLocalText(self) & "[" & IntToDec(pad) & "];\n");
        initializer_addhi(self, Text_left_brace);
        FOR i := 1 TO pad DO
            initializer_addhi(self, "0 /* " & IntToDec(i) & " */ ");
        END;
        initializer_addhi(self, "}");
    END;
END init_to_offset;

PROCEDURE end_init_helper(self: T) =
BEGIN
    IF self.init_type_count > 0 THEN
        self.fields.addhi("[" & IntToDec(self.init_type_count) & "];\n");
        self.initializer.addhi("}");
    END;
    self.init_type_count := 0;
END end_init_helper;

PROCEDURE init_helper(self: T; offset: ByteOffset; type: CGType) =
BEGIN
(*
    IF debug_verbose THEN
      self.comment("init_helper offset:" & IntToDec(offset) & " type:"
        & cgtypeToText[type]);
    ELSIF debug THEN
      self.comment("init_helper");
    END;
*)
    init_to_offset(self, offset);
    IF offset = 0 OR self.init_type # type OR offset # self.current_offset THEN
        end_init_helper(self);
        self.fields.addhi(cgtypeToText[type] & " " & GenerateNameLocalText(self));
        initializer_addhi(self, Text_left_brace);
    END;
    INC(self.init_type_count);
    self.init_type := type;
    self.current_offset := offset + TargetMap.CG_Bytes[type];
END init_helper;

PROCEDURE adapt_c_init_type(READONLY value: Target.Int; type: CGType): CGType =
(* Ensure `type' is compatible with `value' when passed to the C compiler

The integer types supplied in calls to `init_int' are only intended to specify
the number of bytes necessary to hold the value.  The higher-level code does not
take into account the sign of the value, because it is not relevant to most
backends.  But the sign is relevant to the C compiler, so we have to account for
that here. *)
BEGIN
    (* If the value is outside the range of a given signed type, use the
    corresponding unsigned type instead.  Assert value is in range of the
    unsigned type. *)
    CASE type OF
    | CGType.Int8  =>
        IF TInt.GT(value, TInt.Max8) THEN
            <* ASSERT TInt.LE(value, TInt.Max8U) *>
            type := CGType.Word8
        END
    | CGType.Int16 =>
        IF TInt.GT(value, TInt.Max16) THEN
            <* ASSERT TInt.LE(value, TInt.Max16U) *>
            type := CGType.Word16
        END
    | CGType.Int32 =>
        IF TInt.GT(value, TInt.Max32) THEN
            <* ASSERT TInt.LE(value, TInt.Max32U) *>
            type := CGType.Word32
        END
    | CGType.Int64 =>
        IF TInt.GT(value, TInt.Max64) THEN
            <* ASSERT TInt.LE(value, TInt.Max64U) *>
            type := CGType.Word64
        END
    ELSE
        (* SKIP *)
    END;
    RETURN type
END adapt_c_init_type;

PROCEDURE init_int(
    self: T;
    offset: ByteOffset;
    READONLY value: Target.Int;
    type: CGType) =
BEGIN
    IF debug_verbose THEN
      self.comment("init_int offset:" & IntToDec(offset)
        & " value:" & TInt.ToText(value) & " type:" & cgtypeToText[type]);
    ELSIF debug THEN
      self.comment("init_int");
    END;
    type := adapt_c_init_type(value, type);
    init_helper(self, offset, type);
    (* TIntLiteral includes suffixes like T, ULL, UI64, etc. *)
    initializer_addhi(self, self.TIntLiteral(type, value));
END init_int;

PROCEDURE Segments_init_int(
    self: Segments_t;
    offset: ByteOffset;
    READONLY value: Target.Int;
    type: CGType) =
BEGIN
    init_int(self.self, offset, value, type);
END Segments_init_int;

PROCEDURE init_proc(self: T; offset: ByteOffset; p: M3CG.Proc) =
VAR proc := NARROW(p, Proc_t);
BEGIN
    IF debug_verbose THEN
      self.comment("init_proc offset:" & IntToDec(offset));
    ELSIF debug THEN
      self.comment("init_proc");
    END;
    init_helper(self, offset, CGType.Addr); (* FUTURE: better typing *)
    initializer_addhi(self, "(ADDRESS)&" & NameT(proc.name));
END init_proc;

PROCEDURE MarkUsed_proc(self: T; p: M3CG.Proc) =
VAR proc: Proc_t;
BEGIN

    <* ASSERT p # NIL *>
    <* ASSERT self.procs_pending_output # NIL *>

    proc := NARROW(p, Proc_t);
    IF proc.pending_output OR proc.output THEN RETURN END;
    proc.pending_output := TRUE;
    self.procs_pending_output.addhi(proc);
END MarkUsed_proc;

PROCEDURE MarkUsed_init_proc(self: MarkUsed_t; <*UNUSED*>offset: ByteOffset;
    p: M3CG.Proc) =
BEGIN
    MarkUsed_proc(self.self, p);
END MarkUsed_init_proc;

PROCEDURE Segments_init_proc(self: Segments_t; offset: ByteOffset; p: M3CG.Proc) =
BEGIN
    init_proc(self.self, offset, p);
END Segments_init_proc;

PROCEDURE init_label(self: T; <*UNUSED*>offset: ByteOffset; <*UNUSED*>value: Label) =
BEGIN
    self.comment("init_label");
    <* ASSERT FALSE *>
END init_label;

PROCEDURE Segments_init_label(self: Segments_t; offset: ByteOffset; value: Label) =
BEGIN
    init_label(self.self, offset, value);
    <* ASSERT FALSE *>
END Segments_init_label;

PROCEDURE init_var(self: T; offset: ByteOffset; v: M3CG.Var; bias: ByteOffset) =
VAR var := NARROW(v, Var_t);
    bias_text := "";
BEGIN
    IF debug_verbose THEN
      self.comment("init_var offset:" & IntToDec(offset));
    ELSIF debug THEN
      self.comment("init_var");
    END;
    init_helper(self, offset, CGType.Addr); (* FUTURE: better typing *)
    IF bias # 0 THEN
        bias_text := IntToDec(bias) & "+";
    END;
    initializer_addhi(self, bias_text & "(char*)&" & NameT(var.name));
END init_var;

PROCEDURE Segments_init_var(self: Segments_t; offset: ByteOffset; v: M3CG.Var; bias: ByteOffset) =
BEGIN
    init_var(self.self, offset, v, bias);
END Segments_init_var;

PROCEDURE init_offset(self: T; <*UNUSED*>offset: ByteOffset; <*UNUSED*>value: M3CG.Var) =
BEGIN
    self.comment("init_offset");
    <* ASSERT FALSE *>
END init_offset;

PROCEDURE Segments_init_offset(self: Segments_t; offset: ByteOffset; value: M3CG.Var) =
BEGIN
    init_offset(self.self, offset, value);
END Segments_init_offset;

CONST Printable = ASCII.AlphaNumerics
        + ASCII.Set{' ','!','@','#','$','%','^','&','*','(',')','-','_','='}
        + ASCII.Set{'+','[','{',']','}','|',';',':','"',',','<','.','>','/'}
        + ASCII.Set{'?','`','~' };
PROCEDURE init_chars(self: T; offset: ByteOffset; value: TEXT) =
VAR length := Text.Length(value);
    ch: CHAR;
    debug_ch: CHAR;
    debug_initializer := self.debug_initializer;
BEGIN

    <* ASSERT debug_initializer # NIL *>
    <* ASSERT debug_initializer.st = 0 *>
    <* ASSERT debug_initializer.sz = 0 *>

    IF length # 0 THEN

      FOR i := 0 TO length - 1 DO
        init_helper(self, offset + i, CGType.Word8);
        ch := Text.GetChar(value, i);
        debug_ch := ch;
        IF ch IN Printable THEN
            IF ch = '*' OR ch = '/' THEN (* Avoid breaking comment. *)
              debug_ch := '.';
            END;
            initializer_addhi(self, "'" & Text.Sub(value, i, 1) & "'");
        ELSE
            debug_ch := '.';
            initializer_addhi(self, IntToDec(ORD(ch)));
        END;
        debug_initializer.addhi(debug_ch);
      END;
    END;

    IF debug_verbose THEN
      self.comment("init_chars offset:" & IntToDec(offset) &
        " length:" & IntToDec(length) &
        " value:" &  Text.FromChars(SUBARRAY(debug_initializer.elem^, 0, debug_initializer.sz)));
    ELSIF debug THEN
      self.comment("init_chars");
    END;

    debug_initializer.sz := 0;
    debug_initializer.st := 0;

END init_chars;

PROCEDURE Segments_init_chars(self: Segments_t; offset: ByteOffset; value: TEXT) =
BEGIN
    init_chars(self.self, offset, value);
END Segments_init_chars;

PROCEDURE TIntToExpr(self: T; READONLY i: Target.Int): Expr_t =
VAR e := NEW(Expr_ConstantInt_t,
             expr_type := ExprType.ConstantInt,
             self := self,
             cgtype := Target.Integer.cg_type);
BEGIN
    e.minmax[Min] := i;
    e.minmax[Max] := i;
    e.minmax_valid := minMaxTrue;
    RETURN e;
END TIntToExpr;

PROCEDURE IntToExpr(self: T; i: INTEGER): Expr_t =
BEGIN
    RETURN TIntToExpr(self, IntToTInt(self, i));
END IntToExpr;

PROCEDURE TIntLiteral(self: T; type: CGType; READONLY i: Target.Int): TEXT =
<*FATAL Wr.Failure, Thread.Alerted*>
VAR ok1 := TRUE;
    ok2 := TRUE;
BEGIN
    CASE type OF
        | CGType.Int8   => ok1 := TInt.GE(i, TInt.Min8 );
                         (*ok2 := TInt.LE(i, TInt.Max8);*)
                           ok2 := TInt.LE(i, TWord.Max8);
        | CGType.Int16  => ok1 := TInt.GE(i, TInt.Min16);
                         (*ok2 := TInt.LE(i, TInt.Max16);*)
                           ok2 := TInt.LE(i, TWord.Max16);
        | CGType.Int32  => ok1 := TInt.GE(i, TInt.Min32);
                         (*ok2 := TInt.LE(i, TInt.Max32);*)
                           ok2 := TInt.LE(i, TWord.Max32);
        | CGType.Int64  => ok1 := TInt.GE(i, TInt.Min64);
                         (*ok2 := TInt.LE(i, TInt.Max64);*)
                           ok2 := TInt.LE(i, TWord.Max64);
        | CGType.Word8  => ok1 := TWord.LE(i, TWord.Max8);
        | CGType.Word16 => ok1 := TWord.LE(i, TWord.Max16);
        | CGType.Word32 => ok1 := TWord.LE(i, TWord.Max32);
        | CGType.Word64 => ok1 := TWord.LE(i, TWord.Max64);
        ELSE
            RTIO.PutText("TIntLiteral:invalid type=" & cgtypeToText[type] & "\n");
            RTIO.Flush();
            <* ASSERT FALSE *>
    END;
    IF NOT ok1 OR NOT ok2 THEN
        RTIO.PutText("TIntLiteral:type=" & cgtypeToText[type]
                     & " i=" & TInt.ToText(i)
                     & " ok1=" & BoolToText[ok1]
                     & " ok2=" & BoolToText[ok2] & "\n");
        RTIO.Flush();
        Wr.Flush(self.c);
        <* ASSERT ok1 *>
        (* There are tests that fail this and m3front allows it, with warnings. *)
        (* ASSERT ok2 *)
    END;
    (* The minimum is written as -MAX-1, there being no positive literal for
       its magnitude; parenthesized, or in x * -MAX-1 the C parser would
       subtract the 1 after multiplying (p227). *)
    IF type = CGType.Int32 AND TInt.EQ(i, TInt.Min32) THEN
        RETURN "(-" & intLiteralPrefix[type] & TInt.ToText(TInt.Max32) & intLiteralSuffix[type] & "-1)";
    ELSIF type = CGType.Int64 AND TInt.EQ(i, TInt.Min64) THEN
        RETURN "(-" & intLiteralPrefix[type] & TInt.ToText(TInt.Max64) & intLiteralSuffix[type] & "-1)";
    ELSE
        RETURN intLiteralPrefix[type] & TInt.ToText(i) & intLiteralSuffix[type];
    END;
END TIntLiteral;

PROCEDURE IntLiteral(self: T; type: CGType; i: INTEGER): TEXT =
BEGIN
    RETURN self.TIntLiteral(type, IntToTarget(self, i));
END IntLiteral;

PROCEDURE FloatLiteral(READONLY float: Target.Float): TEXT =
VAR suffix := '\000';
    cBuf, modulaBuf: ARRAY [0..BITSIZE(EXTENDED) + 1] OF CHAR;
    len := TFloat.ToChars(float, modulaBuf);
    j := 0;
    ch: CHAR;
BEGIN
(* 1.2e3 => 1.2e3F float/REAL
   1.2d3 => 1.2e3  double/LONGREAL
   1.2x3 => 1.2e3Q _Float128/EXTENDED, or long double/EXTENDED where
            that is binary128: gcc and clang read the Q suffix there as
            long double's or as a type of the same format
*)
    FOR i := 0 TO len - 1 DO
        ch := modulaBuf[i];
        IF ch = 'e' OR ch = 'E' THEN
            suffix := 'F';
        ELSIF ch = 'd' OR ch = 'D' THEN
            suffix := '\000';
            ch := 'e';
        ELSIF ch = 'x' OR ch = 'X' THEN
            (* suffix := 'L'; if actually using long double *)
            (* suffix := 'Q'; if actually using _Float128 *)
          IF Target.Extended.size = 128 THEN (* _Float128 *)
            suffix := 'Q';
          END;
          ch := 'e';
        END;
        cBuf[j] := ch;
        INC(j);
    END;
    IF suffix # '\000' THEN
        cBuf[j] := suffix;
        INC(j);
    END;
    RETURN Text.FromChars(SUBARRAY(cBuf, 0, j));
END FloatLiteral;

PROCEDURE init_float(self: T; offset: ByteOffset; READONLY float: Target.Float) =
VAR cg_type := TargetMap.Float_types[TFloat.Prec(float)].cg_type;
BEGIN
    IF debug_verbose THEN
      self.comment("init_float offset:" & IntToDec(offset) & " type:"
        & cgtypeToText[cg_type]);
    ELSIF debug THEN
      self.comment("init_float");
    END;
    init_helper(self, offset, cg_type);
    initializer_addhi(self, FloatLiteral(float));
END init_float;

PROCEDURE Segments_init_float(
    self: Segments_t; offset: ByteOffset; READONLY float: Target.Float) =
BEGIN
    init_float(self.self, offset, float);
END Segments_init_float;

(*------------------------------------------------------------ PROCEDUREs ---*)

PROCEDURE ReturnTypeText (self: T; cgtype: CGType; typeid: TypeUID; name: Name): TEXT =
(* The C result type of a procedure.  A procedure whose result type is
   RT0.ModulePtr returns ADDRESS.  Such a procedure may be called through
   an RT0.Binder value: module binders (m3front's Module.EmitDecl and
   BuildImportLink, RTLinkerX) and any procedure assigned to a Binder
   (p247).  RTLinker calls binders that way, and call_indirect calls a
   procedure value through a C type made from cgtypes alone,
   ADDRESS (__cdecl* )(INTEGER), so a binder must be defined with that type:
   calling a function through a pointer to a different function type is
   undefined in C and C++, and clang's -fsanitize=function reports it.
   The name "RT0__ModulePtr" is no such type: TypeText typedefs it to
   ADDRESS in a unit that has not declared RT0.ModulePtr, but a unit that
   has declared it, such as RTLinker.i3, makes it a pointer to the module
   record, so a binder's C type depended on the unit that defined it.
   TypeText is still called for its typedef, which later uses of the name
   in this unit may need. *)
VAR text := TypeText (self, cgtype, typeid, name);
BEGIN
    IF name = self.RT0_ModulePtr_id AND cgtype = CGType.Addr THEN
        RETURN cgtypeToText[cgtype] & " ";
    END;
    RETURN text;
END ReturnTypeText;

PROCEDURE import_procedure(
    self: T; name: Name; parameter_count: INTEGER;
    return_type: CGType; callingConvention: CallingConvention;
    return_typeid: TypeUID;
    return_typename: Name;
    external: BOOLEAN): M3CG.Proc =
VAR proc: Proc_t := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("import_procedure name:" & NameT(name)
            & " parameter_count:" & IntToDec(parameter_count)
            & " return_type:" & cgtypeToText[return_type]
            & " return_typeid:" & TypeIDToText(return_typeid)
            & " return_typename:" & TextOrNil(NameT(return_typename)));
    ELSIF debug THEN
        self.comment("import_procedure");
    END;

    ReplaceName (self, name);
    ReplaceName (self, return_typename);

    proc := NEW(Proc_t, name := name, parameter_count := parameter_count,
                return_type := return_type, imported := TRUE,
                external := external,
                return_type_text := ReturnTypeText (self, return_type, return_typeid, return_typename),
                callingConvention := callingConvention).Init(self);

    IF name = self.RTHooks_ReportFault_id THEN
        self.RTHooks_ReportFault_imported_or_declared := TRUE;
        no_return(self);
    ELSIF name = self.RTStack_ThrowM3Exc_id THEN
        proc.no_return := TRUE;
        no_return(self);
    END;
    SuppressLineDirective(self, parameter_count, "import_procedure parameter_count");
    self.param_proc := proc;
    self.param_count := 0;
    IF parameter_count = 0 THEN
        last_param(self);
    END;
    self.imported_procs.addhi(proc);
    RETURN proc;
END import_procedure;

PROCEDURE ProcNameOrNIL(proc: M3CG.Proc): TEXT =
BEGIN
    IF proc = NIL THEN
        RETURN "NIL";
    END;
    RETURN NameT(NARROW(proc, Proc_t).name);
END ProcNameOrNIL;

PROCEDURE declare_procedure (
  locals: Locals_t; name: Name;
  parameter_count: INTEGER; return_type: CGType;
  level: INTEGER; callingConvention: CallingConvention;
  exported: BOOLEAN; parent: M3CG.Proc;
  return_typeid: TypeUID; return_typename: Name): M3CG.Proc =
VAR self := locals.self;
    proc: Proc_t := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("declare_procedure name:" & NameT(name)
            & " parameter_count:" & IntToDec(parameter_count)
            & " return_type:" & cgtypeToText[return_type]
            & " exported:" & BoolToText[exported]
            & " level:" & IntToDec(level)
            & " parent:" & ProcNameOrNIL(parent)
            & " return_typeid:" & TypeIDToText(return_typeid)
            & " return_typename:" & TextOrNil(NameT(return_typename)));
    ELSIF debug THEN
        self.comment("declare_procedure");
    END;

    <* ASSERT level = 0 OR NOT exported *> (* nested functions cannot be exported *)

    ReplaceName (self, name);
    ReplaceName (self, return_typename);

    proc := NEW(Proc_t, name := name, parameter_count := parameter_count,
                return_type := return_type, level := level,
                return_type_text := ReturnTypeText (self, return_type, return_typeid, return_typename),
                callingConvention := callingConvention, exported := exported,
                parent := parent).Init(self);

    IF name = self.RTHooks_ReportFault_id THEN
        self.RTHooks_ReportFault_imported_or_declared := TRUE;
    END;
    self.param_proc := proc;
    self.param_count := 0;
    IF NOT self.in_proc THEN
        self.current_proc := proc;
    END;
    IF parameter_count = 0 THEN
        last_param(self);
    END;
    SuppressLineDirective(self, parameter_count, "declare_procedure parameter_count");
    self.declared_procs.addhi(proc);
    RETURN proc;
END declare_procedure;

PROCEDURE Locals_begin_block(self: Locals_t) =
VAR proc := self.self.current_proc;
    (*block := NEW(Block_t, parent_block := proc.current_block);*)
    block: Block_t;
BEGIN
    proc.blocks.addhi(block);
    proc.block_stack.addhi(block);
    proc.current_block := block;
END Locals_begin_block;

PROCEDURE Locals_end_block(self: Locals_t) =
VAR proc := self.self.current_proc;
BEGIN
    EVAL proc.block_stack.remhi();
    IF proc.block_stack.size() > 0 THEN
        proc.current_block := NARROW(proc.block_stack.gethi(), Block_t);
    ELSE
        proc.current_block := NIL;
    END;
END Locals_end_block;

PROCEDURE Locals_begin_procedure (locals: Locals_t; p: M3CG.Proc) =
VAR self := locals.self;
    proc := NARROW(p, Proc_t);
BEGIN
    IF debug_verbose THEN
        self.comment("Locals_begin_procedure:", NameT(proc.name));
    ELSIF debug THEN
        self.comment("Locals_begin_procedure");
    END;
    IF self.in_proc THEN (* TODO don't require this *)
        Err(self, "Locals_begin_procedure: in_proc; C backend requires "
            & "M3_FRONT_FLAGS = [\"-unfold_nested_procs\"] in config file");
    END;
    self.in_proc := TRUE;
    self.current_proc := proc;
    self.begin_block();
    <* ASSERT proc # NIL *>
    <* ASSERT p # NIL *>
    <* ASSERT self.current_proc = proc *>
END Locals_begin_procedure;

PROCEDURE Locals_start_try (locals: Locals_t) =
BEGIN
    locals.self.current_proc.has_try := TRUE;
END Locals_start_try;

<*NOWARN*>PROCEDURE Locals_landing_pad (locals: Locals_t; t: ZType; handler: Label;
                                     READONLY catches: ARRAY OF TypeUID) =
BEGIN
    locals.self.current_proc.has_try := TRUE;
END Locals_landing_pad;

PROCEDURE Locals_call_direct (locals: Locals_t; p: M3CG.Proc; <*UNUSED*>t: Type) =
BEGIN
    IF NARROW(p, Proc_t).is_setjmp AND locals.self.current_proc # NIL THEN
        locals.self.current_proc.calls_setjmp := TRUE;
    END;
END Locals_call_direct;

PROCEDURE Locals_end_procedure (locals: Locals_t; p: M3CG.Proc) =
VAR self := locals.self;
BEGIN
    self.comment("Locals_end_procedure");
    <* ASSERT self.in_proc *>
    <* ASSERT self.current_proc = p *>
    self.end_block();
    self.in_proc := FALSE;
    self.current_proc := NIL;
END Locals_end_procedure;

PROCEDURE begin_procedure(self: T; p: M3CG.Proc) =
VAR proc := NARROW(p, Proc_t);
    frame_name := proc.FrameName();
    frame_type := proc.FrameType();
    params := proc.params;
    struct := "";
BEGIN
    IF debug_verbose THEN
        self.comment("begin_procedure:", NameT(proc.name));
    ELSIF debug THEN
        self.comment("begin_procedure");
    END;

    <* ASSERT NOT self.in_proc *>
    self.in_proc := TRUE;
    self.current_proc := proc;

    (* declare frame type *)

    IF proc.forward_declared_frame_type THEN
        print(self, "struct " & frame_type & " {\n");

        (* add field to ensure frame not empty
         * This also helps initialization with {0} be legal C++, if the
         * the first member is enum, though C++11 {} is another solution,
         * as well as casting to the first member type, or ZeroMemory.
         * TODO only do this if necessary
         *)
        print(self, "ADDRESS _unused;\n");

        (* uplevel locals in frame *)

        FOR i := 0 TO proc.Locals_Size() - 1 DO
            WITH var = proc.Locals(i) DO
                IF var.up_level AND var.used THEN
                    print(self, var.InFrameDeclare() & ";\n");
                END;
            END;
        END;

        (* uplevel params in frame *) (* structs? *)

        FOR i := FIRST(params^) TO LAST(params^) DO
            WITH param = params[i] DO
                IF param.up_level AND param.used THEN
                    print(self, param.InFrameDeclare() & ";\n");
                END;
            END;
        END;
        print(self, "};\n");
    END;

    print(self, function_prototype(proc, FunctionPrototype_t.Define) & "\n{\n");

    (* declare and sometimes zero non-uplevel locals (including temporaries) *)

    FOR i := 0 TO proc.Locals_Size() - 1 DO
        WITH local = proc.Locals(i) DO

            (* ASSERT local.type # NIL *) (* TODO: unfortunately not *)

            IF (NOT local.up_level) AND local.used THEN
                (* backend generated locals need to be initialized
                 * Temporarily maybe, TODO:? structs too.
                 * TODO:? packed types need be initialized because
                 * m3fronts reads before write.
                 *)
                print(self, local.Declare());
                (* Always initialize all locals to avoid uninitialized variable issues in Release builds.
                   In Release mode (-O2/-O3), uninitialized locals cause undefined behavior. *)
                print(self, "={0};//always-init\n");
            END;
        END;
    END;

    (* ex_stack: the activation a catch clause hands to its landing pad.
       The catch stores it and jumps to the handler label, where landing_pad
       reads it, all within this function. *)

    IF proc.has_try THEN
        print(self, "void* _m3_caught=0;\n");
    END;

    (* ex_frame: the volatile local copies of parameters (Param_Shadowed),
       before any setjmp *)

    FOR i := FIRST(params^) TO LAST(params^) DO
        WITH param = params[i] DO
            IF param.used AND Param_Shadowed(param) THEN
                print(self, Var_Type(param) & " " & Var_Volatile(param) & Var_Name(param) & ";\n");
                print(self, VolatileTarget(param, Var_Name(param)) & "=" & Param_Name(param) & ";\n");
            END;
        END;
    END;

    (* declare and zero non-uplevel struct param values (uplevels are in the frame struct) *)

    IF NOT PassStructsByValue THEN
        FOR i := FIRST(params^) TO LAST(params^) DO
            WITH param = params[i] DO
                IF (NOT param.up_level) AND (param.cgtype = CGType.Struct) AND param.used THEN
                    print(self, Var_Type(param) & " " & Var_Volatile(param) & Var_Name(param) & ";\n");
                END;
            END;
        END;
    END;

    (* declare and zero frame of uplevels *)

    IF proc.forward_declared_frame_type THEN
        print(self, frame_type & " " & frame_name & "={0};\n");
    END;

    (* init/capture uplevel parameters and static_link (including struct values) *)

    IF proc.forward_declared_frame_type THEN
        FOR i := FIRST(params^) TO LAST(params^) DO
            WITH param = params[i] DO
                IF param.up_level AND param.used THEN
                    struct := "";
                    IF param.cgtype = CGType.Struct THEN
                        IF PassStructsByValue THEN
                            struct := "&";
                        ELSE
                            struct := "*";
                        END;
                    END;
                    print(self, VolatileTarget(param, frame_name & "." & Var_Name(param)) & "=" & struct & Param_Name(param) & ";\n");
                END;
            END;
        END;

        (* quash unused warning *) (* TODO cleanup -- only declare if needed *)
        print(self, frame_name & "._unused=(ADDRESS)&" & frame_name & ";\n");
    END;

    (* copy non-uplevel struct params from pointers to local value *)

    FOR i := FIRST(params^) TO LAST(params^) DO
        WITH param = params[i] DO
            IF (NOT PassStructsByValue) AND (NOT param.up_level) AND param.cgtype = CGType.Struct AND param.used THEN
                print(self, VolatileTarget(param, Var_Name(param)) & "=*" & Param_Name(param) & ";\n");
            END;
        END;
    END;

    (* Some Modula-3 functions with a return type contain infinite loops and no return.
     * Some compilers (Sun) error about this (not merely warn).
     *)
    proc.needs_return := (proc.return_type # CGType.Void);
END begin_procedure;

PROCEDURE VolatileTarget(param: Var_t; lhs: TEXT): TEXT =
(* The left side that copies a parameter into its local or frame slot, before
   any setjmp.  A volatile record cannot be the target of C++'s implicit
   copy assignment, so the copy goes through a non-volatile lvalue; the later
   accesses, after the setjmp, are volatile (load, store). *)
BEGIN
    IF param.cgtype = CGType.Struct AND Text.Length(Var_Volatile(param)) > 0 THEN
        RETURN "(*(" & Var_Type(param) & "*)&" & lhs & ")";
    END;
    RETURN lhs;
END VolatileTarget;

PROCEDURE end_procedure(self: T; p: M3CG.Proc) =
VAR proc := NARROW(p, Proc_t);
BEGIN
    self.comment("end_procedure");
    (*self.comment("end_procedure " & NameT(proc.name));*)
    self.in_proc := FALSE;
    self.current_proc := NIL;
    IF proc.needs_return THEN
      print(self, "return 0;\n"); (* 0 casts quietly to int, float, pointer, not struct *)
    END;
    print(self, "}");
END end_procedure;

PROCEDURE begin_block(self: T) =
(* marks the beginning of a nested anonymous block *)
BEGIN
    self.comment("begin_block");
(* pending import_procedure all moved up to global scope (and attaching locals to blocks instead of procs)
    print(self, "{");
*)
END begin_block;

PROCEDURE end_block(self: T) =
(* marks the ending of a nested anonymous block *)
BEGIN
    self.comment("end_block");
(* pending import_procedure all moved up to global scope
    print(self, "}");
*)
END end_block;

PROCEDURE note_procedure_origin(self: T; <*UNUSED*>p: M3CG.Proc) =
BEGIN
    self.comment("note_procedure_origin");
END note_procedure_origin;

(*------------------------------------------------------------ statements ---*)

PROCEDURE set_label(self: T; label: Label; <*UNUSED*>barrier: BOOLEAN) =
(* define 'label' to be at the current pc *)
VAR min := self.labels_min;
BEGIN
    self.comment("set_label");
    IF self.labels # NIL AND label >= self.labels_min AND label <= self.labels_max AND self.labels[label - min] THEN
        (* semicolon in case we fall off the function here:
           void F() { L: } is not legal but
           void F() { L:; } is, and means what you'd think the first means *)
        print(self, "L" & LabelToHex(label) & ":;\n");
    END;
END set_label;

PROCEDURE jump(self: T; label: Label) =
(* GOTO label *)
BEGIN
    self.comment("jump");
    print(self, "goto L" & LabelToHex(label) & ";\n");
END jump;

<*UNUSED*>TYPE internal_compare_t = RECORD
    op: CompareOp;
    left: Expr_t := NIL;
    right: Expr_t := NIL;
    value_valid := FALSE;
    value := FALSE;
    comment: TEXT := NIL;
    text: TEXT := NIL;
    cgtype := CGType.Void;
END;

(*PROCEDURE remove_comments(text: TEXT): TEXT =
BEGIN
    RETURN TextUtils.Substitute(TextUtils.Substitute(TextUtils.Substitute(text, "/*", ""), "*/", ""), "  ", " ");
END remove_comments;*)

PROCEDURE if_true(self: T; itype: IType; label: Label; frequency: Frequency) =
(* IF (s0.itype # 0) GOTO label; pop *)
BEGIN
    if_true_or_false(self, itype, label, frequency, TRUE);
END if_true;

PROCEDURE if_false(self: T; itype: IType; label: Label; frequency: Frequency) =
(* IF (s0.itype = 0) GOTO label; pop *)
BEGIN
    if_true_or_false(self, itype, label, frequency, FALSE);
END if_false;

PROCEDURE if_true_or_false(self: T; itype: IType; label: Label; frequency: Frequency; value: BOOLEAN) =
(* IF (s0.itype # 0) GOTO label; pop
   OR IF (s0.itype = 0) GOTO label; pop
*)
VAR s0 := cast(get(self, 0), itype);
BEGIN
    IF debug_verbose THEN
        self.comment("if_true_or_false " & BoolToText[value] & " type:" & cgtypeToText[itype]);
    ELSIF debug THEN
        self.comment("if_true_or_false");
    END;
    IF TRUE (* AvoidGccTypeRangeWarnings  *) THEN
        load_host_integer(self, itype, 0);
        self.if_compare(itype, ARRAY BOOLEAN OF CompareOp{CompareOp.EQ, CompareOp.NE}[value], label, frequency);
    ELSE
        pop(self);
        print(self, "if(" & ARRAY BOOLEAN OF TEXT{"!", ""}[value] & s0.CText() & ")goto L" & LabelToText(label) & ";\n");
    END;
END if_true_or_false;

PROCEDURE if_compare(self: T; ztype: ZType; op: CompareOp; label: Label; <*UNUSED*>frequency: Frequency) =
(* IF (s1.ztype op s0.ztype) GOTO label; pop(2) *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := cast(get(self, 1), ztype);
BEGIN
    IF debug_verbose THEN
        self.comment("if_compare " & "op:" & CompareOpName[op] & " type:" & cgtypeToText[ztype]);
    ELSIF debug THEN
        self.comment("if_compare");
    END;
    pop(self, 2);
    print(self, "if(m3_" & CompareOpName[op] & "(" & cgtypeToText[ztype]
        & ", " & s1.CText() & ", " & s0.CText()
        & "))goto L" & LabelToText(label) & ";\n");
END if_compare;

PROCEDURE case_jump(self: T; itype: IType; READONLY labels: ARRAY OF Label) =
(* "GOTO labels[s0.itype]; pop" with no range checking on s0.itype *)
VAR s0 := cast(get(self, 0), itype);
BEGIN
    self.comment("case_jump");
    print(self, "switch(" & s0.CText() & "){\n");
    IF CaseDefaultAssertFalse THEN
        print(self, "default:assert(!\"case_jump hit default\");\n");
    END;
    FOR i := FIRST(labels) TO LAST(labels) DO
        (* s0 is in range, so the last case may as well be the default: then
           the C compiler sees no path past the switch, which it otherwise
           takes to reach the end of a function that ends in a TYPECASE
           with no ELSE ("control reaches end of non-void function"). *)
        IF i = LAST(labels) AND NOT CaseDefaultAssertFalse THEN
            print(self, "case " & IntToDec(i) & ":default:goto L" & LabelToText(labels[i]) & ";\n");
        ELSE
            print(self, "case " & IntToDec(i) & ":goto L" & LabelToText(labels[i]) & ";\n");
        END;
    END;
    print(self, "}");
    pop(self);
END case_jump;

PROCEDURE exit_proc(self: T; type: CGType) =
(* Returns s0.type if type is not Void, otherwise returns no value. *)
VAR proc := self.current_proc;
    cast1, cast2, cast3, cast4 := "";
BEGIN
    self.comment("exit_proc");
    <* ASSERT self.in_proc *>
    <* ASSERT proc # NIL *>
    (* is_RTException_Raise implies no_return; the no_return path below
       handles it correctly by skipping return-statement emission. *)
    IF proc.no_return THEN
        <* ASSERT proc.exit_proc_skipped = 0 *>
        <* ASSERT type = CGType.Void  *>
        INC(proc.exit_proc_skipped);
        RETURN;
    END;
    proc.needs_return := FALSE;
    IF type = CGType.Void THEN
        IF NOT proc.is_RTHooks_Raise THEN
            print(self, "return;\n");
        END;
    ELSE
        (* TODO Is the cast avoidable? *)
        IF type = CGType.Addr OR (NOT ReturnStructsByValue AND type = CGType.Struct) THEN
            cast1 := "(";
            cast2 := proc.return_type_text;
            cast3 := ")(";
            cast4 := ")";
        END;
        print(self, "return " & cast1 & cast2 & cast3 & get(self).CText() & cast4 & ";\n");
        pop(self);
    END;
END exit_proc;

(*------------------------------------------------------------ load/store ---*)

PROCEDURE address_plus_offset(in: TEXT; in_offset: INTEGER): Expr_t =
VAR pre := "("; post := ")";
BEGIN
    IF in_offset # 0 THEN
        pre := "((" & IntToDec(in_offset) & ")+(char*)(";
        post := "))";
    END;
    RETURN CTextToExpr(pre & in & post);
END address_plus_offset;

PROCEDURE Variable(self: T; var: Var_t): Expr_t =
VAR expr := NEW(Expr_Variable_t,
                expr_type := ExprType.Variable,
                var := var,
                cgtype := var.cgtype,
                typeid := var.typeid,
                current_proc := self.current_proc);
BEGIN
(* TODO: subranges *)
    expr.minmax_valid := minMaxPossiblyValidForType[var.cgtype];
    expr.minmax := typeMinMax[var.cgtype];
    RETURN expr;
END Variable;

PROCEDURE AddressOf(expr: Expr_t): Expr_t =
(* TODO VAR type: Type_t; *)
BEGIN
    (* TODO EVAL ResolveType(expr.typeid, type); *)
    RETURN NEW(Expr_t,
               expr_type := ExprType.AddressOf,
               cgtype := CGType.Addr,
               points_to_cgtype := expr.cgtype,
               refers_to_typeid := expr.typeid,
               (* TODO refers_to_type := expr.type, *)
               left := expr,
               c_unop_text := "&"
               (* TODO c_unop_text := "(void* )&" *)
               (* c_unop_text := "(ADDRESS)&" *)
               );
END AddressOf;

PROCEDURE Deref(expr: Expr_t): Expr_t =
BEGIN
    RETURN
        NEW(Expr_t,
            expr_type := ExprType.Deref,
            cgtype := expr.points_to_cgtype,
            typeid := expr.refers_to_typeid,
            left := expr,
            c_unop_text := "*");
END Deref;

PROCEDURE follow_static_link(current_proc: Proc_t; var: Var_t): TEXT =
VAR current_level := 0;
    var_proc: Proc_t := NIL;
    var_level := 0;
    static_link := "";
BEGIN
    <* ASSERT var # NIL *>
    <* ASSERT current_proc # NIL *>
    current_level := current_proc.level;
    var_proc := var.proc;

    IF var_proc = NIL OR var.up_level = FALSE (*OR var.is_static_link*) THEN
        RETURN  "";
    END;
    var_level := var_proc.level;
    IF current_level = var_level THEN
        RETURN var_proc.FrameName() & ".";
    END;
    (* You cannot access the variables of a nested function, only a containing function. *)
    <* ASSERT var_level <= current_level *>
    FOR i := var_level + 1 TO current_level DO
        static_link := static_link & "_static_link->";
    END;
    RETURN static_link;
END follow_static_link;

PROCEDURE VLoad(address: Expr_t; mtype: MType; type_text: TEXT := NIL): Expr_t =
(* The mtype value at address, a volatile automatic or part of one, read
   once through m3_vload_T (#1683), and cast to type_text if given (the
   variable's own C type, when the whole variable is read).  Struct values
   are not read this way: a volatile struct can't be copied by value in
   C++. *)
VAR t := cgtypeToText[mtype];
    c_text := "m3_vload_" & t & "((volatile " & t & "*)" & address.CText() & ")";
    expr: Expr_t;
BEGIN
    IF type_text # NIL THEN
        c_text := "((" & type_text & ")" & c_text & ")";
    END;
    expr := CTextToExpr(c_text);
    expr.cgtype := mtype;
    RETURN expr;
END VLoad;

PROCEDURE load(self: T; v: M3CG.Var; offset: ByteOffset; in_mtype: MType; out_ztype: ZType) =
(* push; s0.ztype := Mem [ ADR(var) + offset ].mtype; The only allowed (mtype->ztype) conversions
   are {Int,Word}{8,16} -> {Int,Word}{32,64} and {Int,Word}32 -> {Int,Word}64.
   The source type, mtype, determines whether the value is sign-extended or
   zero-extended. *)
VAR var := NARROW(v, Var_t);
    expr := Variable(self, var);
    volatile: BOOLEAN;
BEGIN
    IF debug_verbose THEN
      self.comment("load var:", Var_Name(var),
        " offset:" & IntToDec(offset),
        " in_mtype:" & cgtypeToText[in_mtype] &
        " out_ztype:" & cgtypeToText[out_ztype]);
    ELSIF debug THEN
      self.comment("load");
    END;

    IF FALSE THEN
        IF NOT in_mtype = var.cgtype THEN
            RTIO.PutText("load in_mtype:" & cgtypeToText[in_mtype] & " var.cgtype:" & cgtypeToText[var.cgtype]);
            RTIO.Flush();
            <* ASSERT in_mtype = var.cgtype *>
        END;
    END;
    volatile := Text.Length(Var_Volatile(var)) > 0 AND in_mtype # CGType.Struct;
    IF self.once[self.op_index] THEN
        expr := AddressOf(expr);
        IF offset # 0 THEN
            expr := cast(expr, type := CGType.Addr);
            expr := paren(NEW(Expr_t, right := expr, left := IntToExpr(self, offset), c_binop_text := "+"));
        END;
        expr := LoadOnce(expr, in_mtype);
    ELSIF offset # 0 OR var.cgtype # in_mtype THEN
        expr := AddressOf(expr);
        IF offset # 0 THEN
            expr := cast(expr, type := CGType.Addr);
            (* parenthesised: a caller may cast the sum, and a cast binds tighter than + *)
        expr := paren(NEW(Expr_t, right := expr, left := IntToExpr(self, offset), c_binop_text := "+"));
        END;
        expr := cast(expr, type := CGType.Addr, type_text := Var_Volatile(var) & cgtypeToText[in_mtype] & "*");
        IF volatile THEN
            expr := VLoad(expr, in_mtype);
        ELSE
            expr := Deref(expr);
        END;
    ELSIF volatile THEN
        IF var.type_text # NIL THEN
            expr := VLoad(AddressOf(expr), in_mtype, var.type_text);
        ELSE
            expr := VLoad(AddressOf(expr), in_mtype);
        END;
    END;
    IF in_mtype # out_ztype THEN
        expr := cast(expr, out_ztype);
    END;
    push(self, out_ztype, expr);
END load;

PROCEDURE store_helper(self: T; in: TEXT; in_ztype: ZType; out_address: TEXT; out_offset: INTEGER; out_mtype: MType; volatile := "") =
BEGIN
    <* ASSERT CG_Bytes[in_ztype] >= CG_Bytes[out_mtype] *>
    print(self, "(*(" & volatile & cgtypeToText[out_mtype] & "*)" & address_plus_offset(out_address, out_offset).CText() & ")=(" & cgtypeToText[in_ztype] & ")(" & in & ");\n");
END store_helper;

PROCEDURE store(self: T; v: M3CG.Var; offset: ByteOffset; ztype: ZType; mtype: MType) =
(* Mem [ ADR(var) + offset ].mtype := s0.ztype; pop *)
VAR var := NARROW(v, Var_t);
    s0 := cast(get(self, 0), ztype);
BEGIN
    IF debug_verbose THEN
      self.comment("store var:", Var_Name(var),
        " offset:" & IntToDec(offset),
        " ztype:" & cgtypeToText[ztype] &
        " mtype:" & cgtypeToText[mtype]);
    ELSIF debug THEN
      self.comment("store");
    END;
    pop(self);
    store_helper(self, s0.CText(), ztype, "&" & follow_static_link(self.current_proc, var) & NameT(var.name), offset, mtype,
                 Var_Volatile(var));
END store;

PROCEDURE load_address(self: T; v: M3CG.Var; offset: ByteOffset) =
(* push; s0.A := ADR(var) + offset *)
VAR var := NARROW(v, Var_t);
    expr: Expr_t := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("load_address var:", Var_Name(var),
            " offset:", IntToDec(offset));
    ELSIF debug THEN
        self.comment("load_address");
    END;
    expr := AddressOf(Variable(self, var));
    IF offset # 0 OR Text.Length(Var_Volatile(var)) > 0 THEN
        (* also for a volatile variable: its address is a volatile pointer,
           which C++ does not convert implicitly to the ADDRESS (or void* )
           that takes it *)
        expr := cast(expr, type := CGType.Addr);
    END;
    IF offset # 0 THEN
        (* parenthesised: a caller may cast the sum, and a cast binds tighter than + *)
        expr := paren(NEW(Expr_t, right := expr, left := IntToExpr(self, offset), c_binop_text := "+"));
    END;
    push(self, CGType.Addr, expr);
END load_address;

PROCEDURE load_indirect(self: T; offset: ByteOffset; mtype: MType; ztype: ZType) =
(* s0.ztype := Mem [s0.A + offset].mtype  *)
VAR expr := get(self);
BEGIN
    IF debug_verbose THEN
      self.comment("load_indirect",
        " offset:" & IntToDec(offset),
        " mtype:" & cgtypeToText[mtype] &
        " ztype:" & cgtypeToText[ztype]);
    ELSIF debug THEN
      self.comment("load_indirect");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self);
    IF offset # 0 THEN
        expr := cast(expr, type := CGType.Addr); (* might be redundant *)
        (* parenthesised: a caller may cast the sum, and a cast binds tighter than + *)
        expr := paren(NEW(Expr_t, right := expr, left := IntToExpr(self, offset), c_binop_text := "+"));
    END;
    IF self.once[self.op_index] THEN
        expr := LoadOnce(expr, mtype);
    ELSE
        expr := CastAndDeref(expr, type := CGType.Addr, type_text := cgtypeToText[mtype] & "*"); (* cast might be redundant *)
    END;
    IF mtype # ztype THEN
        expr := cast(expr, ztype);
    END;
    expr.cgtype := ztype;
    push(self, ztype, expr);
END load_indirect;

PROCEDURE LoadOnce(address: Expr_t; mtype: MType): Expr_t =
(* The value at address, that the C compiler may not load again: MarkOnce. *)
CONST Macro = ARRAY BOOLEAN OF TEXT{"m3_once(", "m3_once_volatile("};
VAR expr := CTextToExpr(Macro[mtype IN Floats] & cgtypeToText[mtype] & ", " & address.CText() & ")");
BEGIN
    expr.cgtype := mtype;
    RETURN expr;
END LoadOnce;

PROCEDURE store_indirect(self: T; offset: ByteOffset; ztype: ZType; mtype: MType) =
(* Mem [s1.A + offset].mtype := s0.ztype; pop (2) *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := get(self, 1);
BEGIN
    IF debug_verbose THEN
      self.comment("store_indirect ",
        " offset:" & IntToDec(offset),
        " ztype:" & cgtypeToText[ztype],
        " mtype:" & cgtypeToText[mtype]);
    ELSIF debug THEN
      self.comment("store_indirect");
    END;

    pop(self, 2);
    store_helper(self, s0.CText(), ztype, s1.CText(), offset, mtype);
END store_indirect;

(*-------------------------------------------------------------- literals ---*)

PROCEDURE load_nil(self: T) =
(* push; s0.A := NIL *)
BEGIN
    IF debug THEN
      self.comment("load_nil");
    END;
    push(self, CGType.Addr, CTextToExpr("0")); (* UNDONE NULL or (ADDRESS)0? *)
END load_nil;

<*UNUSED*>PROCEDURE TIntInc(self: T; i: Target.Int): Target.Int =
VAR j: Target.Int;
BEGIN
    IF NOT TInt.Add(i, TInt.One, j) THEN
        Err(self, "failed to increment target integer");
    END;
    RETURN j;
END TIntInc;

CONST IntToTInt = IntToTarget;

PROCEDURE IntToTarget(self: T; i: INTEGER): Target.Int =
VAR j: Target.Int;
BEGIN
    IF NOT TInt.FromInt(i, j) THEN
        Err(self, "failed to convert host integer to target integer");
    END;
    RETURN j;
END IntToTarget;

PROCEDURE load_host_integer(self: T; type: IType; i: INTEGER) =
BEGIN
    IF debug_verbose THEN
        comment(self, "load_host_integer:", IntToDec(i));
    ELSIF debug THEN
        comment(self, "load_host_integer");
    END;
    self.load_integer(type, IntToTarget(self, i));
END load_host_integer;

PROCEDURE load_target_integer(self: T; type: IType; READONLY readonly_i: Target.Int) =
(* push; s0.type := i *)
VAR i := readonly_i;
    expr: Expr_t;
    size := cgtypeSizeBytes[type];
    signed   := cgtypeIsSignedInt[type];
    unsigned := cgtypeIsUnsignedInt[type];
BEGIN
    IF debug THEN
      self.comment("load_integer");
    END;
    <* ASSERT signed OR unsigned *>
    (* The value's bits are what matter: a word may come as the negative
       integer with the same bits, such as -8 for the mask 16_FF..F8 (p280).
       Use the value those bits have in the type. *)
    IF unsigned THEN TIntN.ZeroExtend(i, size)
    ELSE TIntN.SignExtend(i, size) END;
    expr := CTextToExpr(self.TIntLiteral(type, i));
    expr.minmax_valid[Min] := TRUE;
    expr.minmax_valid[Max] := TRUE;
    expr.cgtype := type;
    expr.minmax[Min] := i;
    expr.minmax[Max] := i;
    expr := cast(expr, type);
    expr.cgtype := type;
    (* TIntLiteral includes suffixes like U, ULL, UI64, etc. *)
    push(self, type, expr);
END load_target_integer;

PROCEDURE load_float(self: T; type: RType; READONLY float: Target.Float) =
(* push; s0.type := float *)
BEGIN
    IF debug THEN
      self.comment("load_float");
    END;
    (* FloatLiteral includes suffixes like "F" for float, "" for double, "L" for long double "Q" for _Float128 *)
    push(self, type, cast(CTextToExpr(FloatLiteral(float)), type));
END load_float;

(*------------------------------------------------------------ arithmetic ---*)

(*
PROCEDURE InternalTransferMinMax2(
    from: Expr_t;
    from_valid: BOOLEAN;
    READONLY from_value: Target.Int;
    to: Expr_t;
    VAR to_valid: BOOLEAN;
    VAR to_value: Target.Int): BOOLEAN =
VAR from_type     := from.cgtype;
    from_signed   := cgtypeIsSignedInt[from_type];
    from_unsigned := cgtypeIsUnsignedInt[from_type];
    to_type       := to.cgtype;
    to_signed     := cgtypeIsSignedInt[to_type];
    to_unsigned   := cgtypeIsUnsignedInt[to_type];
BEGIN
    RETURN FALSE;
    <* ASSERT NOT (from_signed AND from_unsigned) *>
    <* ASSERT NOT (to_signed AND to_unsigned) *>
    <* ASSERT to_signed OR to_unsigned *>
    to_valid := from_valid;
    IF NOT from_valid THEN
        to_value := from_value;
        RETURN TRUE; (* micro optimize; FALSE makes more sense but TRUE is ok *)
    END;
    <* ASSERT from_signed OR from_unsigned *>
    IF NOT TIntExtendOrTruncate(from_value, to_type, to_value) THEN
        RETURN FALSE;
    END;
    IF from_unsigned AND to_signed THEN
        RETURN TRUE;
    END;
END InternalTransferMinMax2;
*)

(*
PROCEDURE InternalTransferMinMax1(from, to: Expr_t; minOrMax: MinOrMax): BOOLEAN =
BEGIN
    RETURN FALSE;
    RETURN InternalTransferMinMax2(
        from,
        from.minmax_valid[minOrMax],
        from.minmax[minOrMax],
        to,
        to.minmax_valid[minOrMax],
        to.minmax[minOrMax]);
END InternalTransferMinMax1;
*)

PROCEDURE TransferMinMax(<* UNUSED *> from: Expr_t; to: Expr_t) =
BEGIN
    to.minmax_valid := minMaxFalse;
    RETURN;
(*
    IF NOT cgtypeIsInteger[to.cgtype] THEN
        to.minmax_valid := minMaxFalse;
        RETURN;
    END;
    IF from.cgtype = to.cgtype THEN
        to.minmax := from.minmax;
        to.minmax_valid := from.minmax_valid;
        RETURN;
    END;
    IF NOT InternalTransferMinMax1(from, to, Min)
            OR NOT InternalTransferMinMax1(from, to, Max) THEN
        (* punt and extend range arbitrarily; this could be better *)
        to.minmax := typeMinMax[to.cgtype];
    END;
*)
END TransferMinMax;

PROCEDURE cast(expr: Expr_t; type: CGType := CGType.Void; type_text: TEXT := NIL): Expr_t =
VAR e := NEW(Expr_Cast_t, cgtype := type, type_text := type_text, left := expr);
BEGIN
    <* ASSERT type # CGType.Void *>
    (* ASSERT (type = CGType.Void) # (type_text = NIL) *)
    (* casts are either truncating or sign extending or zero extending *)
    TransferMinMax(expr, e);
    RETURN e;
END cast;

<*UNUSED*>PROCEDURE old_Cast(expr: Expr_t; type: CGType := CGType.Void; type_text: TEXT := NIL): Expr_t =
BEGIN
    <* ASSERT (type = CGType.Void) # (type_text = NIL) *>
    RETURN NEW(Expr_Cast_t, cgtype := type, type_text := type_text, left := expr);
END old_Cast;

PROCEDURE CastAndDeref(expr: Expr_t; type: CGType := CGType.Void; type_text: TEXT := NIL): Expr_t =
BEGIN
    <* ASSERT type # CGType.Void *>
    RETURN Deref(cast(expr, type, type_text));
END CastAndDeref;

PROCEDURE op1(self: T; type: CGType; name, op: TEXT) =
(* unary operation *)
VAR s0 := cast(get(self, 0), type);
    expr: Expr_t;
BEGIN
    <* ASSERT type # CGType.Void *>
    self.comment(name);
    pop(self, 1);
    IF Wraps(type, op) THEN
        (* -x as 0 - x in the unsigned type (see Wraps); not unary minus on
           an unsigned operand, which MSVC warns about (C4146) *)
        expr := NEW(Expr_t, left := cast(CTextToExpr("0"), Unsigned(type)),
                    right := cast(s0, Unsigned(type)), c_binop_text := "-");
    ELSE
        expr := NEW(Expr_t, left := s0, c_unop_text := op);
    END;
    push(self, type, cast(expr, type));
END op1;

(* Modula-3 integer arithmetic wraps around on overflow (FloatMode leaves
   IntOverflow to the implementation, and CM3 ignores it), but C's signed
   overflow is undefined, which an optimizer may exploit and gcc warns
   about when it folds constants (p137 on a 32-bit target).  So signed +,
   -, * and negation are done in the unsigned type of the same width,
   where C defines the wraparound, and the result cast back: the same
   machine code.  Arithmetic types are 32 or 64 bits, so the unsigned
   operands are not promoted to int. *)
PROCEDURE Wraps(type: CGType; op: TEXT): BOOLEAN =
BEGIN
    RETURN cgtypeIsSignedInt[type]
       AND (Text.Equal(op, "+") OR Text.Equal(op, "-") OR Text.Equal(op, "*"));
END Wraps;

PROCEDURE Unsigned(type: CGType): CGType =
(* the unsigned type of the signed integer type's width: each signed type
   follows its unsigned twin in CGType *)
BEGIN
    <* ASSERT cgtypeIsSignedInt[type] *>
    RETURN VAL(ORD(type) - 1, CGType);
END Unsigned;

TYPE TIntOp2_t = PROCEDURE (READONLY a, b: Target.Int; VAR i: Target.Int): BOOLEAN;
TYPE TFloatOp2_t = PROCEDURE (READONLY a, b: Target.Float; VAR f: Target.Float): BOOLEAN;

TYPE TIntExtendOrTruncate_t = PROCEDURE (READONLY in: Target.Int; byte_size: CARDINAL; VAR out: Target.Int): BOOLEAN;

<* UNUSED *> PROCEDURE TIntExtendOrTruncate(READONLY in: Target.Int; type: CGType; VAR out: Target.Int): BOOLEAN =
VAR size := CG_Bytes[type];
    signed   := cgtypeIsSignedInt[type];
    unsigned := cgtypeIsUnsignedInt[type];
BEGIN
    <* ASSERT signed OR unsigned *>
    RETURN ((ARRAY BOOLEAN OF TIntExtendOrTruncate_t{TWord.Truncate, TInt.Extend})[signed])(in, size, out);
END TIntExtendOrTruncate;

PROCEDURE
op2(
    self: T;
    type: CGType;
    name: TEXT;
    op: TEXT;
    <*UNUSED*>intOp: TIntOp2_t := TInt.Add;
    <*UNUSED*>floatOp: TFloatOp2_t := TFloat.Add
    ) =
(* binary operation *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
    expr: Expr_t;
BEGIN
    <* ASSERT type # CGType.Void *>
    self.comment(name);
    pop(self, 2);
    IF Wraps(type, op) THEN
        expr := NEW(Expr_t, left := cast(s1, Unsigned(type)),
                    right := cast(s0, Unsigned(type)), c_binop_text := op);
    ELSE
        expr := NEW(Expr_t, left := s1, right := s0, c_binop_text := op);
    END;
    expr := cast(expr, type);
    expr.minmax_valid := minMaxPossiblyValidForType[type];
    expr.minmax := typeMinMax[type];
    push(self, type, expr);
END op2;

PROCEDURE compare(self: T; ztype: ZType; itype: IType; op: CompareOp) =
(* s1.itype := (s1.ztype op s0.ztype); pop *)
VAR s0 := get(self, 0);
    s1 := get(self, 1);
    cast1 := "";
    cast2 := "";
BEGIN
    <* ASSERT ztype # CGType.Void *>
    IF debug_verbose THEN
        self.comment("compare " & "op:" & CompareOpName[op] & " type:" & cgtypeToText[ztype]);
    ELSIF debug THEN
        self.comment("compare");
    END;
    pop(self, 2);
    IF ztype = CGType.Addr THEN
        cast1 := "((ADDRESS)";
        cast2 := ")";
    END;
    IF TRUE (* AvoidGccTypeRangeWarnings *) THEN
        push(self, itype, cast(CTextToExpr("m3_" & CompareOpName[op] & "(" & cgtypeToText[ztype] & ", " & cast1 & s1.CText() & cast2 & ", " & cast1 & s0.CText() & cast2 & ")"), itype));
    ELSE
        push(self, itype, cast(CTextToExpr(s1.CText() & CompareOpC[op] & s0.CText()), itype));
    END;
END compare;

PROCEDURE add(self: T; type: AType) =
(* s1.type := s1.type + s0.type; pop *)
BEGIN
    <* ASSERT type # CGType.Void *>
    op2(self, type, "add", "+", TInt.Add, TFloat.Add);
END add;

PROCEDURE subtract(self: T; type: AType) =
(* s1.type := s1.type - s0.type; pop *)
BEGIN
    op2(self, type, "subtract", "-", TInt.Subtract, TFloat.Subtract);
END subtract;

PROCEDURE multiply(self: T; type: AType) =
(* s1.type := s1.type * s0.type; pop *)
BEGIN
    op2(self, type, "multiply", "*", TInt.Multiply, TFloat.Multiply);
END multiply;

PROCEDURE divide(self: T; type: RType) =
(* s1.type := s1.type / s0.type; pop *)
BEGIN
    op2(self, type, "divide", "/");
END divide;

PROCEDURE div(self: T; type: IType; a, b: Sign) =
(* s1.type := s1.type DIV s0.type; pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug THEN
      self.comment("div");
    END;
    pop(self, 2);
    IF ((a = b) AND (a # Sign.Unknown)) OR cgtypeIsUnsignedInt[type] THEN
        push(self, type, cast(CTextToExpr(s1.CText() & "/" & s0.CText()), type));
    ELSE
        push(self, type, cast(CTextToExpr("m3_div_" & cgtypeToText[type] & "(" & s1.CText() & ", " & s0.CText() & ")"), type));
    END;
END div;

PROCEDURE mod(self: T; type: IType; a, b: Sign) =
(* s1.type := s1.type MOD s0.type; pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug THEN
      self.comment("mod");
    END;
    pop(self, 2);
    IF ((a = b) AND (a # Sign.Unknown)) OR cgtypeIsUnsignedInt[type] THEN
        push(self, type, cast(CTextToExpr(s1.CText() & "%" & s0.CText()), type));
    ELSE
        push(self, type, cast(CTextToExpr("m3_mod_" & cgtypeToText[type] & "(" & s1.CText() & ", " & s0.CText() & ")"), type));
    END;
END mod;

PROCEDURE negate(self: T; type: AType) =
(* s0.type := - s0.type *)
BEGIN
    op1(self, type, "negate", "-");
END negate;

PROCEDURE abs(self: T; type: AType) =
(* s0.type := ABS (s0.type) (noop on Words) *)
VAR s0 := cast(get(self, 0), type);
BEGIN
    IF debug THEN
      self.comment("abs");
    END;
    pop(self);
    push(self, type, CTextToExpr("m3_abs_" & cgtypeToText[type] & "(" & s0.CText() & ")"));
END abs;

PROCEDURE max(self: T; type: ZType) =
(* s1.type := MAX (s1.type, s0.type); pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug THEN
      self.comment("max");
    END;
    pop(self, 2);
    push(self, type, CTextToExpr("m3_max_" & cgtypeToText[type] & "(" & s0.CText() & ", " & s1.CText() & ")"));
END max;

PROCEDURE min(self: T; type: ZType) =
(* s1.type := MIN (s1.type, s0.type); pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug THEN
      self.comment("min");
    END;
    pop(self, 2);
    push(self, type, CTextToExpr("m3_min_" & cgtypeToText[type] & "(" & s0.CText() & ", " & s1.CText() & ")"));
END min;

PROCEDURE cvt_int(self: T; from_float_type: RType; to_integer_type: IType; op: ConvertOp) =
(* s0.itype := ROUND(s0.rtype) *)
VAR s0 := cast(get(self, 0), from_float_type);
BEGIN
    IF debug THEN
      self.comment("cvt_int");
    END;
    pop(self);
    push(self, to_integer_type, cast(CTextToExpr("m3_" & ConvertOpName[op] & "(" & s0.CText() & ")"), to_integer_type));
END cvt_int;

PROCEDURE cvt_float(self: T; from_arithmetic_type: AType; to_float_type: RType) =
(* s0.rtype := ROUND(s0.atype) *)
VAR s0 := cast(get(self, 0), from_arithmetic_type);
BEGIN
    IF debug THEN
      self.comment("cvt_float");
    END;
    (* UNDONE is this correct? *)
    pop(self);
    push(self, to_float_type, cast(s0, to_float_type));
END cvt_float;

(*------------------------------------------------------------------ sets ---*)

PROCEDURE set_op3(self: T; byte_size: ByteSize; op: TEXT) =
(* s2.B := s1.B op s0.B; pop(3) *)
VAR s0 := cast(get(self, 0), CGType.Addr);
    s1 := cast(get(self, 1), CGType.Addr);
    s2 := cast(get(self, 2), CGType.Addr);
    target_word_bytes := Target.Word.bytes;
BEGIN
    self.comment(op);
    <* ASSERT (byte_size MOD target_word_bytes) = 0 *>
    pop(self, 3);
    print(self, "m3_" & op & "(" & IntToDec(byte_size DIV target_word_bytes) & ",(WORD_T*)" & s0.CText() & ",(WORD_T*)" & s1.CText() & ",(WORD_T*)" & s2.CText() & ");\n");
END set_op3;

PROCEDURE set_union(self: T; byte_size: ByteSize) =
(* s2.B := s1.B + s0.B; pop(3) *)
BEGIN
    set_op3(self, byte_size, "set_union");
END set_union;

PROCEDURE set_difference(self: T; byte_size: ByteSize) =
(* s2.B := s1.B - s0.B; pop(3) *)
BEGIN
    set_op3(self, byte_size, "set_difference");
END set_difference;

PROCEDURE set_intersection(self: T; byte_size: ByteSize) =
(* s2.B := s1.B * s0.B; pop(3) *)
BEGIN
    set_op3(self, byte_size, "set_intersection");
END set_intersection;

PROCEDURE set_sym_difference(self: T; byte_size: ByteSize) =
(* s2.B := s1.B / s0.B; pop(3) *)
BEGIN
    set_op3(self, byte_size, "set_sym_difference");
END set_sym_difference;

PROCEDURE set_member(self: T; <*UNUSED*>byte_size: ByteSize; type: IType) =
(* s1.type := (s0.type IN s1.B); pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), CGType.Addr, "SET");
BEGIN
    IF debug THEN
      self.comment("set_member");
    END;
    pop(self, 2);
    push(self, type, cast(CTextToExpr("m3_set_member(" & s0.CText() & ", " & s1.CText() & ")"), type));
END set_member;

PROCEDURE set_compare(self: T; byte_size: ByteSize; op: CompareOp; type: IType) =
(* s1.type := (s1.B op s0.B); pop *)
VAR swap := (op IN SET OF CompareOp{CompareOp.GT, CompareOp.GE});
    s0 := cast(get(self, ORD(swap)), CGType.Addr, "SET");
    s1 := cast(get(self, ORD(NOT swap)), CGType.Addr, "SET");
    target_word_bytes := Target.Word.bytes;
    eq := ARRAY BOOLEAN OF TEXT{"!=0", "==0"}[op = CompareOp.EQ]; (* memcmp *)
BEGIN
    IF debug THEN
      self.comment("set_compare");
    END;
    <* ASSERT (byte_size MOD target_word_bytes) = 0 *>
    pop(self, 2);
    IF swap THEN
        IF op = CompareOp.GE THEN
            op := CompareOp.LE;
        ELSIF op = CompareOp.GT THEN
            op := CompareOp.LT;
        END;
    END;
    IF op IN SET OF CompareOp{CompareOp.LT, CompareOp.LE} THEN
        byte_size := byte_size DIV target_word_bytes;
        (* m3_set_le (n, b, a) is a <= b, as in m3core's hand.c: the right
           operand s0 comes first. *)
        push(self, type, cast(CTextToExpr("m3_set_" & CompareOpName[op] & "(" & IntLiteral(self, Target.Word.cg_type, byte_size) & ", " & s0.CText() & ", " & s1.CText() & ")"), type));
    ELSE
        <* ASSERT op IN SET OF CompareOp{CompareOp.EQ, CompareOp.NE} *>
        push(self, type, cast(CTextToExpr("m3_memcmp(" & s1.CText() & ", " & s0.CText() & ", " & IntLiteral(self, Target.Word.cg_type, byte_size) & ")" & eq), type));
    END;
END set_compare;

PROCEDURE set_range(self: T; <*UNUSED*>byte_size: ByteSize; type: IType) =
(* s2.A [s1.type .. s0.type] := 1's; pop(3) *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
    s2 := cast(get(self, 2), CGType.Addr, "SET");
BEGIN
    IF debug THEN
      self.comment("set_range");
    END;
    pop(self, 3);
    print(self, "m3_set_range(" & s0.CText() & ", " & s1.CText() & ", " & s2.CText() & ");\n");
END set_range;

PROCEDURE set_singleton(self: T; <*UNUSED*>byte_size: ByteSize; type: IType) =
(* s1.A [s0.type] := 1; pop(2) *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), CGType.Addr, "SET");
BEGIN
    IF debug THEN
      self.comment("set_singleton");
    END;
    pop(self, 2);
    print(self, "m3_set_singleton(" & s0.CText() & ", " & s1.CText() & ");\n");
END set_singleton;

(*------------------------------------------------- Word.T bit operations ---*)

PROCEDURE not(self: T; type: IType) =
(* s0.type := Word.Not (s0.type) *)
BEGIN
    op1(self, type, "not", "~");
END not;

PROCEDURE and(self: T; type: IType) =
(* s1.type := Word.And (s1.type, s0.type); pop *)
BEGIN
    op2(self, type, "and", "&");
END and;

PROCEDURE or(self: T; type: IType) =
(* s1.type := Word.Or  (s1.type, s0.type); pop *)
BEGIN
    op2(self, type, "or", "|");
END or;

PROCEDURE xor(self: T; type: IType) =
(* s1.type := Word.Xor (s1.type, s0.type); pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug_verbose THEN
        self.comment("xor type:" & cgtypeToText[type]);
    ELSIF debug THEN
        self.comment("xor");
    END;
    pop(self, 2);
    push(self, type, CTextToExpr("m3_xor(" & cgtypeToText[type] & ", " & s1.CText() & ", " & s0.CText() & ")"));
END xor;

PROCEDURE shift_left_or_right(self: T; type: IType; name, op: TEXT) =
VAR s0 := cast(get(self, 0), Target.Word.cg_type);
    s1 := cast(get(self, 1), type);
BEGIN
    self.comment(name);
    pop(self, 2);
    push(self, type, CTextToExpr(s1.CText() & op & s0.CText()));
END shift_left_or_right;

PROCEDURE casted_shift_left(self: T; type: IType) =
(* s1.type := Word.Shift  (s1.type, s0.Word); pop *)
(* int f() { return -1 << 1; }
 * cc -c 1.c
 * warning: shifting a negative signed value is undefined [-Wshift-negative-value]
 * So cast to unsigned and back -- which also might warn about casting negative number.
 *)
VAR s0 := cast(get(self, 0), Target.Word.cg_type);
    s1 := cast(cast(get(self, 1), type), typeToUnsigned[type]);
BEGIN
    IF debug THEN
      self.comment("shift_left");
    END;
    pop(self, 2);
    push(self, type, cast(CTextToExpr(s1.CText() & "<<" & s0.CText()), type));
END casted_shift_left;

PROCEDURE shift_left(self: T; type: IType) =
(* s1.type := Word.Shift  (s1.type, s0.Word); pop *)
BEGIN
    IF typeToUnsigned[type] # type THEN
      casted_shift_left(self, type);
    ELSE
      shift_left_or_right(self, type, "shift_left", "<<");
    END;
END shift_left;

PROCEDURE shift_right(self: T; type: IType) =
(* s1.type := Word.Shift  (s1.type, -s0.type); pop *)
(* A logical shift for every type, as Word.Shift: C's >> on a signed type is
   an arithmetic shift, which copies the sign bit in.  So shift a signed
   value as its unsigned type and cast back (CG.Set_range shifts -1 at
   INTEGER to make the mask of {0..b}). *)
VAR s0 := cast(get(self, 0), Target.Word.cg_type);
    s1 := cast(cast(get(self, 1), type), typeToUnsigned[type]);
BEGIN
    IF typeToUnsigned[type] = type THEN
      shift_left_or_right(self, type, "shift_right", ">>");
      RETURN;
    END;
    IF debug THEN
      self.comment("shift_right");
    END;
    pop(self, 2);
    push(self, type, cast(CTextToExpr(s1.CText() & ">>" & s0.CText()), type));
END shift_right;

PROCEDURE shift_or_rotate(self: T; type: IType; which: TEXT; count_type: CGType) =
VAR s0 := cast(get(self, 0), count_type);
    s1 := cast(get(self, 1), type);
BEGIN
    self.comment(which);
    pop(self, 2);
    push(self, type, CTextToExpr("m3_" & which & "_" & cgtypeToText[type] & "(" & s1.CText() & ", " & s0.CText() & ")"));
END shift_or_rotate;

PROCEDURE shift(self: T; type: IType) =
(* s1.type := Word.Shift  (s1.type, s0.type); pop *)
BEGIN
    shift_or_rotate(self, type, "shift", Target.Integer.cg_type);
END shift;

PROCEDURE rotate(self: T; type: IType) =
(* s1.type := Word.Rotate (s1.type, s0.type); pop *)
BEGIN
    shift_or_rotate(self, type, "rotate", Target.Integer.cg_type);
END rotate;

PROCEDURE rotate_left(self: T; type: IType) =
(* s1.type := Word.Rotate (s1.type, s0.type); pop *)
BEGIN
    shift_or_rotate(self, type, "rotate_left", Target.Word.cg_type);
END rotate_left;

PROCEDURE rotate_right(self: T; type: IType) =
(* s1.type := Word.Rotate (s1.type, -s0.type); pop *)
BEGIN
    shift_or_rotate(self, type, "rotate_right", Target.Word.cg_type);
END rotate_right;

PROCEDURE widen(self: T; <*UNUSED*>sign_extend: BOOLEAN) =
(* s0.I64 := s0.I32; IF sign_extend THEN SignExtend s0; *)
BEGIN
    self.comment("widen");
    <*ASSERT FALSE*>
END widen;

PROCEDURE chop(self: T) =
(* s0.I32 := Word.And (s0.I64, 16_FFFFFFFF); *)
BEGIN
    self.comment("chop");
    <*ASSERT FALSE*>
END chop;

PROCEDURE extract(self: T; type: IType; sign_extend: BOOLEAN) =
(* s2.type := Word.Extract(s2.type, s1.type, s0.type);
  IF sign_extend THEN SignExtend s2 END; pop(2) *)
VAR count := cast(get(self, 0), Target.Word.cg_type);
    offset := cast(get(self, 1), Target.Word.cg_type);
    value := cast(get(self, 2), type);
BEGIN
    IF debug THEN
      self.comment("extract");
    END;
    <* ASSERT sign_extend = FALSE *>
    pop(self, 3);
    push(self, type, CTextToExpr("m3_extract(" & cgtypeToText[typeToUnsigned[type]] & ", " & value.CText() & ", " & offset.CText() & ", " & count.CText() & ")"));
END extract;

PROCEDURE extract_n(self: T; type: IType; sign_extend: BOOLEAN; count: CARDINAL) =
(* s1.type := Word.Extract(s1.type, s0.type, count);
   IF sign_extend THEN SignExtend s1 END; pop(1) *)
BEGIN
    IF debug THEN
      self.comment("extract_n");
    END;
    load_host_integer(self, Target.Word.cg_type, count);
    self.extract(type, FALSE);
    IF sign_extend THEN
      (* As extract_mn: the count is a constant, so sign-extend after the
         extract (extract itself handles only a zero-extending one).  A
         signed packed element read through a variable subscript gets here. *)
      load_host_integer(self, Target.Word.cg_type, count);
      do_sign_extend(self, type);
    END;
END extract_n;

PROCEDURE do_sign_extend(self: T; type: IType) =
VAR count := cast(get(self, 0), Target.Word.cg_type);
    value := cast(get(self, 1), type);
BEGIN
    pop(self, 2);
    push(self, type, CTextToExpr("m3_sign_extend_" & cgtypeToText[type] & "(" & value.CText() & ", " & count.CText() & ")"));
END do_sign_extend;

PROCEDURE extract_mn(self: T; type: IType; sign_extend: BOOLEAN; offset, count: CARDINAL) =
(* s0.type := Word.Extract(s0.type, offset, count);
    IF sign_extend THEN SignExtend s0 END; *)
BEGIN
    IF debug THEN
      self.comment("extract_mn");
    END;
    load_host_integer(self, Target.Word.cg_type, offset);
    load_host_integer(self, Target.Word.cg_type, count);
    self.extract(type, FALSE);
    IF sign_extend THEN
        load_host_integer(self, Target.Word.cg_type, count);
        do_sign_extend(self, type);
    END;
END extract_mn;

PROCEDURE insert(self: T; type: IType) =
(* s3.type := Word.Insert (s3.type, s2.type, s1.type, s0.type); pop(3) *)
VAR count := cast(get(self, 0), Target.Word.cg_type);
    offset := cast(get(self, 1), Target.Word.cg_type);
    from := cast(get(self, 2), type);
    to := cast(get(self, 3), type);
BEGIN
    IF debug THEN
      self.comment("insert");
    END;
    pop(self, 4);
    push(self, type, CTextToExpr("m3_insert_" & cgtypeToText[type] & "(" & to.CText() & ", " & from.CText() & ", " & offset.CText() & ", " & count.CText() & ")"));
END insert;

PROCEDURE insert_n(self: T; type: IType; count: CARDINAL) =
(* s2.type := Word.Insert (s2.type, s1.type, s0.type, count); pop(2) *)
BEGIN
    IF debug THEN
      self.comment("insert_n");
    END;
    load_host_integer(self, Target.Word.cg_type, count);
    self.insert(type);
END insert_n;

PROCEDURE insert_mn(self: T; type: IType; offset, count: CARDINAL) =
(* s1.type := Word.Insert (s1.type, s0.type, offset, count); pop(2) *)
BEGIN
    IF debug THEN
      self.comment("insert_mn");
    END;
    load_host_integer(self, Target.Word.cg_type, offset);
    load_host_integer(self, Target.Word.cg_type, count);
    self.insert(type);
END insert_mn;

(*------------------------------------------------ misc. stack/memory ops ---*)

PROCEDURE swap(self: T; <*UNUSED*>a, b: CGType) =
(* tmp := s1; s1 := s0; s0 := tmp *)
VAR temp := get(self, 1);
BEGIN
    IF debug THEN
      self.comment("swap");
    END;
    self.stack.put(1, get(self, 0));
    self.stack.put(0, temp);
END swap;

PROCEDURE cg_pop(self: T; type: CGType) =
(* pop(1) (i.e. discard s0) *)
VAR s0 := cast(get(self, 0), type);
BEGIN
    IF debug THEN
      self.comment("pop");
    END;
    pop(self);
    print(self, "m3_pop_" & cgtypeToText[type] & "(" & s0.CText() & ");\n");
END cg_pop;

CONST MemCopyOrMove = ARRAY OF TEXT{"m3_memcpy", "m3_memmove"};

PROCEDURE copy_n(self: T; itype: IType; mtype: MType; overlap: BOOLEAN) =
(* Mem[s2.A:s0.ztype] := Mem[s1.A:s0.ztype]; pop(3)*)
VAR s0 := cast(get(self, 0), itype);
    s1 := get(self, 1);
    s2 := get(self, 2);
BEGIN
    IF debug THEN
      self.comment("copy_n");
    END;
    pop(self, 3);
    print(self, MemCopyOrMove[ORD(overlap)] & "(" & s2.CText() & ", " & s1.CText() & ", " & IntToDec(CG_Bytes[mtype]) & "*(size_t)" & s0.CText() & ");\n");
END copy_n;

PROCEDURE copy(self: T; n: INTEGER; mtype: MType; overlap: BOOLEAN) =
(* Mem[s1.A:sz] := Mem[s0.A:sz]; pop(2)*)
VAR s0 := get(self, 0);
    s1 := get(self, 1);
BEGIN
    IF debug THEN
      self.comment("copy");
    END;
    pop(self, 2);
    print(self, MemCopyOrMove[ORD(overlap)] & "(" & s1.CText() & ", " & s0.CText() & ", " & IntToDec(CG_Bytes[mtype] * n) & ");\n");
END copy;

<*NOWARN*>PROCEDURE zero_n(self: T; itype: IType; mtype: MType) =
(* Mem[s1.A:s0.itype] := 0; pop(2) *)
BEGIN
    IF debug THEN
      self.comment("zero_n");
    END;

    <* ASSERT FALSE *>

    (* zero_n is implemented incorrectly in the gcc backend,
     * therefore it must not be used.
     *)
END zero_n;

PROCEDURE zero(self: T; n: INTEGER; type: MType) =
(* Mem[s0.A:sz] := 0; pop(1) *)
VAR s0 := get(self, 0);
BEGIN
    IF debug THEN
      self.comment("zero");
    END;
    pop(self);
    print(self, "m3_memset(" & s0.CText() & ",0," & IntToDec(n) & "*(size_t)" & IntToDec(CG_Bytes[type]) & ");\n");
END zero;

(*----------------------------------------------------------- conversions ---*)

PROCEDURE loophole(self: T; from: ZType; to: ZType) =
  (* Copied from M3CG_Ops...
     This used to say: "s0.to := LOOPHOLE(s0.from, to)"
     But CG requires and various backends provide more cases:

     s0.to := LH(s0.from, to),

     where LH includes truncation, zero extension, or sign extension,
     as needed for size matching, in addition to LOOPHOLE.  The exact
     semantics can only be inferred by extensive vetting of CG and all
     the back ends, which will probably be ambiguous, calling for
     further design decisions. *)
  VAR
    cast, s0: Expr_t;
  BEGIN
    (* As noted in the documentation from M3CG_Ops, this is a
    general-purpose conversion routine having little to do with the
    similarly named `LOOPHOLE` in section 2.7 of the language
    definition.

    It is called to implement one specific `LOOPHOLE` conversion, to
    reinterpret the bits between equally-sized word or real types, and
    we handle that case specifically.

    Otherwise it's a poorly defined value-preserving, or sometimes
    value-approximating, conversion, where possible.  Because it is
    poorly defined, and because this is the C backend, you get C
    semantics. *)

    self.comment("loophole");

    s0 := get(self);
    pop(self);

    IF
      Target.FloatType[to] # Target.FloatType[from] AND
      CG_Size[to] = CG_Size[from]
    THEN
      (* If the source and destination are not both word types and not
      both real types, and each have the same number of bits, then
      this is the special case where we're actually implementing a
      small part of `LOOPHOLE`.

      We would like to implement this simply as "*(to* )&from", but
      the frontend does not allocate a temporary for this conversion,
      and the source cannot be relied upon to be an lvalue.

      Further, because this is called in an expression context, we
      can't allocate a temporary here, so instead we rely on a helper
      function to perform the conversion. *)
      cast := NEW(Expr_t, c_text := "m3_loophole<" & cgtypeToText[to] & ">(" & s0.CText() & ")")

    ELSE
      (* But usually we want to cast, preserving the value in some form. *)
      cast := NEW(Expr_t, left := s0, c_unop_text := "(" & cgtypeToText[to] & ")")
    END;

    push(self, to, cast)
  END loophole;

(*------------------------------------------------ traps & runtime checks ---*)

PROCEDURE abort(self: T; code: RuntimeError) =
BEGIN
    IF debug THEN
      self.comment("abort");
    END;
    reportfault(self, code);
    self.abort_in_call := self.in_proc_call;
END abort;

PROCEDURE check_nil(self: T; code: RuntimeError) =
(* IF (s0.A = NIL) THEN abort(code) *)
VAR t := self.temp_vars[self.op_index];
BEGIN
    IF debug THEN
      self.comment("check_nil");
    END;
    self.store(t, 0, CGType.Addr, CGType.Addr);
    self.load(t, 0, CGType.Addr, CGType.Addr);
    IF debug THEN
      print(self, "/*check_nil*/if(!" & get(self).CText() & ")");
    ELSE
      print(self, "if(!" & get(self).CText() & ")");
    END;
    reportfault(self, code);
END check_nil;

PROCEDURE check_lo(self: T; type: IType; READONLY i: Target.Int; code: RuntimeError) =
(* IF (s0.type < i) THEN abort(code) *)
VAR t := self.temp_vars[self.op_index];
BEGIN
    IF debug THEN
      self.comment("check_lo");
    END;
    self.store(t, 0, type, type);
    self.load(t, 0, type, type);
    IF debug THEN
      print(self, "/*check_lo*/if(" & get(self).CText() & "<" & self.TIntLiteral(type, i) & ")");
    ELSE
      print(self, "if(" & get(self).CText() & "<" & self.TIntLiteral(type, i) & ")");
    END;
    reportfault(self, code);
END check_lo;

PROCEDURE check_hi(self: T; type: IType; READONLY i: Target.Int; code: RuntimeError) =
(* IF (i < s0.type) THEN abort(code) *)
VAR t := self.temp_vars[self.op_index];
BEGIN
    IF debug THEN
      self.comment("check_hi");
    END;
    self.store(t, 0, type, type);
    self.load(t, 0, type, type);
    IF debug THEN
      print(self, "/*check_hi*/if(" & self.TIntLiteral(type, i) & "<" & get(self).CText() & ")");
    ELSE
      print(self, "if(" & self.TIntLiteral(type, i) & "<" & get(self).CText() & ")");
    END;
    reportfault(self, code);
END check_hi;

PROCEDURE check_range(self: T; type: IType; READONLY low, high: Target.Int; code: RuntimeError) =
(* IF (s0.type < low) OR (high < s0.type) THEN abort(code) *)
VAR t := self.temp_vars[self.op_index];
    low_expr := CTextToExpr(self.TIntLiteral(type, low));
    high_expr := CTextToExpr(self.TIntLiteral(type, high));
BEGIN
    IF debug THEN
      self.comment("check_range");
    END;
    self.store(t, 0, type, type);
    self.load(t, 0, type, type);
    print(self, "if(m3_check_range(" & cgtypeToText[type] & ", " & get(self).CText() & ", " & low_expr.CText() & ", " & high_expr.CText() & "))");
    reportfault(self, code);
END check_range;

PROCEDURE check_index(self: T; type: IType; code: RuntimeError) =
(* IF NOT (0 <= s1.type < s0.type) THEN
     abort(code)
   END;
   pop
   s0.type is guaranteed to be positive so the unsigned
   check (s0.W <= s1.W) is sufficient. *)
VAR s0: Expr_t;
    s1: Expr_t;
    t := self.temp_vars[self.op_index];
BEGIN
    IF debug THEN
      self.comment("check_index");
    END;
    <* ASSERT type = Target.Integer.cg_type *>
    (* ASSERT (NOT s0.is_const) OR TInt.GE(s0.int_value, TInt.Zero) *)

    self.swap(type, type);
    self.store(t, 0, type, type);
    self.load(t, 0, type, type);
    self.swap(type, type);
    s0 := cast(get(self, 0), Target.Word.cg_type);
    s1 := cast(get(self, 1), Target.Word.cg_type);
    IF debug THEN
      print(self, "/*check_index*/if(" & s0.CText() & "<=" & s1.CText() & ")");
    ELSE
      print(self, "if(" & s0.CText() & "<=" & s1.CText() & ")");
    END;
    reportfault(self, code);
    pop(self);
END check_index;

PROCEDURE check_eq(self: T; type: IType; code: RuntimeError) =
(* IF (s0.type # s1.type) THEN
     abort(code);
   Pop (2) *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), type);
BEGIN
    IF debug THEN
      self.comment("check_eq");
      print(self, "/*check_eq*/if(" & s0.CText() & "!=" & s1.CText() & ")");
    ELSE
      print(self, "if(" & s0.CText() & "!=" & s1.CText() & ")");
    END;
    reportfault(self, code);
    pop(self, 2);
END check_eq;

PROCEDURE reportfault(self: T; code: RuntimeError) =
(* 32: see M3CG.RuntimeError, RuntimeError.T *)
VAR info := ORD (code) + self.line * 32;
BEGIN
    <* ASSERT ORD (code) < 32 *> (* lose fault code not ok *)
    (* ASSERT self.line <= (LAST(INTEGER) DIV 32) *) (* losing line number ok *)
    print(self, self.report_fault & "(" & IntToDec(info) & ");\n");
END reportfault;

(*---------------------------------------------------- address arithmetic ---*)

PROCEDURE add_offset(self: T; offset: INTEGER) =
(* s0.A := s0.A + offset *)
VAR s0 := cast(get(self, 0), CGType.Addr);
BEGIN
    IF debug THEN
      self.comment("add_offset");
    END;
    pop(self);
    push(self, CGType.Addr, address_plus_offset(s0.CText(), offset));
END add_offset;

PROCEDURE index_address(self: T; type: IType; size: INTEGER) =
(* s1.A := s1.A + s0.type * size; pop *)
VAR s0 := cast(get(self, 0), type);
    s1 := cast(get(self, 1), CGType.Addr);
BEGIN
    IF debug THEN
      self.comment("index_address");
    END;
    IF size = 0 THEN
        pop(self);
        <* ASSERT FALSE *>
    ELSE
        pop(self, 2);
        IF size # 1 THEN
            s0 := CTextToExpr(IntToDec(size) & "*" & paren(s0).CText());
        END;
        push(self, CGType.Addr, paren(CTextToExpr(s1.CText() & "+" & paren(s0).CText())));
    END;
END index_address;

(*------------------------------------------------------- PROCEDURE calls ---*)

PROCEDURE start_call_helper(self: T) =
BEGIN
    self.static_link := NIL;
    <* ASSERT self.params.size() = 0 *>
    <* ASSERT NOT self.in_proc_call *>
    self.in_proc_call := TRUE; (* call cannot be nested *)
    self.abort_in_call := FALSE;
END start_call_helper;

PROCEDURE MarkUsed_start_call_direct(self: MarkUsed_t;
    p: M3CG.Proc; <*UNUSED*>level: INTEGER; <*UNUSED*>type: CGType) =
BEGIN
    MarkUsed_proc(self.self, p);
END MarkUsed_start_call_direct;

PROCEDURE start_call_direct(self: T; p: M3CG.Proc; <*UNUSED*>level: INTEGER; type: CGType) =
(* begin a procedure call to a procedure at static level 'level'. *)
VAR proc := NARROW(p, Proc_t);
BEGIN
    IF debug_verbose THEN
        self.comment("start_call_direct type:", cgtypeToText [type]);
    ELSIF debug THEN
      self.comment("start_call_direct");
    END;
    start_call_helper(self);
    self.in_call_indirect := FALSE;
    self.proc_being_called := proc;
END start_call_direct;

PROCEDURE start_call_indirect(self: T; <*UNUSED*>type: CGType; <*UNUSED*>callingConvention: CallingConvention) =
(* begin a procedure call to a procedure at static level 'level'. *)
BEGIN
    IF debug THEN
      self.comment("start_call_indirect");
    END;
    start_call_helper(self);
    self.in_call_indirect := TRUE;
END start_call_indirect;

PROCEDURE pop_parameter_helper(self: T; param: Expr_t) =
BEGIN
    <* ASSERT self.in_proc_call *>
    self.params.addhi(param);
    pop(self);
END pop_parameter_helper;

PROCEDURE pop_param(self: T; type: MType) =
(* pop s0 and make it the "next" parameter in the current call *)
(* TODO try to remove cast *)
VAR s0 := cast(get(self, 0), type);
BEGIN
    IF debug_verbose THEN
        self.comment("pop_param type:" & cgtypeToText [type]);
    ELSIF debug THEN
      self.comment("pop_param");
    END;
    pop_parameter_helper(self, s0);
END pop_param;

PROCEDURE pop_struct(self: T; typeid: TypeUID; byte_size: ByteSize; alignment: Alignment) =
(* pop s0 and make it the "next" parameter in the current call
 * NOTE: it is passed by value *)
VAR s0 := get(self, 0);
    type: Type_t := NIL;
    type_text: TEXT := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("pop_struct typeid:" & TypeIDToText(typeid),
            " byte_size:", IntToDec(byte_size));
    ELSIF debug THEN
        self.comment("pop_struct");
    END;
    <* ASSERT (byte_size MOD alignment) = 0 *>
    <* ASSERT byte_size >= 0 *>

    (* type_text := type.text & "*"; TODO switch to this *)
    type_text := TypeIDToText(typeid) & "*";
    IF NOT ResolveType(self, typeid, type) THEN
        Err(self, "pop_struct: unknown typeid:" & type_text);
    END;

    s0 := cast(s0, type := CGType.Addr, type_text := type_text);

    <* ASSERT NOT PassStructsByValue *> (* needs work *)
    IF PassStructsByValue
      OR NOT self.in_call_indirect AND self.proc_being_called.external
         AND NOT IsArrayTypeid (self, typeid) THEN
        s0 := Deref(s0);  (* a record by value: to a C function (#1539) *)
    ELSE
      s0.cgtype := CGType.Addr; (* set type for indirect call function pointer cast *)
    END;

    pop_parameter_helper(self, s0);
END pop_struct;

PROCEDURE pop_static_link(self: T) =
VAR var := self.temp_vars[self.op_index];
BEGIN
    IF debug THEN
      self.comment("pop_static_link");
    END;
    <* ASSERT self.in_proc_call *>
    self.static_link := Variable (self, var);
    self.store(var, 0, CGType.Addr, CGType.Addr);
END pop_static_link;

PROCEDURE Locals_pop_static_link(self: Locals_t) =
VAR x := self.self;
    var := internal_declare_temp(x, CG_Bytes[CGType.Addr], CG_Bytes[CGType.Addr], CGType.Addr);
BEGIN
    <* ASSERT x.temp_vars # NIL *>
    x.temp_vars[x.op_index] := var;
    var.used := TRUE;
END Locals_pop_static_link;

PROCEDURE call_helper(self: T; type: CGType; proc: TEXT; alt: TEXT := NIL) =
(* 'alt', for an indirect call whose last parameter is a static link, is
   the callee cast to the type without it: see call_indirect. *)
VAR comma, t1, t2, t3, t4 := "";
    link: TEXT := NIL;
    index := 0;
    direct := NOT self.in_call_indirect;
    types := self.proc_being_called.params;
    values := self.params;
    abort_in_call := self.abort_in_call;
    c_result := -1;  c_dest: TEXT := NIL;
    result_text := self.proc_being_called.return_type_text;
BEGIN
  IF direct THEN c_result := self.proc_being_called.c_result END;
  <* ASSERT self.in_proc_call *>

  self.abort_in_call := FALSE;

  (* m3front invalid IR:
   * m3front issues abort within calls, and then stops
   * issuing parameters, but does issue the call,
   * which the C compiler rejects, insufficient parameters to call.
   *
   * Evaluate whatever parameters we got and then skip the call,
   * which should be unreachable, due to following a fault.
   *
   * TODO: On the theory that abort is continuable in a debugger,
   * consider making this conditional on if sufficient parameters
   * have been seen, not if abort has been seen. They likely coincide.
   *
   * TODO: Consider requiring better IR from m3front.
   *)
  IF abort_in_call THEN
    proc := " /* abort_in_call */ ";
    alt := NIL;
  ELSE
    proc := proc & "(";
    IF alt # NIL THEN alt := alt & "(" END;
  END;

  WHILE values.size() > 0 DO
    t1 := "";
    t2 := "";
    t3 := "";
    t4 := "";
    (* Aborted calls evalute but ignore the parameters. *)
    IF abort_in_call THEN
      t1 := " (void)( ";
      t4 := " ) ";
    ELSIF direct THEN (* TODO? No casts for indirect calls? *)
      (* Fix for setjmp. *)
      IF index = 0 AND self.proc_being_called.is_setjmp THEN
        t1 := "*(jmp_buf*)"
      ELSE
        WITH param = types[index] DO
          IF param.cgtype # CGType.Struct OR param.typeid = UID_ADDR THEN
            t1 := " (";
            (* TODO type.text *)
            t2 := " " & param.type_text;
            t3 := " )(";
            t4 := " )";
          ELSIF self.proc_being_called.external AND NOT PassStructsByValue
            AND NOT ExternalByValue (param) AND param.type_text # NIL THEN
            (* An array passed by address to a C function.  Another
               EXTERNAL procedure for the same C function, which shares this
               one's prototype, may pass a plain address: READONLY a: A,
               where this one has VALUE a: A. *)
            t1 := " (";
            t2 := " " & param.type_text & "*";
            t3 := " )(";
            t4 := " )";
          END;
        END;
      END;
      INC(index);
    END;
    IF direct AND NOT abort_in_call AND index - 1 = c_result THEN
      (* an external's record result: assigned from the call, not passed *)
      c_dest := NARROW (values.remlo(), Expr_t).CText ();
    ELSE
      WITH text = NARROW (values.remlo(), Expr_t).CText () DO
        IF alt # NIL THEN
          IF values.size () = 0 THEN
            link := text;
          ELSE
            alt := alt & comma & t1 & t2 & t3 & text & t4;
          END;
        END;
        proc := proc & comma & t1 & t2 & t3 & text & t4;
      END;
      IF abort_in_call THEN
        comma := "; ";
      ELSE
        comma := ", ";
      END;
    END;
  END;
  self.proc_being_called := self.dummy_proc;
  self.in_proc_call := FALSE; (* call cannot be nested *)
  IF NOT abort_in_call THEN
    proc := proc & ")";
    IF alt # NIL THEN
      <* ASSERT link # NIL *>
      proc := "(" & link & " ? " & proc & " : " & alt & "))";
    END;
  END;
  IF abort_in_call THEN
    print(self, proc & ";\n");
  ELSIF c_dest # NIL THEN
    print(self, "*(" & result_text & "*)(" & c_dest & ") = " & proc & ";\n");
  ELSIF type = CGType.Void THEN
    print(self, proc & ";\n"); (* print, do not push *)
  ELSE
    push(self, type, CTextToExpr(proc));
  END;
END call_helper;

PROCEDURE get_static_link(self: T; target: Proc_t): Expr_t =
VAR target_level := target.level;
    current := self.current_proc;
    current_level := current.level;
    static_link := "";
    e: Expr_t := NIL;
BEGIN
    IF debug THEN
      self.comment("get_static_link");
    END;
    IF target_level = 0 THEN
        RETURN CTextToExpr ("((ADDRESS)0)");
    END;
    IF current_level = target_level THEN
        RETURN CTextToExpr ("_static_link");
    END;
    IF current_level < target_level THEN
        RETURN CTextToExpr ("&_frame");
    END;
    static_link := "_frame._static_link";
    WHILE current_level > target_level DO
        static_link := static_link & "->_static_link";
        DEC(current_level);
    END;
    e := CTextToExpr(static_link);
    e.cgtype := CGType.Addr; (* TODO better typing *)
    RETURN e;
END get_static_link;

PROCEDURE call_direct(self: T; p: M3CG.Proc; type: CGType) =
(* call the procedure identified by M3CG.Proc p. The procedure
   returns a value of type type. *)
VAR proc := NARROW(p, Proc_t);
BEGIN
    IF debug_verbose THEN
        self.comment("call_direct type:", cgtypeToText [type]);
    ELSIF debug THEN
      self.comment("call_direct");
    END;

    <* ASSERT self.in_proc_call *>

    IF proc.level # 0 THEN
        self.params.addhi(get_static_link(self, proc));
    END;

    call_helper(self, type, NameT(proc.name));
END call_direct;

PROCEDURE call_indirect(self: T; type: CGType; <*UNUSED*>callingConvention: CallingConvention) =
(* call the procedure whose address is in s0.A and pop s0. The
   procedure returns a value of type type. *)
VAR s0 := get(self, 0);
    static_link := self.static_link;
    param_types: TEXT := NIL;
    alt_types: TEXT := NIL;  (* param_types without the static link *)
    alt: TEXT := NIL;
BEGIN
    IF debug_verbose THEN
        self.comment("call_indirect type:", cgtypeToText [type]);
    ELSIF debug THEN
      self.comment("call_indirect");
    END;

    pop(self);

    <* ASSERT self.in_proc_call *>

    IF static_link # NIL THEN
        self.params.addhi(static_link);
        free_temp(self, static_link.var);
        self.static_link := NIL;
    END;

    (* Casting to a semi-accurate function type is "new" here,
     * and required to target Mac/arm64 from C++.
     *
     * e.g. this fails only on that platform:
     *
     * #ifdef __cplusplus
     * #define DOTDOTDOT ...
     * #else
     * #define DOTDOTDOT
     * #endif
     *
     * #include <stdio.h>
     *
     * void f1(long a) { printf("%lx", a); }
     *
     * int main()
     * {
     * 	void *p1 = ( void* )f1;
     * 	typedef void ( *T )(DOTDOTDOT);
     * 	T p2 = (T)p1;
     * 	p2((long)0);
     * }
     *)
    IF self.params.size () = 0 THEN
      param_types := "void";
    ELSE
      (* This not super well typed, using just cgtype, but
      * at least pointer vs. integer vs. float.
      * Considering that DOTDOTDOT used to work this should suffice.
      * Longer term: assert expr.type # NIL
      *)
      FOR i := 0 TO self.params.size () - 1 DO
        IF static_link # NIL AND i = self.params.size () - 1 THEN
          alt_types := param_types;
        END;
        IF param_types = NIL THEN
          param_types := cgtypeToParamText [NARROW(self.params.get (i), Expr_t).cgtype];
        ELSE
          param_types := param_types & "," & cgtypeToParamText [NARROW(self.params.get(i), Expr_t).cgtype];
        END;
      END;
    END;

    (* With a static link, the callee is either a nested procedure, which
       takes it as its last parameter, or a top-level one, which takes no
       such parameter (UserProc.GenClosureCall passes NIL then).  Calling
       a top-level procedure with the extra argument is undefined in C,
       and a target that checks an indirect call's type against the
       callee's (WebAssembly; Klaus Preschern, #1513) traps.  So call it
       through the type that matches: one of two calls, chosen by the
       link, each argument evaluated once.  A nested procedure's frame,
       its static link, is never NIL. *)
    IF static_link # NIL THEN
      IF alt_types = NIL THEN alt_types := "void" END;
      alt := "((" & cgtypeToText[type] & " (__cdecl*)(" & alt_types & "))" & s0.CText() & ")";
    END;
    call_helper (self, type, "((" & cgtypeToText[type] & " (__cdecl*)(" & param_types & "))" & s0.CText() & ")", alt);

END call_indirect;

PROCEDURE start_try (self : T) =
  VAR r: LabelRef;
  BEGIN
    IF debug THEN
      self.comment("start_try");
    END;
    IF self.try_handler_stack = NIL THEN
      self.try_handler_stack := NEW(RefSeq.T).init();
    END;
    r := NEW(LabelRef); r^ := FIRST(Label); (* sentinel: no handler label yet *)
    self.try_handler_stack.addhi(r);
    print(self, "try {\n");
  END start_try;

PROCEDURE end_try (self : T) =
  VAR r: LabelRef;
  BEGIN
    IF debug THEN
      self.comment("end_try");
    END;
    <*ASSERT self.try_handler_stack # NIL AND self.try_handler_stack.size() > 0*>
    r := NARROW(self.try_handler_stack.remhi(), LabelRef);
    IF self.try_pad_stack = NIL THEN
      self.try_pad_stack := NEW(RefSeq.T).init();
    END;
    IF r^ = FIRST(Label) THEN
      (* No invoke seen, but the body can still raise: a runtime check
         (nil, range, subscript, ...) calls the module's _CRASH, which
         raises RuntimeError.E.  The handler label is not known until the
         landing pad, so jump to a label of our own that landing_pad
         defines there.  End_try, the handler's Set_label and Landing_pad
         come in that order, nested LIFO, for every TRY, TRY FINALLY and
         LOCK. *)
      WITH name = "L_try_pad_" & Fmt.Int(self.try_pad_count) DO
        INC(self.try_pad_count);
        print(self, "} catch (_M3Exc& _m3exc) { _m3_caught = _m3exc.act; goto "
                  & name & "; }\n");
        self.try_pad_stack.addhi(name);
      END;
    ELSE
      print(self, "} catch (_M3Exc& _m3exc) { _m3_caught = _m3exc.act; goto L" 
                & LabelToHex(r^) & "; }\n");
      self.try_pad_stack.addhi(NIL);
    END;
  END end_try;

<*NOWARN*>PROCEDURE invoke_direct (self : T; p : M3CG.Proc; t : CGType; next,handler : Label) =
  VAR r: LabelRef;
  BEGIN
    IF debug THEN
      self.comment("invoke_direct");
    END;
    (* Record the handler label for the enclosing start_try/end_try pair *)
    IF self.try_handler_stack # NIL AND self.try_handler_stack.size() > 0 THEN
      r := NARROW(self.try_handler_stack.gethi(), LabelRef);
      IF r^ = FIRST(Label) THEN r^ := handler END;
    END;
    self.call_direct(p, t);
  END invoke_direct;

<*NOWARN*>PROCEDURE invoke_indirect (self : T; t : CGType; cc : CallingConvention; next,handler : Label) =
  VAR r: LabelRef;
  BEGIN
    IF debug THEN
      self.comment("invoke_indirect");
    END;
    (* Record the handler label for the enclosing start_try/end_try pair *)
    IF self.try_handler_stack # NIL AND self.try_handler_stack.size() > 0 THEN
      r := NARROW(self.try_handler_stack.gethi(), LabelRef);
      IF r^ = FIRST(Label) THEN r^ := handler END;
    END;
    self.call_indirect(t, cc);
  END invoke_indirect;


<*NOWARN*>PROCEDURE landing_pad (self : T; t : ZType; handler : Label; READONLY catches : ARRAY OF TypeUID) =
  BEGIN
    IF debug THEN
      self.comment("landing_pad");
    END;
    (* The catch block in end_try already stored the activation in the
       procedure's local _m3_caught (declared by begin_procedure).
       Push it onto the expression stack so Store_addr(info) can save it. *)
    <*ASSERT self.try_pad_stack # NIL AND self.try_pad_stack.size() > 0*>
    WITH name = self.try_pad_stack.remhi() DO
      IF name # NIL THEN print(self, NARROW(name, TEXT) & ":;\n") END;
    END;
    push(self, CGType.Addr, CTextToExpr("_m3_caught"));
  END landing_pad;

(*------------------------------------------- procedure and closure types ---*)

PROCEDURE MarkUsed_load_procedure(self: MarkUsed_t; p: M3CG.Proc) =
BEGIN
    MarkUsed_proc(self.self, p);
END MarkUsed_load_procedure;

PROCEDURE load_procedure(self: T; p: M3CG.Proc) =
(* push; s0.A := ADDR (proc's body) *)
VAR proc := NARROW(p, Proc_t);
BEGIN
    IF debug THEN
      self.comment("load_procedure");
    END;
    (* UNDONE? typeing? *)
    push(self, CGType.Addr, CTextToExpr(NameT(proc.name)));
END load_procedure;

PROCEDURE load_static_link(self: T; p: M3CG.Proc) =
(* push; s0.A := (static link needed to call proc, NIL for top-level procs) *)
VAR target := NARROW(p, Proc_t);
BEGIN
    IF debug THEN
      self.comment("load_static_link");
    END;
    IF target.level = 0 THEN
        self.load_nil();
        RETURN;
    END;
    push(self, CGType.Addr, get_static_link(self, target));
END load_static_link;

(*----------------------------------------------------------------- misc. ---*)

PROCEDURE Err(self: T; text: TEXT) =
<*FATAL Wr.Failure, Thread.Alerted*>
BEGIN
    self.comment ("ERROR:" & text);
    print (self, "#error " & text & "\n");
    self.Err (text);
    Wr.Flush(self.c);
END Err;

PROCEDURE comment_1(VAR text: TEXT; VAR length: INTEGER) =
BEGIN
    IF text = NIL THEN
        text := "";
        RETURN;
    END;
    INC(length, Text.Length(text));
END comment_1;

PROCEDURE comment(self: T; a, b, c, d: TEXT := NIL) =
VAR length := 0;
BEGIN
    IF NOT debug_comment THEN
      RETURN;
    END;
    comment_1(a, length);
    comment_1(b, length);
    comment_1(c, length);
    comment_1(d, length);
    IF length < 1 THEN
        RETURN;
    END;
    a := " /* " & a & b & c & d & " */\n";
    print(self, a);
    IF debug_comment_stdio THEN
        RTIO.PutText(a);
        RTIO.Flush();
    END;
END comment;

(*--------------------------------------------------------------- atomics ---*)

(* Each operation is a call of an m3_atomic_* macro (see HelperFunctions_atomics)
   on the integer type of the memory's size: an address is operated on as a
   word.  An operation that produces a value is a statement, so that it is done
   where it occurs, exactly once; its value goes into the temp the Locals pass
   allocated for it. *)

CONST OrderText = ARRAY MemoryOrder OF TEXT {
    "m3_relaxed", "m3_release", "m3_acquire", "m3_acq_rel", "m3_seq_cst" };

CONST AtomicOpName = ARRAY AtomicOp OF TEXT { "add", "sub", "or", "and", "xor" };

PROCEDURE AtomicSizeAndType(mtype: MType): TEXT =
(* "N, T": the byte size of the memory and the C integer type of that size *)
VAR type := mtype;
BEGIN
    IF type = CGType.Addr THEN
        type := Target.Word.cg_type;
    END;
    RETURN IntToDec(CG_Bytes[type]) & "," & cgtypeToText[type];
END AtomicSizeAndType;

PROCEDURE AtomicResult(self: T; type: CGType; call: TEXT) =
(* temp := call; push temp *)
VAR t := self.temp_vars[self.op_index];
BEGIN
    push(self, type, CTextToExpr(call));
    self.store(t, 0, type, type);
    self.load(t, 0, type, type);
END AtomicResult;

PROCEDURE OnlyTested(self: T): BOOLEAN =
(* The next two operations extract a field of the value that this one leaves
   on the stack, and branch on it, as the collector's read barrier does with
   an object's header.  The value is then evaluated once, in the statement
   that comes next, and needs no temporary. *)
TYPE Op = M3CG_Binary.Op;
VAR ops := self.multipass.data;
    next := self.op_index + 1;
BEGIN
    RETURN next < LAST(ops^)
       AND ops[next] # NIL
       AND ops[next].op = Op.extract_mn
       AND ops[next + 1] # NIL
       AND (ops[next + 1].op = Op.if_true OR ops[next + 1].op = Op.if_false);
END OnlyTested;

PROCEDURE store_ordered(self: T; ztype: ZType; mtype: MType; order: MemoryOrder) =
(* Mem [s1.A].mtype := s0.ztype;
   pop (2) *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := get(self, 1);
BEGIN
    IF debug THEN
      self.comment("store_ordered");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self, 2);
    print(self, "m3_atomic_store(" & AtomicSizeAndType(mtype) & "," & s1.CText()
                & "," & s0.CText() & "," & OrderText[order] & ");\n");
END store_ordered;

PROCEDURE load_ordered(self: T; mtype: MType; ztype: ZType; order: MemoryOrder) =
(* s0.ztype := Mem [s0.A].mtype  *)
VAR s0 := get(self, 0);
    call := "m3_atomic_load(" & AtomicSizeAndType(mtype) & "," & s0.CText() & "," & OrderText[order] & ")";
BEGIN
    IF debug THEN
      self.comment("load_ordered");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self);
    IF OnlyTested(self) THEN
        push(self, ztype, CTextToExpr(call));
    ELSE
        AtomicResult(self, ztype, call);
    END;
END load_ordered;

PROCEDURE exchange(self: T; mtype: MType; ztype: ZType; order: MemoryOrder) =
(* tmp := Mem [s1.A].mtype;
   Mem [s1.A].mtype := s0.ztype;
   s0.ztype := tmp;
   pop *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := get(self, 1);
BEGIN
    IF debug THEN
      self.comment("exchange");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self, 2);
    AtomicResult(self, ztype, "m3_atomic_exchange(" & AtomicSizeAndType(mtype) & ","
                              & s1.CText() & "," & s0.CText() & "," & OrderText[order] & ")");
END exchange;

PROCEDURE compare_exchange(self: T; mtype: MType; ztype: ZType; result_type: IType;
                           success, failure: MemoryOrder) =
(* s2 is the address of the variable, s1 the address of the expected value,
   s0 the desired value:
   tmp := Mem[s2.A].mtype;
   IF tmp = Mem[s1.A].mtype
   THEN Mem[s2.A].mtype := s0.ztype; s2.result_type := 1;
   ELSE Mem[s1.A].mtype := tmp;      s2.result_type := 0;
   END;
   pop(2) *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := get(self, 1);
    s2 := get(self, 2);
BEGIN
    IF debug THEN
      self.comment("compare_exchange");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self, 3);
    AtomicResult(self, result_type, "m3_atomic_compare_exchange(" & AtomicSizeAndType(mtype) & ","
                                    & s2.CText() & "," & s1.CText() & "," & s0.CText() & ","
                                    & OrderText[success] & "," & OrderText[failure] & ")");
END compare_exchange;

PROCEDURE fence(self: T; order: MemoryOrder) =
BEGIN
    IF debug THEN
      self.comment("fence");
    END;
    <* ASSERT self.in_proc *>
    <* ASSERT self.current_proc # NIL *>
    print(self, "m3_fence(" & OrderText[order] & ");\n");
END fence;

PROCEDURE fetch_and_op(self: T; atomic_op: AtomicOp; mtype: MType; ztype: ZType;
                       order: MemoryOrder) =
(* tmp := Mem [s1.A].mtype;
   Mem [s1.A].mtype := tmp op s0.ztype;
   s1.ztype := tmp;
   pop *)
VAR s0 := cast(get(self, 0), ztype);
    s1 := get(self, 1);
BEGIN
    IF debug THEN
      self.comment("fetch_and_op");
    END;
    <* ASSERT CG_Bytes[ztype] >= CG_Bytes[mtype] *>
    pop(self, 2);
    AtomicResult(self, ztype, "m3_atomic_fetch_" & AtomicOpName[atomic_op] & "("
                              & AtomicSizeAndType(mtype) & "," & s1.CText() & ","
                              & s0.CText() & "," & OrderText[order] & ")");
END fetch_and_op;

BEGIN
    BitsToCGUInt[8] := CGType.Word8;
    BitsToCGUInt[16] := CGType.Word16;
    BitsToCGUInt[32] := CGType.Word32;
    BitsToCGUInt[64] := CGType.Word64;
    BitsToCGInt[8] := CGType.Int8;
    BitsToCGInt[16] := CGType.Int16;
    BitsToCGInt[32] := CGType.Int32;
    BitsToCGInt[64] := CGType.Int64;
    BitsToUInt[8] := Text_uint8;
    BitsToUInt[16] := Text_uint16;
    BitsToUInt[32] := Text_uint32;
    BitsToUInt[64] := Text_uint64;
    SignedAndBitsToCGType[TRUE] := BitsToCGInt;
    SignedAndBitsToCGType[FALSE] := BitsToCGUInt;
    debug_verbose := debug_verbose OR RTParams.IsPresent ("m3c-debug-verbose");
    debug_types := debug_types OR RTParams.IsPresent ("m3c-debug-types");
    debug := debug OR debug_verbose OR debug_types OR RTParams.IsPresent ("m3c-debug");
    debug_comment_stdio := debug_comment_stdio OR RTParams.IsPresent ("m3c-debug-comment-stdio");
    debug_comment := debug_comment OR debug_comment_stdio OR debug_types OR debug OR debug_verbose OR RTParams.IsPresent ("m3c-debug-comment");

END M3C.
