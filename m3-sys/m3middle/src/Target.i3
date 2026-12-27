(* Copyright (C) 1993, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)
(*                                                             *)
(* File: Target.i3                                             *)
(* Last Modified On Tue Dec 20 14:03:42 PST 1994 By kalsow     *)
(*      Modified On Thu May 20 08:20:38 PDT 1993 By muller     *)

INTERFACE Target;

(*  Modula-3 target description

    This interface defines the host representation of target
    values and the target architecture.  Its primary client
    is the Modula-3 compiler.

    Unless otherwise specified, all sizes and alignments are
    specified in bits.

    'pack' is defined to be 'size' rounded up to an alignment
    boundary (i.e. (size + align - 1) DIV align * align).
*)

IMPORT TInt, TWord;

CONST MaxAlign = 64;
  (* We 64-bit align certain 64-bit operands (e.g. LONGINT, LONGREAL, EXTENDED),
     even on 32-bit targets.  To ensure this, the compiler has to be able
     to assume that the constant and global areas, the stack area, and
     heap-allocated objects are provided with this alignment.
  *)
CONST UnknownAlign = MaxAlign + 1;

CONST
  OSNames = ARRAY OF TEXT { "POSIX", "WIN32" };
  EndianNames = ARRAY OF TEXT { "LITTLE", "BIG" }; 

TYPE
  M3BackendMode_t =
  {
    (* The primary modes are currently 0 and 3. *)
    IntegratedObject,   (* "0"  -- don't call m3_backend, 
                                   M3CG produces object code *)
    IntegratedAssembly, (* "1"  -- don't call m3_backend, 
                                   M3CG produces assembly code, run asm. *)
    (* External modes emit cm3 IR to a file, then the gcc-derived backend. *) 
    ExternalObject,     (* "2"  -- call m3_backend, it produces object code *)
    ExternalAssembly,   (* "3"  -- call m3_backend, it produces assembly code, run asm *)
    C,                  (* "4"  -- don't call m3_backend, call compile_c, 
                                   M3CG produces C *)
    IntLlvmObj,         (* "5"  -- M3CG uses llvm to directly produce object code. *)    
    IntLlvmAsm,         (* "6"  -- M3CG uses llvm to directly produce assembly code,
                                   run asm. *)  
    ExtLlvmObj,         (* "7"  -- M3CG produces llvm bitcode.  call compile_llvm. 
                                   It produces object code. *) 
    ExtLlvmAsm,         (* "8"  -- M3CG produces llvm bitcode.  call compile_llvm. 
                                   It produces assembly code, run asm. *) 
    (* StAloneLlvm modes emit cm3 IR to a file, then run a stand-alone executable to
       translate it to llvm IR. *) 
    StAloneLlvmObj,     (* "9"  -- call m3llvm, then call compile_llvm.
                                   It produces object code. *)
    StAloneLlvmAsm,     (* "10" -- call m3llvm, then call compile_llvm.
                                   It produces assembly code, run asm. *)
    (* MSIR modes: m3front emits LLVM IR directly (no M3CG output, no m3llvm). *)
    MSIRObj,            (* "11" -- m3front emits LLVM IR; call compile_llvm -> object. *)
    MSIRAsm             (* "12" -- m3front emits LLVM IR; call compile_llvm -> asm -> object. *)
  };

CONST
  BackendModeStrings = ARRAY M3BackendMode_t OF TEXT
  { "IntegratedObject",
    "IntegratedAssembly",
    "ExternalObject",
    "ExternalAssembly",
    "C",
    "IntLlvmObj", 
    "IntLlvmAsm", 
    "ExtLlvmObj", 
    "ExtLlvmAsm",
    "StAloneLlvmObj",
    "StAloneLlvmAsm",
    "MSIRObj",
    "MSIRAsm"
   };

  TYPE MT = M3BackendMode_t; 

  CONST BackendIntegratedSet = SET OF M3BackendMode_t 
    { MT.IntegratedObject, MT.IntegratedAssembly, MT.IntLlvmObj, MT.IntLlvmAsm };
    (* Modes where cm3 executable produces assembly or object code. *)
(* Check: Do we want to consider C integrated? *) 

  CONST BackendM3ccSet = SET OF M3BackendMode_t 
    { MT.ExternalObject, MT.ExternalAssembly }; 
    (* Modes using the external gcc-derived code generator m3cc. *)

  CONST BackendLlvmSet = SET OF M3BackendMode_t 
    { MT.ExtLlvmObj, MT.ExtLlvmAsm, MT.IntLlvmObj, MT.IntLlvmAsm}; 
    (* Modes linking to the llvm infrastructure to generate assembly or object code. *)

  CONST BackendStAloneLlvmSet = SET OF M3BackendMode_t
    { MT.StAloneLlvmObj, MT.StAloneLlvmAsm };
    (* Modes using standalone translator m3llvm, from cm3 IR to llvm IR. *)

  CONST BackendMSIRSet = SET OF M3BackendMode_t
    { MT.MSIRObj, MT.MSIRAsm };
    (* Modes where m3front emits LLVM IR directly via MSIR; no M3CG output. *)

  CONST BackendCSet = SET OF M3BackendMode_t { MT.C };
    (* Modes using the C-generating code generator plus a C compiler. *) 

  CONST BackendAsmSet = SET OF M3BackendMode_t
    { MT.IntegratedAssembly, MT.ExternalAssembly, MT.ExtLlvmAsm, MT.IntLlvmAsm,
      MT.StAloneLlvmAsm, MT.MSIRAsm };
    (* Modes that require the builder to run the assembler. *) 
    (* NOTE: C may require separate assembly, but the C compiler does it. *)

  CONST BackendLlvmAsmSet = SET OF M3BackendMode_t 
    { MT.ExtLlvmAsm, MT.IntLlvmAsm, MT.StAloneLlvmAsm }; 

  CONST BackendSet = SET OF M3BackendMode_t
    {
      MT.IntegratedObject,
      MT.IntegratedAssembly,
      MT.ExternalObject,
      MT.ExternalAssembly,
      MT.C,
      MT.ExtLlvmObj,
      MT.ExtLlvmAsm,
      MT.IntLlvmObj,
      MT.IntLlvmAsm,
      MT.StAloneLlvmObj,
      MT.StAloneLlvmAsm,
      MT.MSIRObj,
      MT.MSIRAsm
    };
  
(* Provoke compile errors: *) 
  BackendIntegratedXXX
    = ARRAY M3BackendMode_t OF BOOLEAN
        { TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
          FALSE, FALSE };
        (* MSIRObj, MSIRAsm: m3front runs but M3CG output is discarded. *)

  BackendUsesLlvmXXX
    = ARRAY M3BackendMode_t OF BOOLEAN
        { FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
          FALSE, FALSE };
        (* MSIRObj, MSIRAsm: MSIR emits LLVM IR text directly, not via LLGen bitcode. *)

  (* BackendAssembly = ARRAY M3BackendMode_t OF BOOLEAN { FALSE, TRUE, FALSE, TRUE, FALSE };  *)

(*-------------------------------------------------------- initialization ---*)

PROCEDURE Init 
  (system: TEXT; osname := "POSIX"; backend_mode := M3BackendMode_t.ExternalAssembly)
: BOOLEAN;
(* Initialize the variables of this interface to reflect the architecture
   of "system".  Returns TRUE iff the "system" was known and the initialization
   was successful.  *)

PROCEDURE SetExtended (format: TEXT): BOOLEAN;
(* Set EXTENDED's format, "binary64" or "binary128", as the target's
   configuration states it (EXTENDED_FORMAT); call after Init.  Returns
   FALSE, changing nothing, for any other format.  A binary64 EXTENDED is
   aligned as LONGREAL is.  Init's own choice, binary128 on AMD64_LINUX
   and binary64 elsewhere, stands where the configuration does not say,
   as an older installed one does not (#1665).  A binary128 EXTENDED is
   16-byte aligned unless the configuration says otherwise
   (SetExtendedAlign). *)

PROCEDURE SetExtendedAlign (align: INTEGER): BOOLEAN;
(* Set EXTENDED's alignment, in bits, as the target's configuration
   states it (EXTENDED_ALIGN), where its C compiler aligns EXTENDED's C
   type otherwise than SetExtended does, as one whose binary128 long double
   is 8-byte aligned.  Call after SetExtended.  Returns FALSE,
   changing nothing, unless "align" is a power of two from 8 to EXTENDED's
   size. *)

VAR (*CONST*)
  System_name: TEXT := NIL; (* initialized by "Init" *)
  OS_name: TEXT := NIL; (* initialized by "Init" *)

(*------------------------------------------ machine/code generator types ---*)

TYPE (* machine supported types *)
  CGType = {
    Word8,  Int8,    (* 8-bit, unsigned & signed integer *)
    Word16, Int16,   (* 16-bit, unsigned & signed integer *)
    Word32, Int32,   (* 32-bit, unsigned & signed integer *)
    Word64, Int64,   (* 64-bit, unsigned & signed integer *)
    Reel,            (* single precision reals *)
    LReel,           (* double precision reals *)
    XReel,           (* extended precision reals *)
    Addr,            (* addresses *)
    Struct,          (* a block of memory *)
    Void             (* not-a-type *)
  };

CONST
  TypeNamesFixedWidth = ARRAY CGType OF TEXT {
    "Word8  ", "Int8   ", "Word16 ", "Int16  ",
    "Word32 ", "Int32  ", "Word64 ", "Int64  ",
    "Reel   ", "LReel  ", "XReel  ",
    "Addr   ", "Struct ", "Void   "
  };

  TypeNamesDotted = ARRAY CGType OF TEXT {
    "Word.8",  "Int.8",
    "Word.16", "Int.16",
    "Word.32", "Int.32",
    "Word.64", "Int.64",
    "Reel", "LReel", "XReel",
    "Addr",
    "Struct",
    "Void"
  };

  TypeNames = ARRAY CGType OF TEXT {
    "Word8",  "Int8",
    "Word16", "Int16",
    "Word32", "Int32",
    "Word64", "Int64",
    "Reel", "LReel", "XReel",
    "Addr",
    "Struct",
    "Void"
  };

  SignedType = ARRAY CGType OF BOOLEAN {
     FALSE, TRUE,  FALSE, TRUE,  (* Word8 .. Int16 *)
     FALSE, TRUE,  FALSE, TRUE,  (* Word32 .. Int64 *)
     TRUE,  TRUE,  TRUE,         (* Reel .. XReel *)
     FALSE, FALSE, FALSE         (* Addr .. Void *)
  };

CONST
  OrdinalType = ARRAY CGType OF BOOLEAN {
    TRUE,  TRUE,  TRUE,  TRUE,   (* Word.8, Int.8, Word.16, Int.16 *)
    TRUE,  TRUE,  TRUE,  TRUE,   (* Word.32, Int.32, Word.64, Int.64 *)
    FALSE, FALSE, FALSE,         (* Reel, LReel, XReel *)
    TRUE,  FALSE, FALSE          (* Addr, Struct, Void *)
  };

CONST
  FloatType = ARRAY CGType OF BOOLEAN {
    FALSE, FALSE, FALSE, FALSE,  (* Word.8, Int.8, Word.16, Int.16 *)
    FALSE, FALSE, FALSE, FALSE,  (* Word.32, Int.32, Word.64, Int.64 *)
    TRUE,  TRUE,  TRUE,          (* Reel, LReel, XReel *)
    FALSE, FALSE, FALSE          (* Addr, Struct, Void *)
  };

(*-------------------------------------------------------- integer values ---*)

(* The bits of a target integer (in 2's complement) are stored in
   an array of small host values, with the low order bits in the first
   element of the array. *)

TYPE
  Int = TInt.Int;
  IByte = TInt.IByte;

TYPE
  Int_type = RECORD
    cg_type : CGType;    (* representation *)
    size    : CARDINAL;  (* bit size *)
    align   : CARDINAL;  (* minimum bit alignment *)
    pack    : CARDINAL;  (* minimum width bit packing *)
    bytes   : CARDINAL;  (* byte size *)
    min     : Int;       (* minimum value of this type *)
    max     : Int;       (* maximum value of this type *)
  END;

(*------------------------------------------------- floating point values ---*)

TYPE
  Precision = { Short, Long, Extended };

  Float = (*OPAQUE*) RECORD
    pre  : Precision;
    bits : FloatBits;
  END;
  (* A target floating-point value: its IEEE 754 encoding in the target's
     format for 'pre' -- binary32 for REAL, binary64 for LONGREAL, and for
     EXTENDED binary64 or binary128 as Extended.size says -- least
     significant byte first, the bytes beyond the format's zero.  It does
     not depend on the host: a compiler whose own EXTENDED is binary64
     holds a binary128 EXTENDED exactly.  Only TFloat looks inside. *)

  FloatBits = ARRAY [0..15] OF BITS 8 FOR [0..255];

  Float_type = RECORD
    cg_type : CGType;     (* representation *)
    pre     : Precision;  (* precision *)
    size    : CARDINAL;   (* bit size *)
    align   : CARDINAL;   (* minimum bit alignment *)
    bytes   : CARDINAL;   (* byte size *)
    min     : Float;      (* minimum value of this type *)
    max     : Float;      (* maximum value of this type *)
  END;

(*----------------------------------------------- machine supported types ---*)

(* Build a generic 32-bit/IEEE system description.
   Code in Target.m3 will change values as appropriate for 64-bit and any other
   target properties. *)

VAR (*CONST*)
  (* The following differ in size and alignment for 32/64-bit targets. *)
  Address   := Addr32;
  Integer   := Int32; 
  Word      := Word32;
  (* The following differ only in alignment. *) 
  Longint   := Int64;
  Long      := Word64;
  Longreal  := Float_type{CGType.LReel, Precision.Long, 64, 64, 8,
                 Float{Precision.Long, MinBinary64},
                 Float{Precision.Long, MaxBinary64}};
  Extended  := Float_type{CGType.XReel, Precision.Extended, 64, 64, 8,
                 Float{Precision.Extended, MinBinary64},
                 Float{Precision.Extended, MaxBinary64}};
                 (* Init sets it for the target *)

CONST
  (*                   cg_type,   size, align, pack, bytes, min, max *)
  Addr32    = Int_type{CGType.Addr,   32, 32, 32, 4, TInt.Zero, TWord.Max32};
  Addr64    = Int_type{CGType.Addr,   64, 64, 64, 8, TInt.Zero, TWord.Max64};
  Int8      = Int_type{CGType.Int8,    8,  8,  8, 1, TInt.Min8, TInt.Max8};
  Int16     = Int_type{CGType.Int16,  16, 16, 16, 2, TInt.Min16, TInt.Max16};
  Int32     = Int_type{CGType.Int32,  32, 32, 32, 4, TInt.Min32, TInt.Max32};
  Int64     = Int_type{CGType.Int64,  64, 64, 64, 8, TInt.Min64, TInt.Max64};
  Word8     = Int_type{CGType.Word8,   8,  8,  8, 1, TInt.Zero,  TWord.Max8};
  Word16    = Int_type{CGType.Word16, 16, 16, 16, 2, TInt.Zero, TWord.Max16};
  Word32    = Int_type{CGType.Word32, 32, 32, 32, 4, TInt.Zero, TWord.Max32};
  Word64    = Int_type{CGType.Word64, 64, 64, 64, 8, TInt.Zero, TWord.Max64};
  Char      = Word8;
  Void      = Int_type{CGType.Void,  0,  8,  0, 0, TInt.Zero, TInt.Zero};
  Real      = Float_type{CGType.Reel, Precision.Short, 32, 32, 4,
                Float{Precision.Short, MinBinary32},
                Float{Precision.Short, MaxBinary32}};

  (* the largest finite values of the IEEE formats, and their negations *)
  MaxBinary32  = FloatBits{16_FF, 16_FF, 16_7F, 16_7F, 0, ..};
  MinBinary32  = FloatBits{16_FF, 16_FF, 16_7F, 16_FF, 0, ..};
  MaxBinary64  = FloatBits{16_FF, 16_FF, 16_FF, 16_FF,
                           16_FF, 16_FF, 16_EF, 16_7F, 0, ..};
  MinBinary64  = FloatBits{16_FF, 16_FF, 16_FF, 16_FF,
                           16_FF, 16_FF, 16_EF, 16_FF, 0, ..};
  MaxBinary128 = FloatBits{16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF,
                           16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF,
                           16_FE, 16_7F};
  MinBinary128 = FloatBits{16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF,
                           16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF, 16_FF,
                           16_FE, 16_FF};

CONST (* sorted list of supported machine alignments *)
  Alignments = ARRAY [0..4] OF CARDINAL{8, 16, 32, 64, 128};

(*------------------------------------------------------- procedure calls ---*)

TYPE
  CallingConvention = REF RECORD
    name               : TEXT;
    m3cg_id            : INTEGER;
    args_left_to_right : BOOLEAN;
    results_on_left    : BOOLEAN;
    standard_structs   : BOOLEAN;
  END;

VAR (*CONST*)
  DefaultCall: CallingConvention := NIL;
CONST CDECL = 0;   (* use with ConventionFromID *)
CONST STDCALL = 1; (* use with ConventionFromID *)

PROCEDURE FindConvention (nm: TEXT): CallingConvention;
(* Return the convention with name "nm".  Otherwise, return NIL. *)

PROCEDURE ConventionFromID (id: INTEGER): CallingConvention;
(* Return the convention with "m3cg_id" "id".  Otherwise, return NIL. *)


(*
  name => the name recognized in an <*EXTERNAL*> pragma, or as a prefix
          to a PROCEDURE declaration. 

  m3cg_id => tag used to indicate convention to the back end.

  args_left_to_right => Procedure arguments should be pushed
                        left->right or right->left.

  results_on_left => when the front-end is passing structures the return
                     result is the left-most parameter.  Otherwise, it is
                     the right-most parameter.

  standard_structs =>
     TRUE => the front-end will take care of all structure passing:
       by VALUE parameters: callers pass the address of the structure
          and the callee copies it into a temporary.
       return results: the caller passes as the left-most or right-most
          parameter the address of the temporary that will hold the result
          and the callee copies the value there.
     FALSE =>
       by VALUE parameters: the back-end is responsible.
          (ie. M3CG.T.Pop_struct will be called)
       return results: the caller passes as the left-most or right-most
          parameter the address of the temporary that will hold the result
          and the callee copies the value there.  The start_call, call,
          and exit_proc methods are called with t=Struct.
*)

(*--------------------------------------------------------------- atomics ---*)

VAR (*CONST*)
  Atomic_lock_free: ARRAY [CGType.Word8 .. CGType.Addr] OF BOOLEAN;
  (* TRUE => platform has lock-free atomic primitives for this type *)

(*--------------------------------------------------- misc. configuration ---*)

(* sizes are specified in bits *)

TYPE Endian = { Undefined, Little, Big };
VAR endian: Endian;
  (* Little => byte[0] of an integer contains its least-significant bits *)

CONST
  Byte = 8;  (* minimum addressable unit (in bits) *)

  (* Is the jmpbuf for RTExFrame allocated with alloca,
     or does the frontend know its size?
     RTExFrame.Alloca_jmpbuf and Target.Alloca_jmpbuf must match.
     This could become FALSE again, if the backend learns of jmp_buf,
     and jmp_buf is again embedded in the larger structs and m3front
     does not do that layout. *)
  Alloca_jmpbuf = TRUE;

  (* If Alloca_jmpbuf = FALSE, then this is the size of a jmp_buf.
     If Alloca_jmpbuf = TRUE, then this is not used. *)
  Jumpbuf_size = 0; (* size of a "jmp_buf" *)

  Structure_size_boundary: CARDINAL = 8;
  (* Every structure size must be a multiple of this.
   * In gcc, this is 8 almost always.
   * arm32 has multiple ABIs.
   * In some ABIs, the default is 32.
   * For Linux/arm32, it is 8.
   * For arm32, it is changable on the command line, deprecated, to 8, 16, 64.
   *
   * Comments suggest it might have been not 8 for M68k, SH, and PA. *)

  PCC_bitfield_type_matters = TRUE;
  (* TRUE => the C compiler uses the type rather than the size of
   * a bit-field to compute the alignment of the struct
   *
   * What this means is:
   * Always:
   *   sizeof(struct { int a; }) == 4
   *   sizeof(struct { char a; }) == 1
   *
   * PCC_bitfield_type_matters = false:
   *   sizeof(struct { int a : 8; }) == 1
   *
   * PCC_bitfield_type_matters = true:
   *   sizeof(struct { int a : 8; }) == 4
   *
   * Bitfields are aligned by their type, not their size,
   * affecting then the alignment of the container.
   *
   * This is true for the vast majority of gcc targets.
   *
   * In Modula3 this presumably translates to:
   * Always:
   *   BYTESIZE(RECORD a:int; END) == 4
   *   BYTESIZE(RECORD a:CHAR; END) == 1
   *
   * PCC_bitfield_type_matters = false:
   *   BYTESIZE(RECORD BITS 8 FOR a:int; END) == 1
   *
   * PCC_bitfield_type_matters = true:
   *   BYTESIZE(RECORD BITS 8 FOR a:int; END) == 4
   *)

  (* NIL checking *)
  CONST First_readable_addr: CARDINAL = 4096 (* * Char.size *);
  (* Read or write references to addresses in the range [0..First_readable-1]
     will cause an address faults.  Hence, no explicit NIL checks are needed
     for dereferencing with referent sizes in this range.

     m3front only checks the size of surrounding accessed type,
     i.e. the field or array the element is within. This is overly conservative.

     Historically this was off by 8. Historically we tried to use the more
     target specific page size, like 8K on SPARC (and could be on Alpha
     and IA64 also). But in the name of removing target-specificity, just 4K always.

     Additional comments on the matter:
       The effect of First_readable_addr is that (static?) array indices
       (offsets) lower than it (and positive?) do not have a NULL check on the
       array base.  Reading NULL + an offset less than First_readable_addr is
       assumed to access violate the same as reading NULL. It is a nice
       optimization.  Setting the value too low results in correct but
       suboptimal code.  However just setting it to a small non-zero number
       should provide most of the benefit.  Setting the value too high results
       in missing NULL checks -- a loss of safety enforcement.  Typically
       setting it to one hardware page is a good estimate, since if NULL is
       not accessible, nor is any address on the same page. As well, setting
       it to getpagesize, whatever the granularity of mmap/VirtualAlloc, often
       larger than a hardware page, is another good guess.

       Historically this value was off by a factor of 8.
       Historically we used 8K for Sparc. Probably should for IA64 and Alpha.
       But now we use 4K for all, which is ok.

       As well, it is not about static array references currently.
       It is about the size of the containing type, even if accessing
       a small offset.
    *)

  (* floating point values *)
  All_floats_legal = TRUE;
  (* If all bit patterns are "legal" floating point values (i.e. they can
   * be assigned without causing traps or faults).
   * This is true for all targets except VAX.
   *)

VAR (*CONST*)

  Has_stack_walker: BOOLEAN;
  (* TRUE => generate PC-tables for exception scopes.  Otherwise, generate
       an explicit stack of exception handler frames. *)

  Has_SEH: BOOLEAN;
  (* TRUE => ex_seh: exceptions are Windows structured exception handling
       in C (MSIR-design O24, decision 1 as amended 2026-12-24; AMD64_NT,
       ARM64_NT).  MSIRToC lowers every unit, TRY EXCEPT to __try/__except,
       TRY FINALLY and LOCK to __try/__finally, RAISES checks to a filter at
       the procedure's boundary, and m3core's ex_seh runtime raises with
       RaiseException.  Has_stack_walker is FALSE then: the front end
       compiles as for ex_frame, and nothing is C++. *)

  MSIRC: BOOLEAN;
  (* TRUE => in the C back end mode MSIRToC writes every unit from the front
       end, strictly, as under @M3msircstrict: a unit it cannot lower is an
       error, and @M3nomsirc[=UNITS] sends units to MSIRToM3CG and M3C.  The
       configuration asks for it with M3_MSIRC (MSIR-design O24 step 7i);
       only on an ex_frame or ex_seh target, since MSIRToC lowers no
       ex_stack. *)

  Sigsetjmp: BOOLEAN; (* one param or two? *)
  Setjmp: TEXT;
  (* The C name of the routine used to capture the machine state in
       an exception handler frame. *)

  CONST Aligned_procedures = FALSE;
  (* TRUE => all procedure values are aligned to at least Integer.align
     and can be safely dereferenced.  Otherwise, the code generated to
     test for nested procedures passed as parameters must be more
     elaborate (e.g. HPPA). *)

TYPE
  ClosureEncoding = {Marker, LowBit, TopBit};
  (* How a procedure value that is a closure (a nested procedure passed as
     an actual, M3RT's CL_* record: marker word, procedure, frame) is told
     from a plain procedure (MSIR-design O18):

     LowBit: the value is the record's address plus 1.  Every code address
       has its low bit clear on the instruction set (AArch64, RISC-V,
       S390X, PowerPC, SPARC, MIPS), C functions included, so a value is a
       closure if its low bit is set: a test on the value as an integer.
     TopBit: the value is the record's address with its top bit set.  On
       AMD64 every user-mode address is below 2^47 (2^56 with five-level
       paging), so a value is a closure if it is negative as a signed
       integer, whatever the alignment of code.
     Marker: the value is the record's address.  Code alignment is not
       fixed (I386, Thumb's mode bit on ARM32, Wasm's table indices), so a
       value is a closure if it is aligned to Integer.align, not NIL, and
       its first word is M3RT.CL_marker_value, as master's CG.If_closure.

     It is part of the target's ABI: every unit of a program, and m3core,
     must be compiled with the same encoding. *)

VAR (*CONST*)
  Closure_encoding: ClosureEncoding;
  (* Set by Init from the architecture, not by the configuration. *)

(* Backend uses contextual typenames. i.e. on declare_param, etc.
 * These are expensive? to produce so optional. *)
VAR Typenames := FALSE;

(* Ideally the value 0 would be uninitialized, but it is used publically in Quake? *)
VAR BackendMode: M3BackendMode_t;
VAR BackendModeInitialized := FALSE;

PROCEDURE SetBuild_dir(build_dir: TEXT);
PROCEDURE CleanupSourcePath(file: TEXT): TEXT;

CONST WideChar16Max = 16_FFFF;
CONST WideChar32Max = 16_10FFFF;

PROCEDURE SetWideChar16 ();
PROCEDURE SetWideChar32 ();

PROCEDURE IsWideChar32 (): BOOLEAN; (* WideCharSize() = 32 *)
PROCEDURE WideCharSize (): INTEGER;
PROCEDURE WideCharMax (): INTEGER;
PROCEDURE WideCharNumber (): INTEGER; (* WideCharMax() + 1 *)

(*------------------------------------------------------------- LLVM ---*)

PROCEDURE SetLLVMTarget (triple, datalayout: TEXT);
(* Set the LLVM target triple and data layout, as the target's
   configuration states them (LLVM_TRIPLE, LLVM_DATALAYOUT), for the back
   ends that write LLVM IR (MSIRObj, MSIRAsm), so that no target table is
   needed in the compiler (MSIR-design O19).  NIL or empty for either
   means the configuration does not say: then that line is left out of the
   IR, and for the data layout LLVM takes its own for the triple. *)

VAR (*CONST*)
  LLVM_Triple: TEXT := NIL; (* set by "SetLLVMTarget" *)
  LLVM_DataLayout: TEXT := NIL; (* set by "SetLLVMTarget" *)

END Target.
