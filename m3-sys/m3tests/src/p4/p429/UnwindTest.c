/* a test of generating a backtrace with libunwind.
* Run it, and run it under a debugger, break on ntdll!RtlCaptureContext
* and observe stack and compare to what it prints. They match.
*
* For example:
*
* 0:000> k
*
* Child-SP          RetAddr               Call Site
* 000000e9`6f32ee58 00007ff6`a783731e     ntdll!RtlCaptureContext
* 000000e9`6f32ee60 00007ff6`a7837419     m3unwind_test!show_backtrace+0x8e
* 000000e9`6f32f8e0 00007ff6`a7837e78     m3unwind_test!main+0x9
* (Inline Function) --------`--------     m3unwind_test!invoke_main+0x22
* 000000e9`6f32f910 00007ffc`fb18dda7
* m3unwind_test!__scrt_common_main_seh+0x10c 000000e9`6f32f950
* 00007ffc`fbcfee4c     KERNEL32!BaseThreadInitThunk+0x17 000000e9`6f32f980
* 00000000`00000000     ntdll!RtlUserThreadStart+0x2c
*
* 0:000> g
* ip:7ff6a783731e sp:e96f32ee60 ofp:8E
* ip:7ff6a7837419 sp:e96f32f8e0 ofp:9
* ip:7ff6a7837e78 sp:e96f32f910 ofp:10C
* ip:7ffcfb18dda7 sp:e96f32f950 ofp:17
* ip:7ffcfbcfee4c sp:e96f32f980 ofp:2C
*
* The test compares RtlCaptureStackBackTrace to RtlVirtualUnwind on all platforms
* and to fast frame pointer unwind on ARM64. */
#include <stdio.h>
#include "m3core.h"
#if !(defined (_WIN32) || defined (__CYGWIN__))
#ifdef __cplusplus
extern "C" {
#endif
/* Stubs for non-NT platforms to link. */
void UnwindTest_set_mode(GCC_ATTRIBUTE_UNUSED INTEGER mode) { }
void UnwindTest_show_backtrace(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_unwind_null_function_entry(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_eh_show_backtrace(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_eh_DumpStack(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_Init(void) {}
void UnwindTest_StackBounds(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_FrameFromContext (GCC_ATTRIBUTE_UNUSED void* f, GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
#ifdef __cplusplus
}
#endif
#else
/* Rebuild m3core test variant. */
#define M3UNWIND_TEST 1
/* Config is one atomic global. All implications from it are computed
* and cached in context/cursor instances, not globals. */
int volatile m3_unwind_arm64_fast = 1;
#include "m3unwind.c"
#include <stdio.h>
#ifdef __cplusplus
extern "C" {
#endif

#define RetailAssert(x) ((void) ((x) ? ((void)0) : (fprintf(stderr, "%s(%d): assert failed: %s\n", __FILE__, __LINE__, #x), abort ())))

/* ARM64 test form can use RtlVirtualUnwind. Production cannot.
* Production maintains internal flexible/inefficient structure (global
* is_fast capture and queried. */
void UnwindTest_set_mode(INTEGER mode)
{
#if M3_UNWIND_SOMETIMES_FAST
   m3_unwind_arm64_fast = !!mode;
#endif
}

static int no_printf(const char* format, ...) {return 0;}

int volatile m3_unwind_test_hardware_exception;

/* Declare GetCurrentThreadStackLimits in case it is not declared, e.g. _WIN32_WINNT < 0x0602 (Windows 8). */
WINBASEAPI void WINAPI GetCurrentThreadStackLimits (PULONG_PTR LowLimit, PULONG_PTR HighLimit);

/* Declare RtlCaptureStackBackTrace in case it is not declared, e.g. _WIN32_WINNT < 0x0502 (Windows 2003). */
NTSYSAPI WORD NTAPI RtlCaptureStackBackTrace (DWORD FramesToSkip, DWORD FramesToCapture, PVOID *BackTrace, PDWORD BackTraceHash);

#if defined (_MSC_VER) && defined (UNWINDTEST_MAIN)

#define M3_ONECORE 1

#pragma comment (lib, "onecore.lib")

WINBASEAPI BOOL WINAPI QueryVirtualMemoryInformation (HANDLE Process, const VOID* VirtualAddress,
    WIN32_MEMORY_INFORMATION_CLASS MemoryInformationClass, PVOID MemoryInformation,
    SIZE_T MemoryInformationSize, PSIZE_T ReturnSize);

#else

#define M3_ONECORE 0

#endif

void UnwindTest_StackBounds(BOOLEAN verbose)
{
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  SIZE_T stackLimitHigh = 0;
  SIZE_T stackLimitLow = 0;
  MEMORY_BASIC_INFORMATION virtualQueryStack = {0};
  MEMORY_BASIC_INFORMATION virtualQueryStackLimit = {0};
  MEMORY_BASIC_INFORMATION virtualQueryStackLimitMinus1 = {0};
  size_t stack = (size_t)&virtualQueryStack;
  PCH pstack = (PCH)&virtualQueryStack;

  /* Get stack bounds to guide unwind bounds.
  *
  * GetCurrentThreadStackLimits on Windows 8 gives the reserve bounds.
  *
  * VirtualQuery with address of local gives the bottom of the reserve
  * and the bottom and size of the current protection range. It does not give stack stop.
  *
  * QueryVirtualMemoryInformation would give the same information as GetCurrentThreadStackLimits.
  *
  * TEB members StackBase (top) and StackLimit (bottom) are public
  * and give the current commit bounds, within the reserve bounds.
  *
  * Address of local is within commit and further correctly limits unwind.
  */
  GetCurrentThreadStackLimits (&stackLimitLow, &stackLimitHigh);
  RetailAssert (VirtualQuery (pstack, &virtualQueryStack, sizeof (virtualQueryStack)) >= sizeof (virtualQueryStack));
  RetailAssert (VirtualQuery (NtCurrentTib ()->StackLimit, &virtualQueryStackLimit, sizeof (virtualQueryStackLimit)) >= sizeof (virtualQueryStackLimit));

  print ("VirtualQuery.AllocationBase: %p\n", virtualQueryStack.AllocationBase);
  print ("VirtualQuery.BaseAddress: %p\n", virtualQueryStack.BaseAddress);
  print ("VirtualQuery.RegionSize: %zX\n", virtualQueryStack.RegionSize);

  print ("stackLimitHigh: %zX\n", stackLimitLow);
  print ("stackLimitLow:  %zX\n", stackLimitHigh);

  RetailAssert (stack >= stackLimitLow);
  RetailAssert (stack < stackLimitHigh);

  RetailAssert (stackLimitLow == (size_t)virtualQueryStack.AllocationBase);
  RetailAssert (virtualQueryStack.State == MEM_COMMIT) ;
  RetailAssert (virtualQueryStack.Protect == PAGE_READWRITE);
  RetailAssert (pstack >= (PCH)virtualQueryStack.BaseAddress);

  RetailAssert (NtCurrentTib ()->StackBase == (PCH)stackLimitHigh);
  RetailAssert ((PCH)NtCurrentTib ()->StackLimit >= (PCH)stackLimitLow);
  RetailAssert ((PCH)NtCurrentTib ()->StackLimit < (PCH)stackLimitHigh);

  RetailAssert (virtualQueryStackLimit.State == MEM_COMMIT);
  RetailAssert (virtualQueryStackLimit.Protect == PAGE_READWRITE);
  RetailAssert (pstack >= (PCH)virtualQueryStackLimit.BaseAddress);

#if M3_ONECORE
  WIN32_MEMORY_REGION_INFORMATION regionInfo = {0};
  RetailAssert (QueryVirtualMemoryInformation (GetCurrentProcess(), &regionInfo, MemoryRegionInfo, &regionInfo, sizeof (regionInfo), 0));

  print ("QueryVirtualMemoryInformation.AllocationBase: %p\n", regionInfo.AllocationBase);
  print ("QueryVirtualMemoryInformation.RegionSize: %zX\n", regionInfo.RegionSize);
  RetailAssert (regionInfo.AllocationBase == (PVOID)stackLimitLow);
  RetailAssert ((regionInfo.RegionSize + (SIZE_T)regionInfo.AllocationBase) == stackLimitHigh);
#endif
}

M3_NO_INLINE
void UnwindTest_show_backtrace(BOOLEAN verbose)
{
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  size_t unw_backtrace[99] = {0};
  PVOID RtlBackTrace[99] = {0};
  unw_cursor_t cursor = {0};
  unw_proc_info_t info = {0};
  unw_word_t ip = 0;
  char name[50] = {0};
  size_t name_len = 50;
  unw_word_t ofp = 0;
  int ret = 0;
  unw_word_t sp = 0;
  unw_context_t uc = {0};
  int i = 0;

  RtlCaptureStackBackTrace(0, 99, RtlBackTrace, 0);
  print("RtlCaptureStackBackTrace: 0:%p 1:%p 2:%p 3:%p\n", RtlBackTrace[0], RtlBackTrace[1],
         RtlBackTrace[2], RtlBackTrace[3]);

  unw_getcontext(&uc);
  unw_init_local(&cursor, &uc);
  do {
    unw_get_reg(&cursor, UNW_REG_IP, &ip);
    unw_get_reg(&cursor, UNW_REG_SP, &sp);
    print("unw_backtrace[%d]: ip:%llx sp:%llx", i, (unsigned long long)ip, (unsigned long long)sp);

    ret = unw_get_proc_name(&cursor, name, name_len, &ofp);
    unw_get_proc_info(&cursor, &info);
    if (name[0]) print(" name:%s", name);
    print(" [%p+%lX-%p)", (char*)info.start_ip, (unsigned long)ofp,
           (char*)info.end_ip);
    print("\n");
    unw_backtrace[i++] = ip;
  } while (unw_step(&cursor) > 0 && ip);

  /* The first entry varies, return address within this function. */
#if !defined (UNWIND_TEST_FULLOPT)
#if AMD64 /* AMD64 under emulation can have an extra frame from RtlCaptureStackBackTrace, a thunk between emulator and native. */
  i = 1;
#else
  i = 0;
#endif
  RetailAssert(unw_backtrace[1] == (size_t)RtlBackTrace[1] || unw_backtrace[1] == (size_t)RtlBackTrace[1 + i]);
#if ARM64
  /* ARM64 RtlVirtualUwind does much better than RtlCaptureStackBackTrace when there is a hardware exception, making these comparisons difficult. */
  if (m3_unwind_test_hardware_exception && !m3_unwind_arm64_fast)
    return;
#endif
  RetailAssert(unw_backtrace[2] == (size_t)RtlBackTrace[2] || unw_backtrace[2] == (size_t)RtlBackTrace[2 + i]);
  RetailAssert(unw_backtrace[3] == (size_t)RtlBackTrace[3] || unw_backtrace[3] == (size_t)RtlBackTrace[3 + i]);
  /* RtlBackTrace is truncated earlier on AMD64 (at least under emulation). */
  RetailAssert(unw_backtrace[4] == (size_t)RtlBackTrace[4] || unw_backtrace[4] == (size_t)RtlBackTrace[4 + i] || !RtlBackTrace[4 + i]);
  RetailAssert(unw_backtrace[5] == (size_t)RtlBackTrace[5] || unw_backtrace[5] == (size_t)RtlBackTrace[5 + i] || !RtlBackTrace[5 + i]);
#endif
}

extern char __ImageBase; /* Linker provides this symbol. */

void UnwindTest_unwind_null_function_entry(BOOLEAN verbose)
/* Test if RtlVirtualUnwind handles null function entry.
 * Current versions do, but surely older do not.
 */
{
#if M3_UNWIND_HAS_FUNCTION_ENTRY
  char leaf=0;
  char result=0;
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  PVOID handlerData = 0;
  ULONG_PTR frame = 0;
  PVOID stack = (PVOID)&result;
  CONTEXT context = {0};
  RtlCaptureContext(&context);

  /* Pretend that result has called leaf and unwind. */

#if ARM || ARM64
  context.Pc = (size_t)&leaf;
  context.Lr = (size_t)&result;
#elif ARM64EC
  ((PARM64EC_NT_CONTEXT)&context)->Pc = (size_t)&leaf;
  ((PARM64EC_NT_CONTEXT)&context)->Lr = (size_t)&result;
#elif AMD64
  context.Rsp = (size_t)&stack;
#elif M3UNWIND_I386
  context.Esp = (size_t)&stack;
#endif
  RetailAssert(&result != (PVOID)context.INSTRUCTION);
  RtlVirtualUnwind(0, (size_t)&__ImageBase, context.INSTRUCTION, 0, &context,
                   &handlerData, &frame, 0);
  print("%s leaf:%p intended_result:%p result:%p\n", __func__, &leaf, &result,
         (PVOID)context.INSTRUCTION);
  RetailAssert(&result == (PVOID)context.INSTRUCTION);
#endif
}

/* Test walking trap frames. */

M3_NO_INLINE
void UnwindTest_access_violate(void)
{
#if defined(_MSC_VER) || defined(__clang__)
  *(volatile char*)__LINE__; /* line instead of 0 to prevent identical code folding */
#endif
}

void UnwindTest_eh_show_backtrace(BOOLEAN verbose)
{
#if defined(_MSC_VER) || defined(__clang__)
  m3_unwind_test_hardware_exception = 1;
  __try {
    __try {
      UnwindTest_access_violate();
    } __except(UnwindTest_show_backtrace(verbose), 1) { }
  } __finally {
    m3_unwind_test_hardware_exception = 0;
  }
#endif
}

#if (defined(_MSC_VER) || defined(__clang__)) && M3_UNWIND_HAS_FUNCTION_ENTRY

#pragma optimize ("gx", on)
M3_NO_INLINE
void UnwindTest_FrameFromContext2Leaf (void)
{
  /* This function is a leaf and has no function entry. */
  *(volatile char*)__LINE__; /* line instead of 0 to prevent identical code folding */
}
#pragma optimize ("", on)

M3_NO_INLINE
void UnwindTest_FrameFromContext2NonLeaf (void)
{
  /* This function is not a leaf. */
  *(volatile char*)alloca(__LINE__);
  *(volatile char*)__LINE__; /* line instead of 0 to prevent identical code folding */
}

#endif

typedef M3Unwind_Frame Frame;

void RTStack__PrevFrame (Frame*, Frame*);
void RTStack__FrameFromContext (Frame *f, PCONTEXT context);
void UnwindTest_FrameFromContext (Frame* f, BOOLEAN verbose);

#if defined (UNWINDTEST_MAIN)
#if _M_AMD64
#pragma comment (lib, "../../../../../../m3-libs/m3core/AMD64_NT/m3core.lib.sa")
#endif
#if _M_ARM64
#pragma comment (lib, "../../../../../../m3-libs/m3core/ARM64_NT/m3core.lib.sa")
#endif
#if _M_IX86
#pragma comment (lib, "../../../../../../m3-libs/m3core/I386_NT/m3core.lib.sa")
#endif
#endif

void UnwindTest_FrameFromContextFilter1 (Frame* f, PCONTEXT context)
{
#if (defined(_MSC_VER) || defined(__clang__)) && M3_UNWIND_HAS_FUNCTION_ENTRY
  RTStack__FrameFromContext (f, context);
  RetailAssert (f->start_ip == (size_t)UnwindTest_FrameFromContext2NonLeaf);
  RetailAssert (f->pc >= (size_t)UnwindTest_FrameFromContext2NonLeaf);
  RTStack__PrevFrame (f, f);
  RetailAssert (f->start_ip == (size_t)UnwindTest_FrameFromContext);
  RetailAssert (f->pc > (size_t)UnwindTest_FrameFromContext);
#endif
}

void UnwindTest_FrameFromContextFilter2 (Frame* f, PCONTEXT context)
{
#if (defined(_MSC_VER) || defined(__clang__)) && M3_UNWIND_HAS_FUNCTION_ENTRY
  RTStack__FrameFromContext (f, context);
  RetailAssert (f->start_ip == 0 || f->start_ip == (size_t)UnwindTest_FrameFromContext2Leaf);
  RetailAssert (f->pc >= (size_t)UnwindTest_FrameFromContext2Leaf);
  RTStack__PrevFrame (f, f);
  RetailAssert (f->start_ip == (size_t)UnwindTest_FrameFromContext);
  RetailAssert (f->pc > (size_t)UnwindTest_FrameFromContext);
#endif
}

M3_NO_INLINE
void UnwindTest_FrameFromContext (Frame* f, BOOLEAN verbose)
{
#if (defined(_MSC_VER) || defined(__clang__)) && M3_UNWIND_HAS_FUNCTION_ENTRY
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  __try {
    UnwindTest_FrameFromContext2NonLeaf ();
  } __except (UnwindTest_FrameFromContextFilter1 (f, GetExceptionInformation ()->ContextRecord), 1) {
  }
  __try {
    UnwindTest_FrameFromContext2Leaf ();
  } __except (UnwindTest_FrameFromContextFilter2 (f, GetExceptionInformation ()->ContextRecord), 1) {
  }
#endif
}

void RTMachInfo__DumpStack (PCONTEXT);

int UnwindTest_eh_DumpStack_filter (PCONTEXT context, BOOLEAN verbose)
{
  if (verbose) RTMachInfo__DumpStack (context);
  return 1;
}

void UnwindTest_eh_DumpStack(BOOLEAN verbose)
{
#if defined(_MSC_VER) || defined(__clang__)
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  m3_unwind_test_hardware_exception = 1;
  __try {
    print("\n%s with context\n", __FUNCTION__);
    __try {
      UnwindTest_access_violate();
    /* The filter is still a compiler generated function we cannot get the
    * address of to register with the runtime. */
    } __except(UnwindTest_eh_DumpStack_filter (GetExceptionInformation()->ContextRecord, verbose)) {
    }

    print("\n%s without context\n", __FUNCTION__);
    __try {
      UnwindTest_access_violate();
    /* The filter is still a compiler generated function we cannot get the
    * address of to register with the runtime. */
    } __except(UnwindTest_eh_DumpStack_filter (0, verbose)) {
    }
  }
  __finally {
    m3_unwind_test_hardware_exception = 0;
  }
#endif
}

void KiUserExceptionDispatcher (void)
{
}

RT0__Proc UnwindTest_ProcInfo[] = {
#define PROC(x)  {(ADDRESS)x, #x},
  PROC (KiUserExceptionDispatcher) /* must be first */
  PROC (UnwindTest_eh_show_backtrace)
  PROC (UnwindTest_access_violate)
  PROC (UnwindTest_unwind_null_function_entry)
  PROC (UnwindTest_show_backtrace)
  PROC (UnwindTest_set_mode)
  PROC (UnwindTest_eh_DumpStack)
  PROC (UnwindTest_eh_DumpStack_filter)
  {0,0}
};

RT0__Module UnwindTest_ModuleInfo = {
  0, /* file */
  0, /* type_cells */
  0, /* type_cell_ptrs */
  0, /* full_rev */
  0, /* partial_rev */
  UnwindTest_ProcInfo, /* proc_info */
  0, /* try_scopes RTExStack.Scope */
  0, /* var_map RTTypeMap.T */
  0, /* gc_map reduced RTTypeMap.T */
  0, /* imports */
  0, /* link_state 0=unlinked 1=linking 2=linked */
  0, /* binder */
  3, /* gc_flags 0=none 1=gen 2=inc 3=both */
};

/* returns ADDRESS, as every binder does in C (m3core.h, RT0__Binder) */
ADDRESS UnwindTest_Binder(GCC_ATTRIBUTE_UNUSED INTEGER mode)
{
  return (ADDRESS)&UnwindTest_ModuleInfo;
}

/* So that UnwindTest_eh_DumpStack appears by name in DumpStack.
* We should do this for all extern functions. */
void UnwindTest_Init(void)
{
  RTLinker__AddUnit((RT0__Binder)UnwindTest_Binder);
}

#ifdef __cplusplus
}
#endif
#ifdef UNWINDTEST_MAIN

void RTLinker__InitRuntime(INTEGER argc, ADDRESS argv, ADDRESS envp, ADDRESS hinstance);

int main (int argc, char** argv, char** envp)
{
  Frame f = {0};

  RTLinker__InitRuntime(argc, (ADDRESS)argv, (ADDRESS)envp, 0);

  UnwindTest_ProcInfo[0].proc = (ADDRESS)GetProcAddress(LoadLibrary("ntdll.dll"), "KiUserExceptionDispatcher");

  UnwindTest_Init();

  UnwindTest_StackBounds(1);

  printf("KiUserExceptionDispatcher:%p main:%p UnwindTest_eh_show_backtrace:%p\n",
    UnwindTest_ProcInfo[0].proc, &main, &UnwindTest_eh_show_backtrace);

  for (m3_unwind_arm64_fast = 0; m3_unwind_arm64_fast <= 1; ++m3_unwind_arm64_fast)
  {
    if (m3_unwind_arm64_fast) printf("unwindtest_fast (ARM64 frame pointers)\n");
    else printf("unwindtest_slow (ARM64 RtlVirtualUnwind)\n");

    UnwindTest_eh_DumpStack(1);
    UnwindTest_show_backtrace(1);
    UnwindTest_unwind_null_function_entry(1);
    UnwindTest_eh_show_backtrace(1);
  }

  UnwindTest_FrameFromContext(&f, 1);

  printf("KiUserExceptionDispatcher:%p main:%p UnwindTest_eh_show_backtrace:%p\n",
    UnwindTest_ProcInfo[0].proc, &main, &UnwindTest_eh_show_backtrace);
}
#endif

#endif
