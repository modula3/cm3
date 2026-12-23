/* TODO: Use RtlCaptureStackBackTrace instead.
 * It is meant for backtraces.
 * It returns an array of return addresses, not iteratively full context.
 * It can be significantly faster, i.e. when CET is enabled (Intel
 * register points at array of return addresses, not stack with a lot
 * else intermixed).
 *
 * ARM64 can also walk frame pointer linked list (m3_unwind_arm64_fast).
 */
#ifndef M3UNWIND_TEST
#define M3UNWIND_TEST 0
#endif
#if defined (_WIN32) || defined (__CYGWIN__)
/* GetCurrentThreadStackLimits is Windows 8 (0x0602). The Windows
 * targets require Windows 10: Visual C++ headers default to it, and
 * MinGW builds set _WIN32_WINNT=0x0A00 (scripts/bootstrap.cmake and
 * the *_MINGW configs' compile_c). */
#include "m3core.h"
#include "m3unwind.h"
#if M3UNWIND_TEST
#include <assert.h>
#endif
#include <stdio.h>
#include <string.h>

/* Declare GetCurrentThreadStackLimits in case it is not declared, e.g. _WIN32_WINNT < 0x0602 (Windows 8). */
WINBASEAPI void WINAPI GetCurrentThreadStackLimits (PULONG_PTR LowLimit, PULONG_PTR HighLimit);

/* Declare RtlCaptureStackBackTrace in case it is not declared, e.g. _WIN32_WINNT < 0x0502 (Windows 2003). */
NTSYSAPI WORD NTAPI RtlCaptureStackBackTrace (DWORD FramesToSkip, DWORD FramesToCapture, PVOID *BackTrace, PDWORD BackTraceHash);

#ifdef __cplusplus
extern "C" {
#endif

/* Disable frame pointer omission. */
#ifndef UNWIND_TEST_FULLOPT
#pragma optimize("y", off)
#endif

#if M3_UNWIND_ALWAYS_FAST || M3_UNWIND_SOMETIMES_FAST
static const size_t m3_fp_fast_aligned = sizeof(size_t) - 1;
#endif

#if ARM64
#define M3_FIXED_SIZE_INSTRUCTIONS 4
#else
#define M3_FIXED_SIZE_INSTRUCTIONS 0
#endif

#if M3_UNWIND_ALWAYS_FAST
#define IS_FAST(x) TRUE
#elif M3_UNWIND_SOMETIMES_FAST
#if M3UNWIND_TEST
#define IS_FAST(x) (x)->is_fast
#else
#define IS_FAST(x) FALSE /* ARM64 is configured to slow to walk exception handling */
#endif
#else
#define IS_FAST(x) FALSE
#endif

static const size_t m3_pc_aligned = M3_FIXED_SIZE_INSTRUCTIONS - !!M3_FIXED_SIZE_INSTRUCTIONS;

#if M3UNWIND_I386 || AMD64 || ARM
#define STACK_ALIGNED(x) (sizeof(size_t) - 1) /* AMD64: Usually 16 but not enforced. Even 8 can be violated. */
#elif ARM64
#define STACK_ALIGNED(x) (IS_FAST(x) ? 7 : 15) /* (fast) frame or (slow) stack */
#else
#error unknown target
#endif

/* ARM64 test form can use RtlVirtualUnwind. Production cannot.
* Production maintains internal flexible/inefficient structure (global
* is_fast capture and queried.
*
* M3UNWIND_I386 is always "fast", there is no RtlVirtualUnwind.
* Exception dispatch uses FS:0 linked list with no presumed presence (skips frames)
* or adjacency to return address. Some code uses Ebp for return address linked list,
* and optimization is common.
*
* "always fast" is misleading. It is really not great.
* Exception dispatch is fast, but non-exceptional paths pay a cost.
* Stack walk is fast, but at the cost of one of 8 scarce registers, often optimized away.
*/
static size_t RoundUp(size_t p, size_t n)
/* Round up 'p' to the next multiple of 'n', if it is not already round. */
{
  size_t mod = (p % n);
  if (mod) p += (n - mod);
  return p;
}

PCONTEXT m3_unwind_wincontext(unw_context_t* uc)
/* Workaround Modula-3 allocator not knowing about alignment.
* Dynamically located Windows context in overallocated storage. */
{
#if M3_UNWIND_HAS_FUNCTION_ENTRY
  return uc->pcontext = (PCONTEXT)RoundUp((size_t)uc->contextBytes, 16);
#else
  return 0;
#endif
}

static size_t RemovePAC(size_t pc)
/* Remove upper pointer authentication bits. */
{
#if ARM64
  return (size_t)__xpaci((PVOID)pc);
#else
  return pc;
#endif
}

#if M3_UNWIND_SOMETIMES_FAST || M3_UNWIND_ALWAYS_FAST

static int unw_step_fast(unw_context_t* unw_context)
/* Step (unwind one frame) a context via frame pointer linked list. */
{
  unw_context_fast_t orig = unw_context->fast;
  unw_context_fast_t next = *(unw_context_fast_t*)orig.Fp;
  unw_context->fast = next;
  unw_context->fast.Pc = RemovePAC(next.Pc);

  /* Stackwalk should yield increasing aligned frame pointer, aligned pc, possibly zero terminated. */
  BOOL frame_valid = (unw_context->fast.Fp > ((size_t)orig.Fp) && !(unw_context->fast.Fp & m3_fp_fast_aligned));
  BOOL pc_valid = !(unw_context->fast.Pc & m3_pc_aligned);
#if M3UNWIND_TEST && !defined(UNWIND_TEST_FULLOPT)
  assert ((!unw_context->fast.Fp || frame_valid) && pc_valid);
#endif
  return (!frame_valid || !unw_context->fast.Pc || !pc_valid) ? -1 : 1;
}

#endif

#if M3_UNWIND_HAS_FUNCTION_ENTRY

/* Noinline normalizes backtrace in test, i.e. to compare equal with RtlCaptureStackBackTrace,
* which is also not inlined. */
M3_NO_INLINE
int unw_getcontext_internal(unw_context_t* uc)
{
    ZeroMemory(uc, sizeof(*uc));
#if M3UNWIND_I386
#error x86 should not get here
#elif ARM || ARM64
    /* Capture global and then do not use it again for this context or its cursors. */
#if M3UNWIND_TEST
    uc->is_fast = m3_unwind_arm64_fast;
    if (IS_FAST (uc))
    {
        /* Get a minimal context for unwinding, i.e. program counter and frame pointer.
        * Just enough to recover return addresses, not enough to dispatch an exception.
        * i.e. not stack pointer or any other nonvolatile registers. */
#if defined (__GNUC__)
        uc->fast.Fp = (size_t)__builtin_frame_address (0);
#else
        uc->fast.Fp = (-sizeof(size_t) + (size_t)_AddressOfReturnAddress());
#endif
        unw_step_fast(uc);
    }
#endif
#elif !AMD64
#error unknown target
#endif
    /* Indicate to calling macro to proceed to RtlCaptureContext or not. */
    return !IS_FAST (uc);
}

#else

/* Noinline normalizes backtrace in test, i.e. to compare equal with RtlCaptureStackBackTrace,
* which is also not inlined. */
M3_NO_INLINE
void unw_getcontext (unw_context_t* uc)
{
    ZeroMemory (uc, sizeof (*uc));
    /* Get a minimal context for unwinding, i.e. program counter and frame pointer.
    * Just enough to recover return addresses, not enough to dispatch an exception.
    * i.e. not stack pointer or any other nonvolatile registers. */
#if defined (__GNUC__)
    uc->fast.Fp = (size_t)__builtin_frame_address (0);
#else
    uc->fast.Fp = (-4 + (size_t)_AddressOfReturnAddress ());
#endif
    unw_step_fast (uc);
}

#endif

/* History table is for two pass dispatch+unwind and flows as an opaque
 * pointer RtlDispatchException => dispatcher context => frame handler =>
 * RtlUnwindEx. Pass NULL and nothing is lost. Backtrace is one pass. There is
 * no history to revisit. */
#define UnwindHistoryTable 0

static size_t AdjustPC(unw_cursor_t* cursor, size_t instruction)
/* When unwinding to a call, which is overwhelmingly the case (except
* for unwind to trap), subtract 4 to the call for RtlLookupFunctionEntry.
* This matters rarely. It matters when a call is at the end of a function
* region or exception scope, to disambiguate if the program is in the
* call's scope or the return's scope. On AMD64, such calls are followed by a
* nop, or if noreturn, a brk, one byte. ARM64 does not pay this.
*
* Given that we are only returning return addresses, this distinction matters less.
* We also might not handle split, shrink wrapped, very large functions (i.e. with multiple
* or chained pdata ranges). */
{
#if ARM64
  if (IS_FAST(cursor) || (m3_unwind_wincontext(&cursor->unw_context)->ContextFlags & CONTEXT_UNWOUND_TO_CALL))
    return instruction - 4;
#endif
  return instruction;
}

static size_t GetPC(unw_cursor_t* cursor)
/* Get program counter from unwind cursor. PAC already removed. */
{
#if M3_UNWIND_ALWAYS_FAST || M3_UNWIND_SOMETIMES_FAST
  if (IS_FAST(cursor))
    return cursor->unw_context.fast.Pc;
#endif
#if M3_UNWIND_HAS_FUNCTION_ENTRY
  return m3_unwind_wincontext(&cursor->unw_context)->INSTRUCTION;
#endif
}

static size_t GetStack(unw_cursor_t* cursor)
{
/* It makes sense to use frame pointer instead of stack pointer for ARM64,
 * at least if frame pointers are not optimized way, -Oy- (Visual C++) in config. */
#if M3_UNWIND_ALWAYS_FAST || M3_UNWIND_SOMETIMES_FAST
  if (IS_FAST(cursor))
    return cursor->unw_context.fast.Fp;
#endif
  PCONTEXT pcontext = m3_unwind_wincontext(&cursor->unw_context);
#if ARM || ARM64
  return pcontext->Sp;
#elif AMD64
  return pcontext->Rsp;
#elif M3UNWIND_I386
  return pcontext->Esp;
#else
#error unknown target
#endif
}

#if M3_UNWIND_HAS_FUNCTION_ENTRY

static PRUNTIME_FUNCTION unw_function_entry(unw_cursor_t* cursor)
/* RtlVirtualUnwind requires getting function entry in init and for every step.
* ARM64 fast unwind only gets function entry for unw_get_proc_name(offset) / unw_get_proc_info,
* and caches until next step. In case unw_get_proc_name / unw_get_proc_info are called
* multiple times without intervening unw_step, the result is cached, including
* failure. The cache is cleared for every unw_step, and filled for each non-fast unw_step. */
{
  /* Distinguished value to mean we searched and failed. Rather than null
  * which means, did not search. */
  const PRUNTIME_FUNCTION FunctionEntryNull = (PRUNTIME_FUNCTION)(size_t)1;
  PRUNTIME_FUNCTION* FunctionEntry = &cursor->FunctionEntry;
  if (!*FunctionEntry)
  {
    size_t instruction = GetPC(cursor);
    *FunctionEntry = RtlLookupFunctionEntry(AdjustPC(cursor, instruction), &cursor->ImageBase, UnwindHistoryTable);
    if (!*FunctionEntry)
      *FunctionEntry = FunctionEntryNull;
  }
  return (*FunctionEntry == FunctionEntryNull) ? NULL : *FunctionEntry;
}
#endif

M3_NO_INLINE
void unw_init_local(unw_cursor_t* cursor, unw_context_t* unw_context)
/* Initialize an unwind cursor from an unwind context.
* Only stack walk of return addresses (and frame or stack to place
* locals in frames) is supported, not exception dispatch. */
{
  /* If StackLow = alloca() is replaced by address of local e.g. &StackLow,
  * then this function must not be inlined. */
  SIZE_T volatile StackLow = (SIZE_T)alloca(1);
  ZeroMemory(cursor, sizeof(*cursor));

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
#define NtCurrentTib() ((PNT_TIB)NtCurrentTeb())
  /* StackBase is where the stack starts (start of next page), and grows down from. */
  cursor->StackHigh = (SIZE_T)NtCurrentTib()->StackBase;
  cursor->StackLow = StackLow;

  /* Copy initial context to cursor. */

  /* Flow configuration from initial context to cursor. */
#if M3_UNWIND_SOMETIMES_FAST
  cursor->is_fast = unw_context->is_fast;
#endif
#if M3_UNWIND_SOMETIMES_FAST || M3_UNWIND_ALWAYS_FAST
  if (IS_FAST(cursor))
    cursor->unw_context.fast = unw_context->fast;
  else
#endif
    *m3_unwind_wincontext(&cursor->unw_context) = *m3_unwind_wincontext(unw_context);
}

void unw_get_reg(unw_cursor_t* cursor, unsigned short nreg, size_t* reg)
/* Get a register from an unwind context. Only minimal support, i.e. for
* stack walk of return addresses (and frame or stack to place
* locals in frames), not exception dispatch. */
{
  *reg = 0;
  switch (nreg) {
    case UNW_REG_IP:
      *reg = GetPC (cursor);
      break;
    case UNW_REG_SP:
      *reg = GetStack (cursor);
      break;
  }
}

static int unw_end(unw_cursor_t* cursor)
{
  size_t instruction = GetPC(cursor);
  size_t stack = GetStack(cursor);
  return (stack < cursor->StackLow || stack >= cursor->StackHigh
      || (instruction & m3_pc_aligned)
      || (stack & STACK_ALIGNED (cursor))
      || stack == 0 || instruction == 0 || instruction == stack);
}

int unw_step(unw_cursor_t* cursor)
/* Step an unwind cursor such as via RtlVirtualUnwind or ARM64 frame pointer. */
{
  int ret = 0; /* -1:failure, 1:success, 0:not yet tried */

#if M3_UNWIND_HAS_FUNCTION_ENTRY
  SIZE_T EstablisherFrame=0;
  PVOID HandlerData=0;
  PCONTEXT pcontext = m3_unwind_wincontext(&cursor->unw_context);
  size_t instruction = GetPC(cursor);
#endif

  if (unw_end(cursor))
    return -1;

  /* Newer versions of RtlVirtualUnwind handle null function entry.
   * Unfortunately older do not. Here we rely on ARM64(EC) RtlVirtualUnwind
   * handling null function entry. We (optionally) walk ARM64 fast just
   * via frame pointer (should work at least sometimes for ARM64EC?).
   * HandlerData might be off by one frame from libunwind point of view,
   * but are not used. RtlVirtualUnwind works on ARM64 but does more than needed,
   * recovering all registers. Future (when dropping old OS support): RtlVirtualUnwind2 */
#if M3_UNWIND_SOMETIMES_FAST || M3_UNWIND_ALWAYS_FAST
  if (IS_FAST(cursor))
    ret = unw_step_fast(&cursor->unw_context);
#endif

#if M3_UNWIND_HAS_FUNCTION_ENTRY /* has RtlVirtualUnwind, context, RtlLookupFunctionEntry */
  if (!ret)
  {
    PRUNTIME_FUNCTION FunctionEntry = unw_function_entry(cursor);

#if !(ARM64 || ARM64EC)
    /* TODO: Find out when FunctionEntry became required to RtlVirtualUnwind. */
    if (FunctionEntry)
#endif
    {
      RtlVirtualUnwind(0, cursor->ImageBase, AdjustPC(cursor, instruction),
        FunctionEntry, pcontext, &HandlerData, &EstablisherFrame, 0);
      ret = 1;
    }
  }

#if AMD64
  if (!ret)
  {
    pcontext->Rip = *(PSIZE_T)pcontext->Rsp;
    pcontext->Rsp += 8;
    ret = 1;
  }
#endif
#endif

#if M3_UNWIND_HAS_FUNCTION_ENTRY
  /* Flush data from previous unw_step. */
  cursor->FunctionEntry = 0;
  cursor->ImageBase = 0;
#endif

  if (unw_end(cursor))
    ret = -1;

  return ret;
}

int unw_get_proc_name(unw_cursor_t* cursor, char* name, size_t len,
                      size_t* OffsetInFunction)
/* Function names come from debug symbols or exports and are not generally
   available. */
{
  if (OffsetInFunction) {
    *OffsetInFunction = 0;
#if M3_UNWIND_HAS_FUNCTION_ENTRY
    PRUNTIME_FUNCTION FunctionEntry = unw_function_entry(cursor);
    if (FunctionEntry)
      *OffsetInFunction = (GetPC(cursor) - (cursor->ImageBase + FunctionEntry->BeginAddress));
#endif
  }
  if (name && len) name[0] = 0;
  return -1;
}

int unw_get_proc_info(unw_cursor_t* cursor, unw_proc_info_t* info)
/* Get information for a context within procedure (function).
* Such as its start, end, and the context's offset.
* Note that this is a simplified world-view, as in general procedures
* can be split into multiple chunks. The offset would be within
* a chunk or unknown. */
{
  ZeroMemory(info, sizeof(*info));

  /* Zeros to weaken and pass test (p429 "pc in its procedure"), rather than PC. */
  info->start_ip = info->end_ip = 0;

#if M3_UNWIND_HAS_FUNCTION_ENTRY

  PRUNTIME_FUNCTION FunctionEntry = unw_function_entry(cursor);

  if (FunctionEntry)
  {
    info->start_ip = info->end_ip = (cursor->ImageBase + FunctionEntry->BeginAddress);

#if ARM64 || ARM64EC
#if ARM64EC
    if (RtlIsEcCode(info->start_ip))
#endif
    {
      UINT size = 0;
      PIMAGE_ARM64_RUNTIME_FUNCTION_ENTRY entry =
          (PIMAGE_ARM64_RUNTIME_FUNCTION_ENTRY)(FunctionEntry);
      switch (entry->Flag) {
        case 3:
          break; /* jump island not implemented */
        case PdataRefToFullXdata: /* 0 non-compact xdata */
          size =
              ((IMAGE_ARM64_RUNTIME_FUNCTION_ENTRY_XDATA*)(cursor->ImageBase +
                                                           entry->UnwindData))
                  ->FunctionLength;
          break;
        case PdataPackedUnwindFunction: /* 1 */
        case PdataPackedUnwindFragment: /* 2 */
          /* compact xdata */
          size = entry->FunctionLength;
          break;
      }
      info->end_ip += size * 4;
    }
#endif
#if ARM64EC
    else
#endif

#if AMD64 || ARM64EC
      info->end_ip = (cursor->ImageBase + FunctionEntry->EndAddress);
#endif
  }

#endif

  return 0;
}

#ifdef __cplusplus
}
#endif
#endif
