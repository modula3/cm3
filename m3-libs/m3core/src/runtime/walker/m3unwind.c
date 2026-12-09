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
#ifdef _WIN64
#include "m3core.h"
#include "m3unwind.h"
#include <assert.h>
#include <stdio.h>
#include <string.h>
#ifdef __cplusplus
extern "C" {
#endif
/* Distinguished value to mean we searched and failed. Rather than null
* which means, did not search. */
static const RUNTIME_FUNCTION FunctionEntryNull={0};

/* Allow referencing Lr and Fp on ARM64EC.
* Regular CONTEXT presents an AMD64 emulation, Rip, Rsp, Rbp, etc.
* Either can be cast to the other. They are the same size.
* ARM64EC is meant for projects that have some source code, and are missing
* some source code, therefore often not interesting, and not actually supported by Modula-3,
* though support would be easy.
*/
#if ARM64
typedef PCONTEXT PNATIVE_CONTEXT;
#elif ARM64EC
typedef PARM64EC_NT_CONTEXT PNATIVE_CONTEXT;
#endif

#if ARM64
static const size_t m3_pc_aligned = 3;
#elif AMD64 /* No alignment requires on AMD64. */
static const size_t m3_pc_aligned = 0;
#else
#error unknown target
#endif

/* ARM64 test form can use RtlVirtualUnwind. Production cannot.
* Production maintains internal flexible/inefficient structure (global
* is_fast capture and queried. */
#if !M3UNWIND_TEST && ARM64
/* Config is one atomic global. All implications from it are computed
* and optionally cached in context/cursor instances, not globals.
*/
static int const m3_unwind_arm64_fast = 1;
#endif

static size_t RoundUp(size_t p, size_t n)
/* Round up 'p' to the next multiple of 'n', if it is not already round. */
{
  size_t mod = (p % n);
  if (mod) p += (n - mod);
  return p;
}

PCONTEXT m3_unwind_wincontext(unw_context_t* uc)
/* Workaround Modula-3 allocator not knowing about alignment.
* Dynamically located Windows context in overallocated storage.
*/
{
  return uc->pcontext = (PCONTEXT)RoundUp((size_t)uc->contextBytes, 16);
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

#if ARM64

static int unw_step_arm64_context(unw_context_t* unw_context)
/* Step an ARM64 context via frame pointer linked list. */
{
#if M3UNWIND_TEST
  assert(unw_context->is_fast);
#endif
  int ret = 1;
  unw_context_fast_t orig = unw_context->fast;
  unw_context_fast_t next = *(unw_context_fast_t*)orig.Fp;
  unw_context->fast = next;
  unw_context->fast.Pc = RemovePAC(next.Pc);

#if M3UNWIND_TEST
  /* Stackwalk should yield increasing frame pointer, possibly terminating with zero. */
  assert (!unw_context->fast.Fp || unw_context->fast.Fp > (size_t)orig.Fp);
#endif
  if (!unw_context->fast.Fp || (unw_context->fast.Fp & 7))
    ret = -1;
  return ret;
}

#endif


/* Noinline normalizes backtrace in test, i.e. to compare equal with RtlCaptureStackBackTrace,
* which is also not inlined. */
__declspec(noinline)
int unw_getcontext_internal(unw_context_t* uc)
{
  ZeroMemory(uc, sizeof(*uc));
#if ARM64
    /* Capture global and then do not use it again for this context or its cursors. */
    uc->is_fast = m3_unwind_arm64_fast;
    uc->stack_aligned = (uc->is_fast ? 7 : 15); /* (fast) frame or (slow) stack */
    if (uc->is_fast)
    {
        /* Get a minimal ARM64 context for unwinding, i.e. program counter and frame pointer.
        * Just enough to recover return addresses, not enough to dispatch an exception.
        * i.e. not stack pointer or any other nonvolatile registers.
        */
        uc->fast.Fp = (-8 + (size_t)_AddressOfReturnAddress());
        unw_step_arm64_context(uc);
    }
#elif AMD64
    uc->is_fast = 0;
    uc->stack_aligned = 0;
#else
#error unknown target
#endif
    /* Indicate to calling macro to proceed to RtlCaptureContext or not. */
    return !uc->is_fast;
}

/* History table is for two pass dispatch+unwind and flows as an opaque
 * pointer RtlDispatchException => dispatcher context => frame handler =>
 * RtlUnwindEx. Pass NULL and nothing is lost. Backtrace is one pass. There is
 * no history to revisit.
 */
const PUNWIND_HISTORY_TABLE UnwindHistoryTable = NULL;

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
* or chainged pdata ranges).
*/
{
#if ARM64
  if (cursor->is_fast || (m3_unwind_wincontext(&cursor->unw_context)->ContextFlags & CONTEXT_UNWOUND_TO_CALL))
    return instruction - 4;
#endif
  return instruction;
}

#define UNW_PREAMBLE PCONTEXT pcontext = m3_unwind_wincontext(&cursor->unw_context)

static size_t GetPC(unw_cursor_t* cursor)
/* Get program counter from unwind cursor. PAC already removed. */
{
#if ARM64
  if (cursor->is_fast)
    return cursor->unw_context.fast.Pc;
#endif
  UNW_PREAMBLE;
  return pcontext->INSTRUCTION;
}

static size_t GetStack(unw_cursor_t* cursor)
{
/* It makes sense to use frame pointer instead of stack pointer for ARM64,
 * at least if frame pointers are not optimized way, -Oy- (Visual C++) in config. */
#if ARM64
  if (cursor->is_fast)
    return cursor->unw_context.fast.Fp;
  UNW_PREAMBLE; return pcontext->Sp;
#else
  UNW_PREAMBLE; return pcontext->Rsp;
#endif
}

static PRUNTIME_FUNCTION unw_function_entry(unw_cursor_t* cursor)
/* RtlVirtualUnwind requires getting function entry in init and for every step.
* ARM64 fast unwind only gets function entry for unw_get_proc_name(offset) / unw_get_proc_info,
* and caches until next step. In case unw_get_proc_name / unw_get_proc_info are called
* multiple times without intervening unw_step, the result is cached, including
* failure. The cache is cleared for every unw_step, and filled for each non-fast unw_step.
*/
{
  PRUNTIME_FUNCTION* FunctionEntry = &cursor->FunctionEntry;
  if (!*FunctionEntry)
  {
    size_t instruction = GetPC(cursor);
    *FunctionEntry = RtlLookupFunctionEntry(AdjustPC(cursor, instruction), &cursor->ImageBase, UnwindHistoryTable);
    cursor->OffsetInFunction = 0;
    if (*FunctionEntry)
      cursor->OffsetInFunction = (instruction - (cursor->ImageBase + (*FunctionEntry)->BeginAddress));
    else if (cursor->is_fast)
      *FunctionEntry = (RUNTIME_FUNCTION*)&FunctionEntryNull;
  }
  return (*FunctionEntry == &FunctionEntryNull) ? NULL : *FunctionEntry;
}

void unw_init_local(unw_cursor_t* cursor, unw_context_t* unw_context)
/* Initialize an unwind cursor from an unwind context.
* Only stack walk of return addresses (and frame or stack to place
* locals in frames) is supported, not exception dispatch.
*/
{
  ZeroMemory(cursor, sizeof(*cursor));

  /* Get stack bounds to guide unwind bounds. */
  GetCurrentThreadStackLimits(&cursor->StackLow, &cursor->StackHigh);

  /* Flow configuration from initial context to cursor and its context (cursor->context->stack_aligned not used) */
  cursor->is_fast = unw_context->is_fast;
  cursor->stack_aligned = unw_context->stack_aligned;
  cursor->unw_context.is_fast = cursor->is_fast;
  cursor->unw_context.stack_aligned = cursor->stack_aligned;

  /* Copy initial context to cursor. */
  if (cursor->is_fast)
    cursor->unw_context.fast = unw_context->fast;
  else
  {
    *m3_unwind_wincontext(&cursor->unw_context) = *m3_unwind_wincontext(unw_context);
    unw_function_entry (cursor);
  }
}

void unw_get_reg(unw_cursor_t* cursor, unsigned short nreg, size_t* reg)
/* Get a register from an unwind context. Only minimal support, i.e. for
* stack walk of return addresses (and frame or stack to place
* locals in frames), not exception dispatch.
*/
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
      || (stack & cursor->stack_aligned)
      || stack == 0 || instruction == 0 || instruction == stack);
}

int unw_step(unw_cursor_t* cursor)
/* Step an unwind cursor such as via RtlVirtualUnwind or ARM64 frame pointer. */
{
  int ret = 1;
  size_t EstablisherFrame=0;
  PVOID HandlerData=0;
  UNW_PREAMBLE;
  size_t instruction = GetPC(cursor);
  size_t stack = GetStack(cursor);
#if ARM64
  const BOOL isNativeCode = TRUE;
#elif ARM64EC
  BOOL isNativeCode = RtlIsEcCode(instruction);
#endif

  if (unw_end(cursor))
    return -1;

  /* Newer versions of RtlVirtualUnwind handle null function entry.
   * Unfortunately older do not. Here we rely on ARM64(EC) RtlVirtualUnwind
   * handling null function entry. We (optionally) walk ARM64 fast just
   * via frame pointer (should work at least sometimes for ARM64EC?).
   * HandlerData might be off by one frame from libunwind point of view,
   * but are not used. RtlVirtualUnwind works on ARM64 but does more than needed,
   * recovering all registers. Future (when dropping old OS support): RtlVirtualUnwind2
   */
#if ARM64
  if (cursor->is_fast)
    ret = unw_step_arm64_context(&cursor->unw_context);
  else
#endif
  {
#if AMD64 && !ARM64EC
  if (cursor->FunctionEntry)
#endif
  {
    RtlVirtualUnwind(0, cursor->ImageBase, AdjustPC(cursor, instruction),
        cursor->FunctionEntry, pcontext, &HandlerData, &EstablisherFrame, 0);
  }
#if AMD64 && !ARM64EC
  else {
    pcontext->Rip = *(PSIZE_T)pcontext->Rsp;
    pcontext->Rsp += 8;
  }
#endif
  }

  cursor->FunctionEntry = 0;
  cursor->OffsetInFunction = 0;
  cursor->ImageBase = 0;

  if (unw_end(cursor))
    ret = -1;
  else if (!cursor->is_fast)
    unw_function_entry (cursor);

  return ret;
}

int unw_get_proc_name(unw_cursor_t* cursor, char* name, size_t len,
                      size_t* OffsetInFunction)
/* Function names come from debug symbols or exports and are not generally
   available. */
{
  if (OffsetInFunction) {
    unw_function_entry (cursor);
    *OffsetInFunction = cursor->OffsetInFunction;
  }
  if (name && len) name[0] = 0;
  return -1;
}

int unw_get_proc_info(unw_cursor_t* cursor, unw_proc_info_t* info)
/* Get information for a context withint procedure (function).
* Such as its start, end, and the context's offset.
* Note that this is a simplified world-view, as in general procedures
* can be split into multiple chunks. The offset would be within
* a chunk or unknown.
*/
{
  ZeroMemory(info, sizeof(*info));

  PRUNTIME_FUNCTION FunctionEntry = unw_function_entry(cursor);

  info->start_ip = info->end_ip = GetPC(cursor);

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
        case 0:  /* non-compact xdata */
          size =
              ((IMAGE_ARM64_RUNTIME_FUNCTION_ENTRY_XDATA*)(cursor->ImageBase +
                                                           entry->UnwindData))
                  ->FunctionLength;
          break;
        default: /* compact xdata */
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
      info->end_ip = (cursor->ImageBase + cursor->FunctionEntry->EndAddress);
#endif

    info->handler = 0;
    info->lsda = 0;
  }

  return 0;
}
#ifdef __cplusplus
}
#endif
#endif
