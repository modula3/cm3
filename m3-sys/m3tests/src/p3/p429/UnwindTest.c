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
* and to fast frame pointer unwind on ARM64.
*/
#include "m3core.h"
#if !defined(_WIN64) || defined(__GNUC__) // TODO: *_MINGW.
#ifdef __cplusplus
extern "C" {
#endif
/* Stubs for non-NT platforms to link. */
void UnwindTest_set_mode(GCC_ATTRIBUTE_UNUSED INTEGER mode) { }
void UnwindTest_show_backtrace(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
void UnwindTest_unwind_null_function_entry(GCC_ATTRIBUTE_UNUSED BOOLEAN verbose) {}
#ifdef __cplusplus
}
#endif
#else
/* Rebuild m3core test variant. */
#define M3UNWIND_TEST 1
/* Config is one atomic global. All implications from it are computed
* and optionally cached in context/cursor instances, not globals.
*/
int volatile m3_unwind_arm64_fast = 1;
#include "m3unwind.c"
#include <assert.h>
#include <stdio.h>
#ifdef __cplusplus
extern "C" {
#endif

/* ARM64 test form can use RtlVirtualUnwind. Production cannot.
* Production maintains internal flexible/inefficient structure (global
* is_fast capture and queried. */
void UnwindTest_set_mode(INTEGER mode)
{
#if ARM64
   m3_unwind_arm64_fast = !!mode;
#endif
}

static int no_printf(const char* format, ...) {return 0;}

__declspec(noinline)
void UnwindTest_show_backtrace(BOOLEAN verbose)
{
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  size_t backtrace1[99] = {0};
  PVOID backtrace2[99] = {0};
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

  RtlCaptureStackBackTrace(0, 99, backtrace2, 0);
  print("backtrace2: %p %p %p %p\n", backtrace2[0], backtrace2[1],
         backtrace2[2], backtrace2[3]);

  unw_getcontext(&uc);
  unw_init_local(&cursor, &uc);
  do {
    unw_get_reg(&cursor, UNW_REG_IP, &ip);
    unw_get_reg(&cursor, UNW_REG_SP, &sp);
    print("ip:%llx sp:%llx", (unsigned long long)ip, (unsigned long long)sp);

    ret = unw_get_proc_name(&cursor, name, name_len, &ofp);
    unw_get_proc_info(&cursor, &info);
    if (name[0]) print(" name:%s", name);
    print(" [%p+%lX-%p)", (char*)info.start_ip, (unsigned long)ofp,
           (char*)info.end_ip);
    print("\n");
    backtrace1[i++] = ip;
  } while (unw_step(&cursor) > 0 && ip);

  /* The first entry varies, return address within this function. */
  assert(backtrace1[1] == (size_t)backtrace2[1]);
  assert(backtrace1[2] == (size_t)backtrace2[2]);
  assert(backtrace1[3] == (size_t)backtrace2[3]);
  assert(backtrace1[4] == (size_t)backtrace2[4]);
  assert(backtrace1[5] == (size_t)backtrace2[5]);
}

extern char __ImageBase; /* Linker provides this symbol. */

void UnwindTest_unwind_null_function_entry(BOOLEAN verbose)
/* Test if RtlVirtualUnwind handles null function entry.
 * Current versions do, but surely older do not.
 */
{
  char leaf=0;
  char result=0;
  int (*print)(const char*, ...) = (verbose ? printf : no_printf);
  PVOID handlerData = 0;
  ULONG_PTR frame = 0;
  PVOID stack = (PVOID)&result;
  CONTEXT context = {0};
  RtlCaptureContext(&context);

  /* Pretend that result has called leaf and unwind. */

#if ARM64
  context.Pc = (size_t)&leaf;
  context.Lr = (size_t)&result;
#elif ARM64EC
  ((PARM64EC_NT_CONTEXT)&context)->Pc = (size_t)&leaf;
  ((PARM64EC_NT_CONTEXT)&context)->Lr = (size_t)&result;
#elif AMD64
  context.Rsp = (size_t)&stack;
#endif
  assert(&result != (PVOID)context.INSTRUCTION);
  RtlVirtualUnwind(0, (size_t)&__ImageBase, context.INSTRUCTION, 0, &context,
                   &handlerData, &frame, 0);
  print("%s leaf:%p intended_result:%p result:%p\n", __func__, &leaf, &result,
         (PVOID)context.INSTRUCTION);
  assert(&result == (PVOID)context.INSTRUCTION);
}
#ifdef __cplusplus
}
#endif
#ifdef UNWINDTEST__MAIN
int main(void) {
  UnwindTest_show_backtrace(1);
  UnwindTest_unwind_null_function_entry(1);
}
#endif

#endif
