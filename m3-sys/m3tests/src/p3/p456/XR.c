/* C side of p456: hold a pointer only in a callee-saved register across a
   call.  The register is loaded and read in assembly, so that no compiler
   copies the pointer to the stack, whatever it optimizes. */

#ifdef __cplusplus
extern "C" {
#endif

void* XR_Hold(void** where, void (*p)(void));
void XR_Scrub(void);

void XR_Scrub(void)
{
  volatile char buf[32768];
  unsigned i;
  for (i = 0; i < sizeof(buf); ++i)
    buf[i] = 0;
}

#if (defined(__GNUC__) || defined(__clang__)) && !defined(_WIN32) \
    && (defined(__aarch64__) || defined(__x86_64__))

#ifdef __APPLE__
#define XR_HOLD "_XR_Hold"
#define XR_TYPE ""
#else
#define XR_HOLD "XR_Hold"
#define XR_TYPE ".type XR_Hold, %function\n"
#endif

#ifdef __aarch64__
/* x19 is callee-saved; its caller's value is saved at sp+16. */
__asm__ (
  ".text\n"
  ".p2align 2\n"
  ".globl " XR_HOLD "\n"
  XR_TYPE
  XR_HOLD ":\n"
  "  stp x29, x30, [sp, #-32]!\n"
  "  mov x29, sp\n"
  "  str x19, [sp, #16]\n"
  "  ldr x19, [x0]\n"
  "  blr x1\n"
  "  mov x0, x19\n"
  "  ldr x19, [sp, #16]\n"
  "  ldp x29, x30, [sp], #32\n"
  "  ret\n");
#else
/* rbx is callee-saved; the stack stays 16-aligned at the call. */
__asm__ (
  ".text\n"
  ".p2align 4\n"
  ".globl " XR_HOLD "\n"
  XR_TYPE
  XR_HOLD ":\n"
  "  pushq %rbp\n"
  "  movq %rsp, %rbp\n"
  "  pushq %rbx\n"
  "  subq $8, %rsp\n"
  "  movq (%rdi), %rbx\n"
  "  callq *%rsi\n"
  "  movq %rbx, %rax\n"
  "  addq $8, %rsp\n"
  "  popq %rbx\n"
  "  popq %rbp\n"
  "  retq\n");
#endif

#else

void* XR_Hold(void** where, void (*p)(void))
{
  p();
  return *where;
}

#endif

#ifdef __cplusplus
}
#endif
