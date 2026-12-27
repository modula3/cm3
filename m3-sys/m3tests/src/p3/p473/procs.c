/* Plain C functions passed through procedure-typed formals (p473).  On x86
   with gcc or clang, o18_odd_add1 is placed at an odd address, so that a
   closure test that took the low bit, or read the first word, of an x86
   procedure value would see one there.  Elsewhere it is an ordinary C
   function: the instruction set keeps code addresses even. */

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#if (defined(__x86_64__) || defined(__i386__)) \
    && (defined(__GNUC__) || defined(__clang__)) && !defined(_WIN32)
#ifdef __APPLE__
#define O18_SYM "_o18_odd_add1"
#else
#define O18_SYM "o18_odd_add1"
#endif
#ifdef __x86_64__
__asm__ (".text\n\t.p2align 4\n\tnop\n\t.globl " O18_SYM "\n" O18_SYM ":\n"
         "\tleaq 1(%rdi), %rax\n\tret\n");
#else
__asm__ (".text\n\t.p2align 4\n\tnop\n\t.globl " O18_SYM "\n" O18_SYM ":\n"
         "\tmovl 4(%esp), %eax\n\tincl %eax\n\tret\n");
#endif
intptr_t o18_odd_add1 (intptr_t x);
#else
intptr_t o18_odd_add1 (intptr_t x) { return x + 1; }
#endif

intptr_t o18_add2 (intptr_t x) { return x + 2; }

#ifdef __cplusplus
}
#endif
