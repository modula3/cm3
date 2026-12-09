/* MSIR ABI link-guard marker.

   MSIR fixes one calling convention for every back end: a large result
   (a record, an array, a wide set) through a hidden pointer passed first,
   a large VALUE formal by address and copied by the callee; C functions
   (EXTERNAL) keep C's.  Every object that follows it references the
   versioned symbol `m3_abi_msir_v2`: MSIRToLLVM's (MSIRToLLVM.Module, for
   a real MSIRObj object build) and M3C's on the ex_stack targets (M3C.m3,
   Prefix_Print).  This file defines it exactly once, in every m3core.

   Consequences:
     - Objects of the two back ends link together, and against an m3core
       built by either.
     - An object of an older convention does not link: v1 MSIR objects
       returned large values as LLVM first-class aggregates, and the C
       objects of before referenced `m3_abi_cg_v1`, which no m3core
       defines now.  An incompatible future change bumps the version again.

   The symbol is data (a single byte); its value is never read.  On Mach-O the
   C name `m3_abi_msir_v2` and the LLVM IR name `@m3_abi_msir_v2` both mangle to
   `_m3_abi_msir_v2`; on ELF both stay `m3_abi_msir_v2`.  They match either way.

   Under MSVC it is an empty function instead: mklib exports only functions
   from a DLL, so a data marker would be missing from m3core.dll's import
   library and every DLL linked against it would fail with LNK2001.  M3C.m3
   references it there with `#pragma comment(linker, "/include:...")`, which
   needs only the name, not its type. */

#if defined(_MSC_VER)
void m3_abi_msir_v2(void) { }
#else
char m3_abi_msir_v2 = 0;
#endif
