(* Copyright (C) 1994, Digital Equipment Corporation               *)
(* All rights reserved.                                            *)
(* See the file COPYRIGHT for a full description.                  *)
(*                                                                 *)
(* Last modified on Mon Nov 21 16:42:26 PST 1994 by kalsow         *)
(*      modified on Tue Oct  4 10:34:00 PDT 1994 by isard          *)

(* This interface is less important than it may seem, and should eventually be deleted.
 *
 * There is code referencing Esp, Eip, Ebp, of PCONTEXT.
 * That code only runs on x86.
 * It edits context so an exception returns to stack dumping code.
 * Other platforms dump the stack without a context edit.
 * You can walk stack from the exception filter. There is no need to edit context.
 * At least on AMD64/ARM64. They have unwind codes that can traverse the trap frame, context, etc.
 * x86 relies solely on Ebp, which compiler can optimize away.
 *
 * We should use RtlCaptureStackBackTrace anyway, and do without printing stack pointers.
 *
 * Garbage collector scanning CONTEXT for roots in registers is in C/C++ ThreadWin32__ProcessStopped.
 *)
INTERFACE ThreadContext;

FROM Cstdint IMPORT uint32_t;

TYPE NEON128 = RECORD (* Like x86 SSE2 / M128 / XMM *)
    Low: INTEGER;
    High: INTEGER;
  END;

CONST ARM64_MAX_BREAKPOINTS = 8;
CONST ARM64_MAX_WATCHPOINTS = 2;

(* TODO: This should be 16 byte aligned. *)
TYPE CONTEXT = RECORD
    (* +0x000 *) ContextFlags: uint32_t;
    (* Integer registers *)
    (* +0x004 *) Cpsr: uint32_t; (* NZVF + DAIF + CurrentEL + SPSel *)
    (* +0x008 *) X: ARRAY[0..28] OF INTEGER; (* unions; X0..X28 *)
                 Ebp(*Fp*): INTEGER; (* frame pointer X29 *)
                 Lr: INTEGER; (* link register, return address X30 *)
    (* Names Esp, Ebp, Eip so RTSignal compiles though it dynamically does not use this.
     * AMD64/ARM64 CONTEXT is only for pointers in dynamically unused code paths.
     *)
    (* +0x100 *) Esp(*Sp*): INTEGER; (* stack pointer *)
    (* +0x108 *) Eip(*Pc*): INTEGER; (* program counter *)

    (* Floating Point/NEON Registers *)
    (* +0x110 *) V: ARRAY[0..31] OF NEON128; (* often contain 32bit float or 64bit double, like x86 SSE2 XMM *)
    (* +0x310 *) Fpcr: uint32_t; (* floating point control *)
    (* +0x314 *) Fpsr: uint32_t; (* floating point status *)

    (* Debug registers *)
    (* +0x318 *) Bcr: ARRAY[0..ARM64_MAX_BREAKPOINTS-1] OF uint32_t;
    (* +0x338 *) Bvr: ARRAY[0..ARM64_MAX_BREAKPOINTS-1] OF INTEGER;
    (* +0x378 *) Wcr: ARRAY[0..ARM64_MAX_WATCHPOINTS-1] OF uint32_t;
    (* +0x380 *) Wvr: ARRAY[0..ARM64_MAX_WATCHPOINTS-1] OF INTEGER;
    (* +0x390 *)
  END;

TYPE PCONTEXT = UNTRACED REF CONTEXT;

END ThreadContext.
