UNSAFE INTERFACE RTUnwind;

(* Wrap libgcc, with intent to replace RTStack.
* Will also be provided over libunwind on Darwin, and NT.
*)
TYPE ReasonCode              = INTEGER; (* _Unwind_Reason_Code *)
CONST NoReason               = 0; (* _URC_NO_REASON *)
CONST ForeignExceptionCaught = 1; (* _URC_FOREIGN_EXCEPTION_CAUGHT *)
CONST FatalPhase2            = 2; (* _URC_FATAL_PHASE2_ERROR *)
CONST FatalPhase1            = 3; (* _URC_FATAL_PHASE1_ERROR *)
CONST NormalStop             = 4; (* _URC_NORMAL_STOP *)
CONST EndOfStack             = 5; (* _URC_END_OF_STACK *)
CONST HandlerFound           = 6; (* _URC_HANDLER_FOUND *)
CONST InstallContext         = 7; (* _URC_INSTALL_CONTEXT *)
CONST ContinueUnwind         = 8; (* _URC_CONTINUE_UNWIND *)
CONST Failure                = 9; (* _URC_FAILURE (ARM EHABI) *)

TYPE Context = ADDRESS;
TYPE TraceFunction = PROCEDURE(registerContext:Context):ReasonCode;

(* Canonical Frame Address, like stack pointer or frame pointer. *)
<*EXTERNAL RTUnwind_CFA*> PROCEDURE CFA(context:Context):ADDRESS;
<*EXTERNAL RTUnwind_RegionStart*> PROCEDURE RegionStart(context:Context):ADDRESS;
<*EXTERNAL RTUnwind_RegionEnd*> PROCEDURE RegionEnd(context:Context):ADDRESS;

(* IP is often a return address, and it is common to subtract one to find the caller.
* This handles situations like:
* try { Thrower1(); } catch(...) {printf("1\n"); }
* try { ... } catch(...) {printf("2\n"); }
*
* Each try is a range, matched to each catch range.
* Thrower1 returns to inside the second try block.
* Thrower1 throwing should run the first catch block.
* Throw from the second try should run the second catch block.
* Without some compsentation, Thrower1 throwing and the first instruction
* in the second try block "throwing" in some sense, would be ambiguous.
* Two ways to handle this:
*  NT/AMD64: nop is added after Thrower1, within first try range.
*    This clearly works, at the cost of a byte for the nop instruction.
*  NT/ARM64: Sets a flag in the context, indicating to subtract an instruction.
*    This avoids the cost, 4 bytes for a nop instruction.
*  Unix: IPInfo presumably, and usually subtract 1.
*
* The scenario for not subtracting one, is when the IP is not a return address,
* such as for "asynchronous exceptions", "hardware exceptions", "signals",
* access violations, SIGSEGV, floating point traps, integer overflow, etc.
* for systems that allow them to interoperate with exception handling, such as Visual C++ -EHa.
* In most systems, these scenarios are all fatal and have negligible programming model support.
*)
<*EXTERNAL RTUnwind_IP*> PROCEDURE IP(context:Context):ADDRESS;
<*EXTERNAL RTUnwind_IPInfo*> PROCEDURE IPInfo(context:Context; VAR ip_before_insn: BOOLEAN):ADDRESS;
PROCEDURE IPForFunctionLookup(context:Context):ADDRESS;

(* CFA/stack comparison names/values are based on a grow-down stack, and reverse internally for grow-up.
* That is, users write code assuming a typical grow-down stack, and it will "just work" for grow-up also.
* We only know of one system, HPPA, with grow-up stack, and the code is generic and detects
* stack growth by comparing two alloca.
*)
PROCEDURE CFA_Less(left, right:ADDRESS):BOOLEAN;
PROCEDURE CFA_LessOrEqual(left, right:ADDRESS):BOOLEAN;
PROCEDURE CFA_Greater(left, right:ADDRESS):BOOLEAN;
PROCEDURE CFA_GreaterOrEqual(left, right:ADDRESS):BOOLEAN;

(* Tristate compare like qsort/bsearch.
* Less(x,y)        <=> Compare(x,y) < 0
* LessOrEqual(x,y) <=> Compare(x,y) <= 0
* etc.
*)
PROCEDURE CFA_Compare(left, right:ADDRESS):INTEGER;

<*EXTERNAL RTUnwind_Backtrace*>
PROCEDURE Backtrace(READONLY traceFunction:TraceFunction);

(* A non-functioning implementation may be linked, detected as NOT Present().
 * _Unwind_Backtrace is at least as prevalent as gcc, and easily implemented on Windows
 * so maybe this is unnecessarily pessimistic. Of course ideally we could easily revisit
 * a vast Unix pantheon (AIX, Irix, HPUX, Solaris) and the vendor compilers and runtimes.
 *
 * libunwind also implements _Unwind_Backtrace trivially upon itself.
 *)
<*EXTERNAL RTUnwind_Present*> PROCEDURE Present():BOOLEAN;

(* internals *)
PROCEDURE InternalCallback(context:Context; READONLY traceFunction:TraceFunction):ReasonCode;

<*EXTERNAL RTUnwind_StackGrowsDown*>
PROCEDURE StackGrowsDown():BOOLEAN;

END RTUnwind.
