UNSAFE INTERFACE RTUnwind;

(* Wrap libgcc, with eye replacing RTStack.
* Will also be provided over libunwind on Darwin, and NT.
*)
TYPE ReasonCode                   = INTEGER; (* _Unwind_Reason_Code *)
CONST ReasonCode_None                   = 0; (* _URC_NO_REASON *)
CONST ReasonCode_ForeignExceptionCaught = 1; (* _URC_FOREIGN_EXCEPTION_CAUGHT *)
CONST ReasonCode_FatalPhase2            = 2; (* _URC_FATAL_PHASE2_ERROR *)
CONST ReasonCode_FatalPhase1            = 3; (* _URC_FATAL_PHASE1_ERROR *)
CONST ReasonCode_NormalStop             = 4; (* _URC_NORMAL_STOP *)
CONST ReasonCode_EndOfStack             = 5; (* _URC_END_OF_STACK *)
CONST ReasonCode_HandlerFound           = 6; (* _URC_HANDLER_FOUND *)
CONST ReasonCode_InstallContext         = 7; (* _URC_INSTALL_CONTEXT *)
CONST ReasonCode_ContinueUnwind         = 8; (* _URC_CONTINUE_UNWIND *)
CONST ReasonCode_Failure                = 9; (* _URC_FAILURE (ARM EHABI) *)

TYPE Context = ADDRESS;
TYPE TraceFunction = PROCEDURE(registerContext: Context; userContext: ADDRESS): ReasonCode;

(* Canonical Frame Address, like stack pointer or frame pointer. *)
<*EXTERNAL RTUnwind_CFA*> PROCEDURE CFA(context: Context): ADDRESS;
<*EXTERNAL RTUnwind_IP*>  PROCEDURE IP(context: Context): ADDRESS;
<*EXTERNAL RTUnwind_RegionStart*> PROCEDURE RegionStart(context: Context): ADDRESS;
<*EXTERNAL RTUnwind_RegionEnd*> PROCEDURE RegionEnd(context: Context): ADDRESS;

(* CFA comparison names are based on a grow-down stack, but reverse themselves for grow-up (HPPA). *)

<*EXTERNAL RTUnwind_CFA_Less*>
PROCEDURE CFA_Less(left, right: INTEGER): BOOLEAN;

<*EXTERNAL RTUnwind_CFA_LessOrEqual*>
PROCEDURE CFA_LessOrEqual(left, right: INTEGER): BOOLEAN;

<*EXTERNAL RTUnwind_CFA_Greater*>
PROCEDURE CFA_Greater(left, right: INTEGER): BOOLEAN;

<*EXTERNAL RTUnwind_CFA_GreaterOrEqual*>
PROCEDURE CFA_GreaterOrEqual(left, right: INTEGER): BOOLEAN;

<*EXTERNAL RTUnwind_Backtrace*>
PROCEDURE Backtrace(traceFunction: TraceFunction; userContext: ADDRESS): ReasonCode;

(* This is an extension to the interface to allow a non-functioning version to be linked and detected.
 * _Unwind_Backtrace is at least as prevalent as gcc, and easily implemented on Windows
 * so maybe this is unnecessarily pessimistic. Of course ideally we could easily revisit
 * a vast Unix pantheon (AIX, Irix, HPUX, Solaris) and the vendor compilers and runtimes.
 *
 * libunwind also implements _Unwind_Backtrace trivially upon itself.
 *)
<*EXTERNAL RTUnwind_Present*> PROCEDURE Present():BOOLEAN;

END RTUnwind.
