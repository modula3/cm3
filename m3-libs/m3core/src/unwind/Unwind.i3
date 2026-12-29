UNSAFE INTERFACE Unwind;

(* Fairly direct binding to gcc'c unwind.h.
* Indirection and weak typing is unfortunate but serves
* to have one .i3 across ifdefed C and avoid compile-time type mismatches.
*
* That is, we could just about give the underlying names in the EXTERNALs.
*
* We also skip reporting internal frames though perhaps that is over-engineering.
* Perhaps the tests are too sensitive to these details, but RTStack.CurrentFrame,
* unw_init_context, and _Unwind_Backtrace are all similar.
*)

TYPE ReasonCode = {      (* _Unwind_Reason_Code *)
 None,                   (* 0 _URC_NO_REASON *)
 ForeignExceptionCaught, (* 1 _URC_FOREIGN_EXCEPTION_CAUGHT *)
 FatalPhase2,            (* 2 _URC_FATAL_PHASE2_ERROR *)
 FatalPhase1,            (* 3 _URC_FATAL_PHASE1_ERROR *)
 NormalStop,             (* 4 _URC_NORMAL_STOP *)
 EndOfStack,             (* 5 _URC_END_OF_STACK *)
 HandlerFound,           (* 6 _URC_HANDLER_FOUND *)
 InstallContext,         (* 7 _URC_INSTALL_CONTEXT *)
 ContinueUnwind,         (* 8 _URC_CONTINUE_UNWIND *)
 Failure                 (* 9 _URC_FAILURE (ARM EHABI) *)
};

TYPE Context = ADDRESS; (* struct _Unwind_Context* *)

(* Modula-3 Callback for _Unwind_Backtrace; used a nested function for additional context. *)
TYPE TraceFunction = PROCEDURE (context: Context): ReasonCode;

<*EXTERNAL "Unwind_CFA"*> PROCEDURE CFA (context: Context): ADDRESS;
<*EXTERNAL "Unwind_IP"*>  PROCEDURE IP (context: Context): ADDRESS;
<*EXTERNAL "Unwind_RegionStart"*> PROCEDURE RegionStart (context: Context): ADDRESS;

<*EXTERNAL "Unwind_Backtrace"*>
PROCEDURE Backtrace (traceFunction: TraceFunction): ReasonCode;

(* This is an extension to the interface to allow a non-functioning version to be linked and detected.
 * _Unwind_Backtrace is at least as prevalent as gcc, and easily implemented on Windows
 * so maybe this is unnecessarily pessimistic. Of course ideally we could easily revisit
 * a vast Unix pantheon (AIX, Irix, HPUX, Solaris) and the vendor compilers and runtimes.
 *
 * libunwind also implements _Unwind_Backtrace trivially upon itself.
 *)
<*EXTERNAL "Unwind_Present"*> PROCEDURE Present ():BOOLEAN;

END Unwind.
