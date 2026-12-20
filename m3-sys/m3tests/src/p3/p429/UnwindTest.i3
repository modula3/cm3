INTERFACE UnwindTest;

<*EXTERNAL UnwindTest_show_backtrace*>PROCEDURE show_backtrace(debug: BOOLEAN);
<*EXTERNAL UnwindTest_unwind_null_function_entry*>PROCEDURE unwind_null_function_entry(debug: BOOLEAN);
<*EXTERNAL UnwindTest_set_mode*>PROCEDURE set_mode(mode: INTEGER);
<*EXTERNAL UnwindTest_StackBounds*>PROCEDURE StackBounds(debug: BOOLEAN);

<*EXTERNAL UnwindTest_eh_DumpStack*>     PROCEDURE eh_DumpStack(verbose: BOOLEAN);
<*EXTERNAL UnwindTest_eh_show_backtrace*>PROCEDURE eh_show_backtrace(verbose: BOOLEAN);
<*EXTERNAL UnwindTest_Init*>             PROCEDURE Init();
<*EXTERNAL UnwindTest_DefeatOptimizer*>  PROCEDURE DefeatOptimizer (p: ADDRESS):ADDRESS;
END UnwindTest.
