INTERFACE UnwindTest;

<*EXTERNAL UnwindTest_show_backtrace*>PROCEDURE show_backtrace(debug: BOOLEAN);
<*EXTERNAL UnwindTest_unwind_null_function_entry*>PROCEDURE unwind_null_function_entry(debug: BOOLEAN);
<*EXTERNAL UnwindTest_set_mode*>PROCEDURE set_mode(mode: INTEGER);

END UnwindTest.
