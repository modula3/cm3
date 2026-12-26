UNSAFE INTERFACE UnwindTest;

<*EXTERNAL UnwindTest_NoOpt*>PROCEDURE NoOpt (a:ADDRESS):ADDRESS;
<*EXTERNAL UnwindTest_NoTailcall*>PROCEDURE NoTailcall ();

END UnwindTest.
