UNSAFE INTERFACE UnwindTest;

<*EXTERNAL UnwindTest_Rec*>PROCEDURE Rec(s: REFANY; VAR n:INTEGER; local:ADDRESS; Depth:INTEGER; walk: ADDRESS);
<*EXTERNAL UnwindTest_Init*>PROCEDURE Init();

END UnwindTest.
