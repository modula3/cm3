(* Test m3core RTStack users RTExStack's PrintStack and RTHeapStats.ReportReachable *)

UNSAFE MODULE Main;
IMPORT Compiler, IO, M3toC, RegEx, RTIO, RTExStack_PrintStack, RTHeapStatsInternal, RTParams, RTStack;
FROM UnwindTest IMPORT NoOpt;

VAR failures := 0;
  repeat := FALSE;
  debug := RTParams.IsPresent("debug");

TYPE Type1 = REF RECORD a:ARRAY[0..1] OF INTEGER; END;
TYPE Type2 = REF RECORD a:ARRAY[0..2] OF REAL; END;

VAR finally := 0;
step := 0;

PROCEDURE Finally(a:INTEGER)=BEGIN
  TRY FINALLY
    INC(finally, a);
    DEC(finally, a);
    INC(finally, 1);
    EVAL NoOpt(ADR(a));
  END;
END Finally;

(* The calls go through these variables so that no back end can inline them:
* each procedure must have a frame of its own.
*)
VAR function1 := Function1;
    function2 := Function2;
    function3 := Function3;

PROCEDURE Function1(b:ADDRESS):INTEGER=
VAR a := NEW(Type1);
BEGIN
  (* Exception handling (try/finally) is to impede inlining, which otherwise
  * breaks this fragile test. Compiler.ThisLine helps functions be different and not combined.
  *)
  TRY RETURN function2(ADR(b)) + NoOpt(ADR(a))+Compiler.ThisLine(); FINALLY Finally(Compiler.ThisLine()); END;
END Function1;

PROCEDURE Function2(b:ADDRESS):INTEGER=
VAR a := NEW(Type2);
BEGIN
  TRY RETURN function3(ADR(b)) + NoOpt(ADR(a))+Compiler.ThisLine(); FINALLY Finally(Compiler.ThisLine()); END;
END Function2;

PROCEDURE Function3(b:ADDRESS):INTEGER=
BEGIN
  RTIO.Flush ();
  RTIO.Write := Write; (* start RTIO capture *)
  TRY
    IF RTStack.Has_walker() THEN
      IF step = 0 THEN RTExStack_PrintStack.PrintStack(0);
      ELSE RTHeapStatsInternal.ReportReachableInternal(TRUE); END;
    END;
    RETURN NoOpt(ADR(b));
  FINALLY
    RTIO.Flush ();
    RTIO.Write := nextWriter; (* stop RTIO capture *)
  END;
END Function3;

(* Intercept RTIO. *)

(* The buffer must be large enough to hold all of the output. *)

CONST Size = 16_FFFFF;
TYPE Buffer = RECORD
  i: [0..Size - 1];
  buf: ARRAY [0..Size] OF CHAR;
END;

VAR buffer: Buffer;
VAR bufferInit: Buffer;
VAR nextWriter := RTIO.Write;(* typically RTOS.Write *)

PROCEDURE Write(a: ADDRESS;  n: INTEGER) =
BEGIN
  FOR i := 0 TO n - 1 DO
    buffer.buf[buffer.i + i] := LOOPHOLE(a, UNTRACED REF ARRAY [0..Size] OF CHAR)[i];
  END;
  INC(buffer.i, n);
  IF debug THEN
    nextWriter(a, n);
  END;
END Write;

(* The buffer contents are highly variable.
* Sometimes traced pointers occur twice, or once, or are skipped,
* or occur in different orders relative to functions.
* Sometimes there is an extra mystery frame between DumpStack and DumpStacks.
*
* TODO: Some systems say like: [Function1 + 0x30 in Main.m3]
* And others say: [Main__Function1]
*)
<*FATAL RegEx.Error*>
VAR regex := RegEx.Compile("Function3.+Function2.+Function1");

BEGIN
  REPEAT

    FOR i := 0 TO 1 DO
      step := i;
      buffer := bufferInit;
      EVAL function1(NIL);

      IF RTStack.Has_walker() AND -1 = RegEx.Execute(regex, M3toC.StoT(ADR(buffer.buf))) THEN
        INC(failures, 1);
        RTIO.PutText("Buffer does not match regex.\n");
        RTIO.Flush();
      END;
    END;

    repeat := (failures # 0 AND NOT debug);
    debug := TRUE;
    IF repeat THEN
      RTIO.PutText("\n\n--- again verbose upon failure ---\n\n");
      RTIO.Flush();
    END;
  UNTIL NOT repeat;

  IF failures = 0 THEN
    IO.Put("ok ");
    IO.PutInt(finally);
    IO.Put("\n");
  END;

END Main.
