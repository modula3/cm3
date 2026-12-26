(* Test m3core RTHeapStats using RTUnwind or RTStack, expecting the same results. *)

UNSAFE MODULE Main;
IMPORT Cstring, M3toC, Text;
IMPORT IO, RTIO, RTParams, RTHeapStatsInternal;
IMPORT RTStack, RTUnwind;
FROM RTHeapStatsInternal IMPORT StackWalkConfig;
FROM RTStack IMPORT ConfigType;

VAR failures := 0;
  repeat := FALSE;
  debug := RTParams.IsPresent("debug");

TYPE T1 = REF RECORD a:ARRAY[0..1] OF REAL; END;
TYPE T2 = REF RECORD a:ARRAY[0..10] OF REAL; END;
TYPE T3 = REF RECORD a:ARRAY[0..100] OF REAL; END;

PROCEDURE F1() =
VAR a := NEW(REF CHAR);
BEGIN
  F2(ADR(a));
END F1;

PROCEDURE F2(a: ADDRESS) =
VAR b := NEW(REF INTEGER);
    b2 := NEW(REF INTEGER);
BEGIN
  F3(ADR(a), ADR(b), ADR(b2));
END F2;

PROCEDURE F3(a,b,c: ADDRESS)=
VAR d := NEW(T2);
    e := NEW(REF RECORD b:ARRAY[0..100] OF INTEGER; END);
    f := NEW(T3);
BEGIN
  F4(ADR(a), ADR(b), ADR(c), ADR(d), ADR(e), ADR(f));
END F3;

PROCEDURE F4(a,b,c,d,e,f: ADDRESS)=
VAR g := NEW(T1);
BEGIN
  F5(ADR(g), b, c, d, f, e, a);
END F4;

(* Intercept RTIO. *)

(* The buffers must be large enough to hold all of the output. *)
TYPE Buffer = RECORD
  i := 0;
  buf: ARRAY [0..16_FFFFF] OF CHAR;
END;

VAR buffers: ARRAY ConfigType OF Buffer;

(* Lines that vary. *)

(* Different config. *)
VAR ignore1Text := "ResolveConfig:";
VAR ignore1String := M3toC.SharedTtoS (ignore1Text);
VAR ignore1Length := Text.Length (ignore1Text);

(* Different offset in first frame. *)
VAR ignore2Text := "           --> DumpStack + ";
VAR ignore2String := M3toC.SharedTtoS (ignore2Text);
VAR ignore2Length := Text.Length (ignore2Text);

VAR ignoring1MessageText := "ignoring (for test verification purposes):";
VAR ignoring1Message := M3toC.SharedTtoS (ignoring1MessageText);
VAR ignoring1MessageLength := Text.Length (ignoring1MessageText);

VAR ignoring2MessageText := "";
VAR ignoring2Message := M3toC.SharedTtoS (ignoring2MessageText);
VAR ignoring2MessageLength := Text.Length (ignoring2MessageText);

VAR nextWriter := RTIO.Write; (* typically RTOS.Write *)

PROCEDURE Write (a: ADDRESS;  n: INTEGER) =
VAR ignore := (n > ignore1Length AND Cstring.strstr (a, ignore1String) # NIL)
           OR (n > ignore2Length AND Cstring.strstr (a, ignore2String) # NIL);
BEGIN
  IF NOT ignore THEN
    WITH buf = buffers [StackWalkConfig] DO
      FOR i := 0 TO n - 1 DO
        buf.buf[buf.i + i] := LOOPHOLE (a, UNTRACED REF ARRAY [0..16_FFFFF] OF CHAR)[i];
      END;
      INC (buf.i, n);
    END;
  END;
  IF debug THEN
    IF ignore THEN
      nextWriter (ignoring1Message, ignoring1MessageLength);
    END;
    nextWriter (a, n);
    IF ignore THEN
      nextWriter (ignoring2Message, ignoring2MessageLength);
    END;
  END;
END Write;

PROCEDURE F5(<*UNUSED*>a,b,c,d,e,f,g: ADDRESS)=
BEGIN

  FOR config := FIRST (ConfigType) TO LAST (ConfigType) DO
    IF debug THEN
      RTIO.Flush ();
      RTIO.Write := nextWriter; (* suspend RTIO capture so that @M3debug can succeed *)
      RTIO.PutText ("\n---- config:");
      RTIO.PutInt (ORD(config));
      RTIO.PutText ("\n");
      RTIO.Flush ();
      RTIO.Write := Write; (* resume RTIO capture *)
    END;
    StackWalkConfig := config;
    RTHeapStatsInternal.ReportReachableInternal(TRUE);
  END;
END F5;

BEGIN
  REPEAT
    RTIO.Write := Write;
    F1();

    INC (failures, ORD (buffers [ConfigType.Unwind] # buffers [ConfigType.Stack]));

    (* Empirically, require at least 1000 characters of output. *)
    INC (failures, ORD (buffers [ConfigType.Unwind].i < 1000));

    IF NOT (RTStack.Has_walker () AND RTUnwind.Present ()) THEN
      INC (failures, 1);
      RTIO.PutText ("The test can only check itself, if RTUnwind and RTStack are both available.\n");
      RTIO.Flush ();
    END;

(* TODO: The buffers should look like this:
[0-9 ]+ --> DumpStacks + [0-9]+ in RTHeapStats.m3
[0-9 ]+ --> ReportReachableInternal \+ [0-9 ]+ in RTHeapStats.m3
[0-9 ]+ --> F5 \+ [0-9]+ in Main.m3
[0-9 ]+ --> F4 \+ [0-9]+ in Main.m3
[x0-9a-f ]+ Main.T1
[0-9 ]+ --> F3 \+ [0-9]+ in Main.m3
[x0-9a-f ]+ Main.T2
[x0-9a-f ]+  <anon type>
[x0-9a-f ]+  Main.T3
[0-9 ]+ --> F2 \+ [0-9]+ in Main.m3
[x0-9a-f ]+  RTHooks.RefInt
[x0-9a-f ]+  RTHooks.RefInt
[0-9 ]+ --> F1 \+ [0-9]+ in Main.m3
[x0-9a-f ]+ RTHooks.RefChar
[0-9 ]+ --> Main_M3 \+ [0-9]+ in Main.m3
[0-9 ]+ --> RunMainBody \+ [0-9]+ in RTLinker.m3
*)

    IF failures = 0 THEN IO.Put ("ok\n"); END;

    repeat := (failures # 0 AND NOT debug);
    debug := TRUE;
    IF repeat THEN
      RTIO.PutText ("\n\n--- again verbose upon failure ---\n\n");
      RTIO.Flush ();
    END;
  UNTIL NOT repeat;
END Main.
