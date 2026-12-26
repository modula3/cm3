(* Test m3core RTAllocStats using RTUnwind or RTStack, expecting the same results. *)

UNSAFE MODULE Main;
IMPORT IO, RTIO, RTParams, RTProcedureSRC;
FROM RTAllocStatsInternal IMPORT StackWalkConfig;
FROM RTStack IMPORT ConfigType;
IMPORT RTAllocStats AS RT;
IMPORT RTAllocStatsInternal AS RTI;

TYPE Frame = RECORD index, pc, sp: INTEGER; END;

VAR trace: ARRAY [0..NUMBER (ConfigType) - 1], [0..2] OF Frame;
    traceIndex := 0;
    failures := 0;
    debug := FALSE;

PROCEDURE GetSiteFrame (index, pc, sp: INTEGER) =
VAR proc: ADDRESS := NIL;  file, name: RTProcedureSRC.Name;
BEGIN
  RTProcedureSRC.FromPC (LOOPHOLE (pc - 1, ADDRESS), proc, file, name);
  <* ASSERT proc # NIL *>
  <* ASSERT file # NIL *>
  <* ASSERT name # NIL *>
  IF debug THEN
    RTIO.PutText ("GetSiteFrame index:");
    RTIO.PutHex (index);
    RTIO.PutText (" pc:");
    RTIO.PutHex (pc);
    RTIO.PutText (" sp:");
    RTIO.PutHex (sp);
    RTIO.PutText (" proc:");
    RTIO.PutAddr (proc);
    RTIO.PutText (" file:");
    RTIO.PutString (file);
    RTIO.PutText (" name:");
    RTIO.PutString (name);
    RTIO.PutText ("\n");
  END;
  trace [ORD (StackWalkConfig)][traceIndex] := Frame{index, pc, sp};
  IF ORD (StackWalkConfig) # 0 THEN
    <* ASSERT trace [ORD (StackWalkConfig)][traceIndex] = trace [ORD (StackWalkConfig) - 1][traceIndex] *>
  END;
  INC (traceIndex);
END GetSiteFrame;

BEGIN
  debug := RTParams.IsPresent ("debug");
  RT.EnableTrace (TYPECODE (REF RECORD END));
  RTI.GetSiteFrame := GetSiteFrame;

  FOR config := FIRST (ConfigType) TO LAST (ConfigType) DO
    IF config # ConfigType.None THEN
      StackWalkConfig := config;
      traceIndex := 0;
      EVAL NEW (REF RECORD END);
    END;
  END;

  FOR siteChoice1 := 0 TO NUMBER (trace) - 2 DO
    FOR siteChoice2 := siteChoice1 + 1 TO NUMBER (trace) - 1 DO
      FOR index := FIRST (trace [siteChoice1]) TO LAST (trace [siteChoice1]) DO
        IF siteChoice1 # ORD (ConfigType.None) AND siteChoice2 # ORD (ConfigType.None) THEN
          IF debug THEN
            RTIO.PutText ("comparing index:");
            RTIO.PutInt (index);
            RTIO.PutText (" siteChoice1:");
            RTIO.PutInt (ORD(siteChoice1));
            RTIO.PutText (" siteChoice2:");
            RTIO.PutInt (ORD(siteChoice2));
            RTIO.PutText ("\n");
          END;
          IF trace[siteChoice1][index].pc # trace[siteChoice2][index].pc THEN
            RTIO.PutText ("pc mismatch\n");
            INC (failures);
          END;
          IF trace[siteChoice1][index].sp # trace[siteChoice2][index].sp THEN
            RTIO.PutText ("sp mismatch\n");
            INC (failures);
          END;
          IF trace[siteChoice1][index].index # trace[siteChoice2][index].index THEN
            RTIO.PutText ("index mismatch\n");
            INC (failures);
          END;
        END;
      END;
    END;
  END;

  RTIO.Flush ();
  IF failures = 0 THEN IO.Put ("ok\n") END;

END Main.
