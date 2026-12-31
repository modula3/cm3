UNSAFE MODULE RTUnwind;

VAR stackGrowsDown := StackGrowsDown();

PROCEDURE CFA_Compare(left, right:ADDRESS):INTEGER=
BEGIN
  IF left = right THEN RETURN 0; END;
  IF (left < right) = stackGrowsDown THEN RETURN -1; END;
  RETURN 1;
END CFA_Compare;

PROCEDURE CFA_Less(left, right: ADDRESS):BOOLEAN=
BEGIN
  RETURN CFA_Compare(left, right) < 0;
END CFA_Less;

PROCEDURE CFA_LessOrEqual(left, right: ADDRESS):BOOLEAN=
BEGIN
  RETURN CFA_Compare(left, right) <= 0;
END CFA_LessOrEqual;

PROCEDURE CFA_Greater(left, right: ADDRESS):BOOLEAN=
BEGIN
  RETURN CFA_Compare(left, right) > 0;
END CFA_Greater;

PROCEDURE CFA_GreaterOrEqual(left, right: ADDRESS):BOOLEAN=
BEGIN
  RETURN CFA_Compare(left, right) >= 0;
END CFA_GreaterOrEqual;

PROCEDURE IPForFunctionLookup(context: Context):ADDRESS=
VAR ip_before_insn := FALSE;
    ip := IPInfo(context, ip_before_insn);
BEGIN
  RETURN ip - ORD(ip # NIL AND NOT ip_before_insn);
END IPForFunctionLookup;

(* Internals *)

PROCEDURE InternalCallback(context:Context; READONLY traceFunction:TraceFunction):ReasonCode=
BEGIN
  RETURN traceFunction(context);
END InternalCallback;

BEGIN
END RTUnwind.
