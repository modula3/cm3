MODULE Main;
(* A floating-point literal outside its type's range gets a warning, and is an
   infinity or zero (issue 1544).  One that the type can represent, even if
   only roughly, gets none. *)

IMPORT RTIO;

CONST
  Large  = 1.23E123;                             (* warnings *)
  LargeL = 1.0D400;
  LargeX = 1.0X5000;
  LargeN = 400000000000000000000000000000000000000.0;
  Small  = 1.0E-60;
  SmallL = 1.0D-400;
  SmallX = 1.0X-5000;

  Max    = 3.4028234E38;                         (* no warnings *)
  MaxL   = 1.7976931348623157D308;
  Min    = 1.0E-45;                              (* subnormal *)
  MinL   = 4.9D-324;
  Zero   = 0.0;
  ZeroE  = 0.0E-99;
  ZeroL  = 0.000D999;

PROCEDURE Check (name: TEXT;  ok: BOOLEAN) =
  BEGIN
    RTIO.PutText (name);
    IF ok THEN RTIO.PutText (" ok\n") ELSE RTIO.PutText (" WRONG\n") END;
    RTIO.Flush ();
  END Check;

VAR
  max  := LAST (REAL);
  maxL := LAST (LONGREAL);
  maxX := LAST (EXTENDED);

BEGIN
  Check ("Large", Large > max);
  Check ("LargeL", LargeL > maxL);
  Check ("LargeX", LargeX > maxX);
  Check ("LargeN", LargeN > max);
  Check ("Small", Small = 0.0);
  Check ("SmallL", SmallL = 0.0D0);
  Check ("SmallX", SmallX = 0.0X0);
  Check ("Max", Max = max);
  Check ("MaxL", MaxL = maxL);
  Check ("Min", Min > 0.0);
  Check ("MinL", MinL > 0.0D0);
  Check ("Zero", Zero = ZeroE AND ZeroL = 0.0D0);
END Main.
