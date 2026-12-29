MODULE FloatsC EXPORTS Floats;
IMPORT RTIO;

PROCEDURE Put () =
  BEGIN
    RTIO.PutText ("floats: ");
    RTIO.PutE (1234.5D0);           RTIO.PutChar (' ');
    RTIO.PutF (-0.25D0);            RTIO.PutChar (' ');
    RTIO.PutG (1.0D100);            RTIO.PutText (" [");
    RTIO.PutF (LAST (LONGREAL));    RTIO.PutText ("]\n");
  END Put;

BEGIN
END FloatsC.
