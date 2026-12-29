(* All of RTIO's output goes through RTIO.Write, to stderr, in the order it was
   put.  PutBytes, PutLong, PutLongHex, PutE, PutF and PutG once wrote to
   stdout. *)

UNSAFE MODULE Main;
IMPORT Floats, RTIO, Text;

VAR
  bytes := ARRAY [0..19] OF [0..255] {16_00, 16_01, 16_7F, 16_80, 16_AB, 16_FF, ..};
  seen  := "";
  write := RTIO.Write;

PROCEDURE All () =
  BEGIN
    RTIO.PutText ("bytes: ");
    RTIO.PutBytes (ADR (bytes), 6);                  RTIO.PutText (" [");
    RTIO.PutBytes (ADR (bytes), 0);                  RTIO.PutText ("] ");
    RTIO.PutBytes (ADR (bytes), NUMBER (bytes));     RTIO.PutText ("\n");

    RTIO.PutText ("long: ");
    RTIO.PutLong (0L);                               RTIO.PutChar (' ');
    RTIO.PutLong (-7L);                              RTIO.PutChar (' ');
    RTIO.PutInt (42);                                RTIO.PutChar (' ');
    RTIO.PutLong (LAST (LONGINT));                   RTIO.PutChar (' ');
    RTIO.PutLong (FIRST (LONGINT));                  RTIO.PutText ("\n");

    RTIO.PutText ("hex: ");
    RTIO.PutLongHex (0L);                            RTIO.PutChar (' ');
    RTIO.PutLongHex (16_123456789ABCDEFL);           RTIO.PutChar (' ');
    RTIO.PutHex (16_FACE);                           RTIO.PutChar (' ');
    RTIO.PutLongHex (-1L);                           RTIO.PutChar (' ');
    RTIO.PutLongHex (FIRST (LONGINT));               RTIO.PutText ("\n");

    Floats.Put ();
  END All;

PROCEDURE Catch (a: ADDRESS;  n: INTEGER) =
  VAR p: UNTRACED REF CHAR := a;
  BEGIN
    FOR i := 1 TO n DO
      seen := seen & Text.FromChar (p^);
      INC (p, ADRSIZE (CHAR));
    END;
  END Catch;

BEGIN
  All ();
  RTIO.Flush ();

  (* Now catch it.  It is all caught, and nothing goes past Write. *)
  RTIO.Write := Catch;
  All ();
  RTIO.Flush ();
  RTIO.Write := write;

  RTIO.PutText ("caught:\n");
  RTIO.PutText (seen);
  RTIO.Flush ();
END Main.
