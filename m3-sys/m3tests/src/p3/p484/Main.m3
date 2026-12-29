(* Range checks of LONGINT values against bounds that need more than 32
   bits, and values more than 32 bits wide that pass a check on one side
   only; the initial value of a LONGINT variable whose subrange excludes 0,
   and a FOR step.  On a 32-bit target the compiler's own INTEGER does not
   hold these bounds. *)

MODULE Main;

IMPORT IO, Fmt;

CONST Big = 16_100000000L;  (* 2^32 *)

TYPE
  Card = [0L .. LAST (LONGINT)];
  Low  = [FIRST (LONGINT) .. 10L];
  High = [Big .. Big + 9L];

VAR card: Card := 1L;  low: Low := 1L;  high: High;  n := 0;

PROCEDURE Id (l: LONGINT): LONGINT = BEGIN RETURN l END Id;

PROCEDURE SetCard (l: LONGINT) = BEGIN card := l END SetCard;
PROCEDURE SetLow  (l: LONGINT) = BEGIN low := l END SetLow;
PROCEDURE SetHigh (l: LONGINT) = BEGIN high := l END SetHigh;

PROCEDURE Try (name: TEXT;  p: PROCEDURE (l: LONGINT);  l: LONGINT) =
  BEGIN
    TRY p (l) EXCEPT ELSE <*NOWARN*>
      IO.Put (name & " := " & Fmt.LongInt (l) & ": range fault\n");  RETURN;
    END;
    IO.Put (name & " := " & Fmt.LongInt (l) & "\n");
  END Try;

BEGIN
  IO.Put ("initial " & Fmt.LongInt (high) & "\n");
  Try ("card", SetCard, 0L);
  Try ("card", SetCard, 16_7FFFFFFFL);
  Try ("card", SetCard, 16_80000000L);
  Try ("card", SetCard, Big * 5L);
  Try ("card", SetCard, LAST (LONGINT));
  Try ("card", SetCard, -1L);
  Try ("card", SetCard, -Big);
  Try ("low", SetLow, 10L);
  Try ("low", SetLow, 11L);
  Try ("low", SetLow, -Big * 3L);
  Try ("low", SetLow, FIRST (LONGINT));
  Try ("low", SetLow, Big);
  Try ("high", SetHigh, Big);
  Try ("high", SetHigh, Big + 9L);
  Try ("high", SetHigh, Big + 10L);
  Try ("high", SetHigh, Big - 1L);
  Try ("high", SetHigh, 5L);
  FOR i := Id (0L) TO Id (Big * 6L) BY Big * 2L DO INC (n) END;
  FOR i := Id (Big * 6L) TO Id (0L) BY -Big * 3L DO INC (n, 10) END;
  IO.Put ("steps " & Fmt.Int (n) & "\n");
END Main.
