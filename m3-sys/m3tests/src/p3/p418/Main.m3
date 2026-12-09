(* The Atomic interfaces of m3core: every operation on every instance,
   with each memory order the operation allows, and counters that several
   threads update at once. *)

UNSAFE MODULE Main;

IMPORT IO, Fmt, Thread;
IMPORT AtomicInteger AS AI, AtomicLongint AS AL, AtomicAddress AS AA;
IMPORT AtomicRefany AS AR, AtomicBoolean AS AB, AtomicChar AS AC;
IMPORT AtomicWideChar AS AW;

VAR failures := 0;

PROCEDURE Check (name: TEXT; ok: BOOLEAN) =
  BEGIN
    IF NOT ok THEN
      IO.Put ("FAIL " & name & "\n");
      INC (failures);
    END;
  END Check;

PROCEDURE Integer () =
  VAR v: AI.T;  e: INTEGER;
  BEGIN
    Check ("Integer IsLockFree", AI.IsLockFree ());
    AI.Store (v, 5);
    Check ("Integer Store", AI.Load (v) = 5);
    AI.Store (v, 6, AI.Order.Relaxed);
    Check ("Integer Store Relaxed", AI.Load (v, AI.Order.Relaxed) = 6);
    AI.Store (v, 7, AI.Order.Release);
    Check ("Integer Store Release", AI.Load (v, AI.Order.Acquire) = 7);
    Check ("Integer Swap", AI.Swap (v, 8) = 7);
    Check ("Integer Swap Relaxed", AI.Swap (v, 9, AI.Order.Relaxed) = 8);
    Check ("Integer Swap Release", AI.Swap (v, 10, AI.Order.Release) = 9);
    Check ("Integer Swap Acquire", AI.Swap (v, 11, AI.Order.Acquire) = 10);
    Check ("Integer Swap AcquireRelease",
           AI.Swap (v, 12, AI.Order.AcquireRelease) = 11);
    Check ("Integer after Swap", AI.Load (v) = 12);
    e := 12;
    Check ("Integer CompareSwap succeeds", AI.CompareSwap (v, e, 13));
    Check ("Integer CompareSwap stored", AI.Load (v) = 13 AND e = 12);
    e := 3;
    Check ("Integer CompareSwap fails", NOT AI.CompareSwap (v, e, 14));
    Check ("Integer CompareSwap updated expected", AI.Load (v) = 13 AND e = 13);
    e := 13;
    Check ("Integer CompareSwap AcquireRelease/Acquire",
           AI.CompareSwap (v, e, 15, AI.Order.AcquireRelease,
                           AI.Order.Acquire));
    e := 15;
    Check ("Integer CompareSwap Relaxed/Relaxed",
           AI.CompareSwap (v, e, 16, AI.Order.Relaxed, AI.Order.Relaxed));
    Check ("Integer FetchInc", AI.FetchInc (v) = 16 AND AI.Load (v) = 17);
    Check ("Integer FetchInc 5", AI.FetchInc (v, 5) = 17 AND AI.Load (v) = 22);
    Check ("Integer FetchDec 7", AI.FetchDec (v, 7) = 22 AND AI.Load (v) = 15);
    Check ("Integer FetchDec", AI.FetchDec (v, order := AI.Order.Relaxed) = 15
                               AND AI.Load (v) = 14);
    Check ("Integer FetchOr", AI.FetchOr (v, 16_21) = 14
                              AND AI.Load (v) = 16_2F);
    Check ("Integer FetchAnd", AI.FetchAnd (v, 16_35, AI.Order.Acquire) = 16_2F
                               AND AI.Load (v) = 16_25);
    Check ("Integer FetchXor", AI.FetchXor (v, 16_0F, AI.Order.Release) = 16_25
                               AND AI.Load (v) = 16_2A);
    AI.Store (v, LAST (INTEGER));
    Check ("Integer FetchInc wraps", AI.FetchInc (v) = LAST (INTEGER)
                                     AND AI.Load (v) = FIRST (INTEGER));
    Check ("Integer FetchDec wraps", AI.FetchDec (v) = FIRST (INTEGER)
                                     AND AI.Load (v) = LAST (INTEGER));
    AI.Store (v, -1);
    Check ("Integer negative", AI.FetchInc (v, 3) = -1 AND AI.Load (v) = 2);
    AI.Fence ();
    AI.Fence (AI.Order.Relaxed);
    AI.Fence (AI.Order.Release);
    AI.Fence (AI.Order.Acquire);
    AI.Fence (AI.Order.AcquireRelease);
  END Integer;

PROCEDURE Longint () =
  CONST Big = 16_123456789L;  Big2 = 16_FEDCBA987L;
  VAR v: AL.T;  e: LONGINT;
  BEGIN
    Check ("Longint IsLockFree", AL.IsLockFree ());
    AL.Store (v, Big);
    Check ("Longint Store", AL.Load (v) = Big);
    AL.Store (v, Big2, AL.Order.Relaxed);
    Check ("Longint Store Relaxed", AL.Load (v, AL.Order.Relaxed) = Big2);
    Check ("Longint Swap", AL.Swap (v, Big) = Big2 AND AL.Load (v) = Big);
    e := Big;
    Check ("Longint CompareSwap succeeds", AL.CompareSwap (v, e, Big2)
                                           AND AL.Load (v) = Big2);
    e := Big;
    Check ("Longint CompareSwap fails", NOT AL.CompareSwap (v, e, 0L)
                                        AND e = Big2);
    Check ("Longint FetchInc", AL.FetchInc (v) = Big2
                               AND AL.Load (v) = Big2 + 1L);
    AL.Store (v, 16_FFFFFFFFL);
    Check ("Longint FetchInc carries", AL.FetchInc (v) = 16_FFFFFFFFL
                                       AND AL.Load (v) = 16_100000000L);
    Check ("Longint FetchDec borrows", AL.FetchDec (v, 2) = 16_100000000L
                                       AND AL.Load (v) = 16_FFFFFFFEL);
    AL.Store (v, Big);
    Check ("Longint FetchOr", AL.FetchOr (v, 16_F00000000L) = Big
                              AND AL.Load (v) = 16_F23456789L);
    Check ("Longint FetchAnd", AL.FetchAnd (v, 16_F0000FFFFL) = 16_F23456789L
                               AND AL.Load (v) = 16_F00006789L);
    Check ("Longint FetchXor", AL.FetchXor (v, 16_F00000000L) = 16_F00006789L
                               AND AL.Load (v) = 16_6789L);
    AL.Store (v, LAST (LONGINT));
    Check ("Longint FetchInc wraps", AL.FetchInc (v) = LAST (LONGINT)
                                     AND AL.Load (v) = FIRST (LONGINT));
  END Longint;

PROCEDURE Address () =
  VAR v: AA.T;  e: ADDRESS;  x: ARRAY [0 .. 3] OF INTEGER;
      p0 := ADR (x[0]);  p1 := ADR (x[1]);
  BEGIN
    Check ("Address IsLockFree", AA.IsLockFree ());
    AA.Store (v, p0);
    Check ("Address Store", AA.Load (v) = p0);
    Check ("Address Swap", AA.Swap (v, p1) = p0 AND AA.Load (v) = p1);
    e := p1;
    Check ("Address CompareSwap succeeds", AA.CompareSwap (v, e, p0)
                                           AND AA.Load (v) = p0);
    e := NIL;
    Check ("Address CompareSwap fails", NOT AA.CompareSwap (v, e, p1)
                                        AND e = p0);
    Check ("Address FetchInc", AA.FetchInc (v, BYTESIZE (INTEGER)) = p0
                               AND AA.Load (v) = p1);
    Check ("Address FetchDec", AA.FetchDec (v, BYTESIZE (INTEGER)) = p1
                               AND AA.Load (v) = p0);
    AA.Store (v, LOOPHOLE (16_F0, ADDRESS));
    Check ("Address FetchOr", AA.FetchOr (v, LOOPHOLE (16_0C, ADDRESS))
                              = LOOPHOLE (16_F0, ADDRESS)
                              AND AA.Load (v) = LOOPHOLE (16_FC, ADDRESS));
    Check ("Address FetchAnd", AA.FetchAnd (v, LOOPHOLE (16_3C, ADDRESS))
                               = LOOPHOLE (16_FC, ADDRESS)
                               AND AA.Load (v) = LOOPHOLE (16_3C, ADDRESS));
    Check ("Address FetchXor", AA.FetchXor (v, LOOPHOLE (16_3F, ADDRESS))
                               = LOOPHOLE (16_3C, ADDRESS)
                               AND AA.Load (v) = LOOPHOLE (16_03, ADDRESS));
    AA.Store (v, NIL);
  END Address;

PROCEDURE Refany () =
  VAR v: AR.T;  e: REFANY;  r1 := NEW (REF INTEGER);  r2 := NEW (REF INTEGER);
  BEGIN
    Check ("Refany IsLockFree", AR.IsLockFree ());
    AR.Store (v, r1);
    Check ("Refany Store", AR.Load (v) = r1);
    Check ("Refany Swap", AR.Swap (v, r2) = r1 AND AR.Load (v) = r2);
    e := r2;
    Check ("Refany CompareSwap succeeds", AR.CompareSwap (v, e, r1)
                                          AND AR.Load (v) = r1);
    e := NIL;
    Check ("Refany CompareSwap fails", NOT AR.CompareSwap (v, e, r2)
                                       AND e = r1);
  END Refany;

PROCEDURE Boolean () =
  VAR v: AB.T;  e: BOOLEAN;
  BEGIN
    Check ("Boolean IsLockFree", AB.IsLockFree ());
    AB.Store (v, TRUE);
    Check ("Boolean Store", AB.Load (v) = TRUE);
    Check ("Boolean Swap", AB.Swap (v, FALSE) = TRUE AND AB.Load (v) = FALSE);
    e := FALSE;
    Check ("Boolean CompareSwap succeeds", AB.CompareSwap (v, e, TRUE)
                                           AND AB.Load (v));
    e := FALSE;
    Check ("Boolean CompareSwap fails", NOT AB.CompareSwap (v, e, FALSE) AND e);
    Check ("Boolean FetchXor", AB.FetchXor (v, TRUE) AND NOT AB.Load (v));
    Check ("Boolean FetchOr", NOT AB.FetchOr (v, TRUE) AND AB.Load (v));
    Check ("Boolean FetchAnd", AB.FetchAnd (v, FALSE) AND NOT AB.Load (v));
    Check ("Boolean FetchInc", NOT AB.FetchInc (v) AND AB.Load (v));
    Check ("Boolean FetchDec", AB.FetchDec (v) AND NOT AB.Load (v));
  END Boolean;

PROCEDURE Char () =
  VAR v: AC.T;  e: CHAR;
  BEGIN
    Check ("Char IsLockFree", AC.IsLockFree ());
    AC.Store (v, 'a');
    Check ("Char Store", AC.Load (v) = 'a');
    Check ("Char Swap", AC.Swap (v, 'b') = 'a' AND AC.Load (v) = 'b');
    e := 'b';
    Check ("Char CompareSwap succeeds", AC.CompareSwap (v, e, 'c')
                                        AND AC.Load (v) = 'c');
    e := 'x';
    Check ("Char CompareSwap fails", NOT AC.CompareSwap (v, e, 'd')
                                     AND e = 'c');
    Check ("Char FetchInc", AC.FetchInc (v, 2) = 'c' AND AC.Load (v) = 'e');
    Check ("Char FetchDec", AC.FetchDec (v) = 'e' AND AC.Load (v) = 'd');
    Check ("Char FetchAnd", AC.FetchAnd (v, VAL (16_DF, CHAR)) = 'd'
                            AND AC.Load (v) = 'D');
    Check ("Char FetchOr", AC.FetchOr (v, VAL (16_20, CHAR)) = 'D'
                           AND AC.Load (v) = 'd');
    Check ("Char FetchXor", AC.FetchXor (v, VAL (16_20, CHAR)) = 'd'
                            AND AC.Load (v) = 'D');
    AC.Store (v, LAST (CHAR));
    Check ("Char high", AC.Load (v) = LAST (CHAR)
                        AND AC.FetchDec (v) = LAST (CHAR));
  END Char;

PROCEDURE WideChar () =
  VAR v: AW.T;  e: WIDECHAR;
  BEGIN
    Check ("WideChar IsLockFree", AW.IsLockFree ());
    AW.Store (v, W'\x1234');
    Check ("WideChar Store", AW.Load (v) = W'\x1234');
    Check ("WideChar Swap", AW.Swap (v, W'\xFFFF') = W'\x1234'
                            AND AW.Load (v) = W'\xFFFF');
    e := W'\xFFFF';
    Check ("WideChar CompareSwap succeeds", AW.CompareSwap (v, e, W'a')
                                            AND AW.Load (v) = W'a');
    e := W'z';
    Check ("WideChar CompareSwap fails", NOT AW.CompareSwap (v, e, W'b')
                                         AND e = W'a');
    Check ("WideChar FetchInc", AW.FetchInc (v, 16_100) = W'a'
                                AND AW.Load (v) = W'\x0161');
    Check ("WideChar FetchXor", AW.FetchXor (v, W'\x0100') = W'\x0161'
                                AND AW.Load (v) = W'a');
  END WideChar;

(* Several threads update one counter at once; none of the increments may
   be lost. *)

CONST Threads = 4;  Rounds = 100000;

VAR
  count: AI.T;
  lcount: AL.T;
  casCount: AI.T;

TYPE Closure = Thread.Closure OBJECT OVERRIDES apply := Work END;

PROCEDURE Work (<*UNUSED*> cl: Closure): REFANY =
  VAR old: INTEGER;
  BEGIN
    FOR i := 1 TO Rounds DO
      EVAL AI.FetchInc (count);
      EVAL AL.FetchInc (lcount, 16_10000);
      old := AI.Load (casCount);
      WHILE NOT AI.CompareSwap (casCount, old, old + 1) DO END;
    END;
    RETURN NIL;
  END Work;

PROCEDURE Counters () =
  VAR t: ARRAY [1 .. Threads] OF Thread.T;
  BEGIN
    AI.Store (count, 0);
    AL.Store (lcount, 0L);
    AI.Store (casCount, 0);
    FOR i := FIRST (t) TO LAST (t) DO t[i] := Thread.Fork (NEW (Closure)) END;
    FOR i := FIRST (t) TO LAST (t) DO EVAL Thread.Join (t[i]) END;
    Check ("FetchInc counter", AI.Load (count) = Threads * Rounds);
    Check ("Longint FetchInc counter",
           AL.Load (lcount) = VAL (Threads * Rounds, LONGINT) * 16_10000L);
    Check ("CompareSwap counter", AI.Load (casCount) = Threads * Rounds);
  END Counters;

BEGIN
  Integer ();
  Longint ();
  Address ();
  Refany ();
  Boolean ();
  Char ();
  WideChar ();
  Counters ();
  IO.Put (Fmt.Int (failures) & " failures\n");
END Main.
