(* The results of the atomic operations CompareSwap and IsLockFree are
   BOOLEANs like any other: compared, stored, passed, returned, used as an
   index and in AND, OR and NOT. *)

MODULE Main;

IMPORT IO, Fmt, AtomicInteger, AtomicBoolean;

VAR
  at: AtomicInteger.T;  ab: AtomicBoolean.T;
  exp := 0;  t := TRUE;  f := FALSE;  r: BOOLEAN;
  count := ARRAY BOOLEAN OF INTEGER {0, ..};

PROCEDURE P (name: TEXT;  b: BOOLEAN) =
  BEGIN IO.Put (name & " " & Fmt.Bool (b) & "\n") END P;

PROCEDURE Swap (from, to: INTEGER): BOOLEAN =
  BEGIN RETURN AtomicInteger.CompareSwap (at, from, to) END Swap;

BEGIN
  P ("free = TRUE", AtomicInteger.IsLockFree () = t);
  P ("free # FALSE", AtomicInteger.IsLockFree () # f);
  P ("free = free", AtomicInteger.IsLockFree () = AtomicBoolean.IsLockFree ());
  P ("ORD", ORD (AtomicInteger.IsLockFree ()) = 1);
  AtomicInteger.Store (at, 0);
  r := AtomicInteger.CompareSwap (at, exp, 5) = t;  P ("0 to 5", r);
  r := AtomicInteger.CompareSwap (at, exp, 6) = t;  P ("0 to 6", r);
  P ("expected 5", exp = 5);
  P ("and not", AtomicInteger.IsLockFree () AND NOT AtomicInteger.CompareSwap (at, exp, 7));
  P ("call", Swap (7, 8));  P ("call", Swap (7, 9));
  INC (count [Swap (8, 10)]);  INC (count [Swap (8, 11)], 10);
  P ("index", count[TRUE] = 1 AND count[FALSE] = 10);
  AtomicBoolean.Store (ab, TRUE);  r := FALSE;
  P ("boolean", AtomicBoolean.CompareSwap (ab, r, FALSE) = AtomicBoolean.Load (ab));
  P ("expected TRUE", r);
END Main.
