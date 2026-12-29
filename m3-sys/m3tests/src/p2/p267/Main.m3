(* Test that RTHeapRep.RegisterFinalCleanup can register more than one
   cleanup for the same object, and that each is called once. *)

UNSAFE MODULE Main;
IMPORT RTHeapRep, RTIO, RTCollector;

CONST
  Wanted = 10;     (* stop when both cleanups have run for this many objects *)
  Max    = 1000;   (* give up after making this many *)

TYPE
  Id = [0 .. Max - 1];
  A = OBJECT id: Id END;

VAR
  (* How often each cleanup has run, for each object and in all.  The
     collector calls the cleanups, so they only count. *)
  calls1, calls2 := ARRAY Id OF INTEGER {0, ..};
  total1, total2 := 0;
  made := 0;
  bad := 0;

PROCEDURE Clean1(r: REFANY) =
BEGIN
  INC(calls1[NARROW(r, A).id]);
  INC(total1);
END Clean1;

PROCEDURE Clean2(r: REFANY) =
BEGIN
  INC(calls2[NARROW(r, A).id]);
  INC(total2);
END Clean2;

PROCEDURE Test(id: Id) =
VAR a := NEW(A, id := id);
BEGIN
  RTHeapRep.RegisterFinalCleanup(a, Clean1);
  RTHeapRep.RegisterFinalCleanup(a, Clean2);
END Test;

PROCEDURE Report(name: TEXT; value: INTEGER) =
BEGIN
  RTIO.PutText(name);
  RTIO.PutInt(value);
  RTIO.PutText("\n");
END Report;

BEGIN
  WHILE (total1 < Wanted OR total2 < Wanted) AND made < Max DO
    Test(made);
    INC(made);
    RTCollector.Collect();
  END;

  (* No object may have had one cleanup without the other, or either twice. *)
  FOR i := FIRST(Id) TO LAST(Id) DO
    IF calls1[i] # calls2[i] OR calls1[i] > 1 THEN INC(bad); END;
  END;

  IF total1 >= Wanted AND total2 >= Wanted AND bad = 0 THEN
    RTIO.PutText("OK\n");
  ELSE
    Report("objects made: ", made);
    Report("calls of Clean1: ", total1);
    Report("calls of Clean2: ", total2);
    Report("objects not cleaned once by each: ", bad);
  END;
  RTIO.Flush();
END Main.
