(* Copyright (C) 2026 The Critical Mass Modula-3 project.   *)
(* See the file COPYRIGHT for a full description.          *)

UNSAFE MODULE RTCoverage EXPORTS RTCoverage, RTHooks;

IMPORT RTProcess;

(* The registered tables, newest first.  Units register during
   initialization, before other threads exist. *)
TYPE Entry = UNTRACED REF RECORD table: ADDRESS;  next: Entry END;
VAR tables: Entry := NIL;

PROCEDURE RegisterCoverage (table: ADDRESS) =
  VAR e := tables;
  BEGIN
    IF table = NIL THEN RETURN END;
    WHILE e # NIL DO
      IF e.table = table THEN RETURN END;  (* initialized twice *)
      e := e.next;
    END;
    IF tables = NIL THEN RTProcess.RegisterExitor (Report) END;
    tables := NEW (Entry, table := table, next := tables);
  END RegisterCoverage;

PROCEDURE Report () =
  VAR e := tables;
  BEGIN
    IF e = NIL OR NOT Begin () THEN RETURN END;
    WHILE e # NIL DO Table (e.table);  e := e.next END;
    End ();
  END Report;

BEGIN
END RTCoverage.
