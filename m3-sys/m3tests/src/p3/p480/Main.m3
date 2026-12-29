(* An array constructor whose elements are open arrays of a shape known only
   at run time is built in a temporary of that size.  It is not on the
   stack, where a loop would use more for each one until the procedure
   returned; and it holds its elements' references while later elements are
   evaluated, though a collection happens then. *)

MODULE Main;

IMPORT IO, Fmt, RTCollector;

TYPE
  Row = ARRAY OF INTEGER;  Node = REF RECORD v: INTEGER END;  Nodes = ARRAY OF Node;

VAR row := NEW (REF Row, 1000);

PROCEDURE Sum (READONLY a: ARRAY OF Row): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 0 TO LAST (a) DO INC (s, a[i, 0] + a[i, LAST (a[0])]) END;
    RETURN s;
  END Sum;

PROCEDURE Loop (n: INTEGER): INTEGER =
  VAR s := 0;
  BEGIN
    FOR i := 1 TO n DO s := s + Sum (ARRAY OF Row {row^, row^}) END;
    RETURN s;
  END Loop;

PROCEDURE New (n, base: INTEGER): REF Nodes =
  VAR r := NEW (REF Nodes, n);
  BEGIN
    FOR i := 0 TO n - 1 DO r[i] := NEW (Node, v := base + i) END;
    FOR i := 1 TO 3 DO RTCollector.Collect () END;
    RETURN r;
  END New;

PROCEDURE SumN (READONLY a: ARRAY OF Nodes): INTEGER =
  VAR s := 0;
  BEGIN
    RTCollector.Collect ();
    FOR i := 0 TO LAST (a) DO
      FOR j := 0 TO LAST (a[i]) DO s := s * 2 + a[i, j].v END;
    END;
    RETURN s;
  END SumN;

PROCEDURE Shape () =
  BEGIN
    EVAL SumN (ARRAY OF Nodes {New (3, 1)^, New (4, 1)^});
  END Shape;

BEGIN
  row[0] := 1;  row[999] := 2;
  IO.Put (Fmt.Int (Loop (10)) & "\n");
  IO.Put (Fmt.Int (Loop (100000)) & "\n");
  FOR i := 1 TO 20 DO
    IF SumN (ARRAY OF Nodes {New (3, 1)^, New (3, 4)^, New (3, 7)^}) # 1013 THEN
      IO.Put ("an element was lost\n");
    END;
  END;
  TRY <*NOWARN*> Shape ();  IO.Put ("no fault\n");
  EXCEPT ELSE IO.Put ("3 and 4 elements: fault\n");
  END;
END Main.
