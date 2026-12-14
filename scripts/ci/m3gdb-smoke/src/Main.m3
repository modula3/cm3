MODULE Main;
IMPORT IO, Fmt;

TYPE
  Point = RECORD x, y: INTEGER END;
  Node = REF RECORD val: INTEGER; name: TEXT; next: Node END;

VAR
  gCount: INTEGER := 7;
  gName: TEXT := "global text";
  gPt := Point{3, 4};
  gList: Node := NIL;

PROCEDURE Work (n: INTEGER; t: TEXT; p: Point; r: Node): INTEGER =
  VAR sum := n + p.x + p.y;
  BEGIN
    IF r # NIL THEN INC(sum, r.val) END;
    IO.Put(t & " " & Fmt.Int(sum) & "\n");
    RETURN sum;
  END Work;

BEGIN
  gList := NEW(Node, val := 42, name := "first", next := NIL);
  gList := NEW(Node, val := 43, name := "second", next := gList);
  EVAL Work(gCount, gName, gPt, gList);
END Main.
