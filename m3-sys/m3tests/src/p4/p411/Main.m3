(* Records passed to and returned from C functions by value, through
   <*EXTERNAL*> procedures (#1539, #1218): records of 4, 8, 16 and 32
   bytes, as parameters and as results.  An EXTERNAL procedure is a C
   function, so the record is passed and returned as C passes and returns
   it; the C backend passed a pointer to it, and took the result through a
   hidden pointer the C function does not have. *)

MODULE Main;
IMPORT XC, IO, Fmt;
VAR p2 := XC.P2 {3, 4};  p4 := XC.P4 {5, 6};  z := XC.C2 {3.0D0, 4.0D0};
    q := XC.Q4 {1, 2, 3, 4};  r2: XC.P2;  r4: XC.P4;  rz: XC.C2;  rq: XC.Q4;
BEGIN
  IO.Put (Fmt.Int (XC.sum2 (p2, 7)) & " " & Fmt.Int (XC.sum4 (7, p4)) & " "
          & Fmt.LongReal (XC.abs2 (z)) & " " & Fmt.Int (XC.sumq (q)) & "\n");
  r2 := XC.mk2 (8, 9);  r4 := XC.mk4 (10, 11);  rz := XC.mkc (1.5D0, 2.5D0);  rq := XC.mkq (20);
  IO.Put (Fmt.Int (r2.x) & "," & Fmt.Int (r2.y) & " " & Fmt.Int (r4.x) & "," & Fmt.Int (r4.y) & " "
          & Fmt.LongReal (rz.re) & "," & Fmt.LongReal (rz.im) & " "
          & Fmt.Int (rq.a) & "," & Fmt.Int (rq.b) & "," & Fmt.Int (rq.c) & "," & Fmt.Int (rq.d) & "\n");
END Main.
