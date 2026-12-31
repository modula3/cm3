(* Records with padding passed to and returned from C by value, through
   <*EXTERNAL*> procedures.  The C backend wrote the padding the C compiler
   inserts anyway as members of the struct, which are data: SysV x86-64
   then passes {double; float} with its second eightbyte in an integer
   register, not an SSE one, and the C function reads garbage.  A float
   before padding (FD), a nested record (N) and a CHAR before padding (CD)
   likewise. *)

MODULE Main;
IMPORT XC, IO, Fmt;

PROCEDURE C (x: LONGREAL): TEXT =
  BEGIN
    RETURN Fmt.Int (ROUND (x * 100.0D0));
  END C;

VAR
  a := XC.DF {1.5D0, 2.25};  b := XC.FD {3.5, 4.25D0};
  n := XC.N {XC.DF {5.5D0, 6.25}};  c := XC.CD {'A', 7.5D0};
  ra: XC.DF;  rb: XC.FD;  rn: XC.N;  rc: XC.CD;
BEGIN
  IO.Put (Fmt.Int (ROUND (XC.sum (a, b, n, c))) & "\n");
  ra := XC.mkdf (2.5D0);  rb := XC.mkfd (3.0D0);
  rn := XC.mkn (4.0D0);  rc := XC.mkcd (5.0D0);
  IO.Put (C (ra.d) & "," & C (FLOAT (ra.f, LONGREAL)) & " "
          & C (FLOAT (rb.f, LONGREAL)) & "," & C (rb.d) & " "
          & C (rn.a.d) & "," & C (FLOAT (rn.a.f, LONGREAL)) & " "
          & Fmt.Char (rc.c) & "," & C (rc.d) & "\n");
END Main.
