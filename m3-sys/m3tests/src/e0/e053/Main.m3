MODULE Main;

(* A VAR or a READONLY actual less aligned than its type, in a packed field at
   an odd byte, directly and by a WITH alias *)

TYPE
  In = RECORD
    n: [0 .. 1000] := 7;
    k, l: BITS 8 FOR [0 .. 255] := 1;
  END;
  Out = RECORD
    a: BITS 8 FOR [0 .. 255] := 0;
    in: BITS 32 FOR In;
    b: BITS 24 FOR [0 .. 255] := 0;
  END;

PROCEDURE P (VAR n: [0 .. 1000]) =
  BEGIN
    INC (n);
  END P;

PROCEDURE Q (READONLY n: [0 .. 1000]) =
  BEGIN
    EVAL n;
  END Q;

VAR o: Out;
BEGIN
  P (o.in.n);
  Q (o.in.n);
  WITH n = o.in.n DO  P (n);  Q (n)  END;
END Main.
