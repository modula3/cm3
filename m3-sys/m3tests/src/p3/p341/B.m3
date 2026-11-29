MODULE B;

IMPORT I;

PROCEDURE Go () =
  VAR t := NEW (I.T);
  BEGIN
    t.f := 1;   (* an offset that depends on Rd.T's layout *)
  END Go;

BEGIN
END B.
