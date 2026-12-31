MODULE A1;

(* Compiled before XF, so XF's link information is not there yet: the
   builder compiles A1 without S's offsets, notes A1's wish for X.T's layout,
   and compiles A1 again once XF gives it. *)

IMPORT Y1;

PROCEDURE Go () =
  VAR s := NEW (Y1.S);
  BEGIN
    s.f := 1;   (* an offset that depends on X.T's layout, found through XF *)
  END Go;

BEGIN
END A1.
