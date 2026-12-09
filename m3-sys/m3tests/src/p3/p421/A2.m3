MODULE A2;

(* Imports Y2 but not XF, so it does not see X.T's revelation: it can use
   Y2.S's offsets only through XF's link information. *)

IMPORT Y2;

PROCEDURE Go () =
  VAR s := NEW (Y2.S);
  BEGIN
    s.g := 1;   (* an offset that depends on X.T's layout, found through XF *)
  END Go;

BEGIN
END A2.
