MODULE Main;
(* Declarations that are recursive: the type of each variable depends on the
   variable itself (2.4.8).  See p497 for the ones that are not. *)

CONST
  Size = BYTESIZE (x);
VAR
  x := ARRAY [0 .. Size] OF CHAR {'a', ..};
  p := q;
  q := p;
  s := s;

BEGIN
END Main.
