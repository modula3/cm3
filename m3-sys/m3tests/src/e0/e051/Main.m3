MODULE Main;
(* A set whose domain is erroneous: undefined, recursive or not ordinal
   (issue 1830).  Each error is reported once, and the compiler goes on. *)

TYPE
  E = {x, y, z};
  R = SET OF R;

CONST
  Undefined = SET OF Missing {E.x, E.y};
  Range     = SET OF Missing {E.x .. E.z};
  Mixed     = SET OF Missing {1, 1.0, "a"};
  Real      = SET OF REAL {1.0};

VAR
  s: SET OF Missing;
  r: R;
  b: BOOLEAN;

BEGIN
  b := E.x IN Undefined;
  b := E.y IN Range;
  b := 1 IN Mixed;
  b := 1.0 IN Real;
  b := E.x IN s;
  b := r = r;
  s := s + SET OF Missing {E.z};
END Main.
