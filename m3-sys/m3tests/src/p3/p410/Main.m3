(* An empty enumeration, {}: a type with no values.  The C backend stopped
   on one (#1039): the front end gave it the largest representation, its
   maximum -1 compared as a word, and M3C asserted that an enumeration has
   8, 16 or 32 bits and at least one element. *)

MODULE Main;
IMPORT IO, Fmt;

TYPE
  E = {};
  S = SET OF E;
  R = RECORD a: INTEGER;  r: REF E;  s: S;  b: CHAR END;

VAR
  p: REF E;
  s := S {};
  r := R {a := 1, r := NIL, s := S {}, b := 'x'};

BEGIN
  (* NEW (REF E) and NUMBER (E) are errors: E has no values. *)
  IO.Put (Fmt.Int (BITSIZE (E)) & " " & Fmt.Bool (s = S {}) & " "
          & Fmt.Bool (p = NIL) & " " & Fmt.Bool (r.r = NIL) & " "
          & Fmt.Bool (r.s = S {}) & " " & Fmt.Int (r.a) & " "
          & Fmt.Char (r.b) & "\n");
END Main.
