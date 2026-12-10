(* The 'U' of a Unicode escape is case-insensitive, as the language
   reference says, in wide character and wide text literals alike.  The
   scanner used to accept only the capital, so \u was a static error. *)

MODULE Main;

IMPORT IO, Fmt, Text;

CONST
  a = W'\U000101';
  b = W'\u000101';
  c = W'\u0000E9';
  d = W'\U0000e9';
  t = W"x\u00FFFDy";
  u = W"x\U00fffdy";

PROCEDURE Show (name: TEXT;  ch: WIDECHAR) =
  BEGIN
    IO.Put (name & " " & Fmt.Int (ORD (ch)) & "\n");
  END Show;

BEGIN
  Show ("a", a);
  Show ("b", b);
  Show ("c", c);
  Show ("d", d);
  IO.Put ("a = b " & Fmt.Bool (a = b) & "\n");
  IO.Put ("t = u " & Fmt.Bool (Text.Equal (t, u)) & "\n");
  IO.Put ("length " & Fmt.Int (Text.Length (t)) & "\n");
  Show ("t[1]", Text.GetWideChar (t, 1));
END Main.
