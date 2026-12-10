(* A fixed array and a set wider than a word passed by VALUE to C
   functions, through EXTERNAL procedures.  C takes an array as a pointer
   to its first element, and has no sets, so they are passed by address,
   as Modula-3 passes them.  #1551 passed every structured VALUE parameter
   of an EXTERNAL procedure by value, as C passes a record (#1539), and
   the C function took the array's elements as a pointer.  A record that
   holds an array is still passed by value, and one C function bound both
   with a VALUE and with a READONLY array compiles. *)

MODULE Main;
IMPORT XC, IO, Fmt;
VAR a := XC.A4 {1, 2, 3, 4};  s := XC.S {1, 3, 65};
BEGIN
  IO.Put (Fmt.Int (XC.suma (a)) & " " & Fmt.Int (XC.sumaro (a)) & " "
          & Fmt.Int (XC.sumas (XC.A4S {a})) & " " & Fmt.Int (XC.sumset (s))
          & "\n");
END Main.
