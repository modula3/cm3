(* C functions of procs.c (p473) *)
INTERFACE Procs;

<*EXTERNAL o18_odd_add1*> PROCEDURE OddAdd1 (x: INTEGER): INTEGER;
(* at an odd address on x86 with gcc or clang *)

<*EXTERNAL o18_add2*> PROCEDURE Add2 (x: INTEGER): INTEGER;

END Procs.
