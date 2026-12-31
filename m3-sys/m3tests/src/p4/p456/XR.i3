INTERFACE XR;

(* C side of p456. *)

<*EXTERNAL XR_Hold*>
PROCEDURE Hold (where: ADDRESS;  p: PROCEDURE ()): ADDRESS;
(* Load the pointer at "where" into a callee-saved register (x19 on ARM64,
   rbx on x86_64), call "p", and return the register's value.  Elsewhere
   just call "p" and return the pointer at "where". *)

<*EXTERNAL XR_Scrub*>
PROCEDURE Scrub ();
(* Clear 32 KB of the stack below the caller's frame, so that no dead
   slot there still refers to an object. *)

END XR.
