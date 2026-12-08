INTERFACE X;

(* An external procedure that takes a procedure, never called. *)
<*EXTERNAL qsort*>
PROCEDURE Sort (base: ADDRESS;  n, size: INTEGER;
                cmp: PROCEDURE (a, b: ADDRESS): INTEGER);

END X.
