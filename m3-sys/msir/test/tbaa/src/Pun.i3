INTERFACE Pun;

(* 2: pa and pb are one record seen as two types (O25). *)
PROCEDURE Run (): INTEGER;

(* FALSE: one array's elements are seen as two reference types (O25). *)
PROCEDURE Elts (): BOOLEAN;

END Pun.
