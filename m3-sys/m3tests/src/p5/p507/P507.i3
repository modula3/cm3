INTERFACE P507;
IMPORT Ctypes;

<*EXTERNAL p507_sum*>
PROCEDURE Sum (f: PROCEDURE (i: Ctypes.int): Ctypes.int;
               a, b, c, n: Ctypes.int): Ctypes.int;
(* The sum of f (i) + a + 2 * b + 3 * c for i in [0 .. n-1]. *)

END P507.
