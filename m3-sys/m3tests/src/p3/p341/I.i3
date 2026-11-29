INTERFACE I;

IMPORT Rd;

(* A concrete object type over an opaque supertype: its field offsets depend
   on Rd.T's size, which only libm3's link information gives ("magic"). *)
TYPE T = Rd.T OBJECT f: INTEGER END;

END I.
