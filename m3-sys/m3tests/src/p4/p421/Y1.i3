INTERFACE Y1;

IMPORT X;

(* A concrete object type over the opaque X.T: its field offsets depend on
   X.T's size.  Y1 does not see X.T's revelation. *)
TYPE S = X.T OBJECT f: INTEGER END;

END Y1.
