INTERFACE Y2;

IMPORT X, XF;

(* The same over X.T, in an interface that imports XF and so sees X.T's
   revelation. *)
TYPE S = X.T OBJECT g: INTEGER END;

END Y2.
