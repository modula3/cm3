INTERFACE X;

(* An exception whose argument goes by reference: RAISE copies it to a
   heap box of type REF R.  This interface owns that type's cell, so the
   module that raises E reaches the cell through a type link. *)

TYPE R = RECORD k: INTEGER;  v: LONGREAL END;

EXCEPTION E (R);

PROCEDURE A (k: INTEGER) RAISES {E};
PROCEDURE B (x: LONGREAL;  k: INTEGER) RAISES {E};
PROCEDURE C (READONLY a: ARRAY OF INTEGER) RAISES {E};

END X.
