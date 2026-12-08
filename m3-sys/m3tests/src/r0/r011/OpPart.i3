(* A partial revelation that the full one in Op.m3 contradicts.  No unit
   sees both, and the linker does not compare them, so only the runtime's
   startup check of each unit's partial revelations finds it. *)
INTERFACE OpPart;
IMPORT Op;
TYPE S = OBJECT x: INTEGER END;
REVEAL Op.T <: S;
END OpPart.
