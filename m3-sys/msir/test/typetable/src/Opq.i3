INTERFACE Opq;
(* An opaque object type: its fields, and so the place of a subtype's
   fields in the object, are unknown outside Opq.m3. *)
TYPE T <: ROOT;
PROCEDURE New (a: INTEGER): T;
PROCEDURE Get (t: T): INTEGER;
END Opq.
