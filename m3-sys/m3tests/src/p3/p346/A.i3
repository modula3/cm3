INTERFACE A;
TYPE Pub = OBJECT METHODS toText (): TEXT END;
     Id <: Pub;
     Creator = OBJECT METHODS new (n: INTEGER): Id END;
PROCEDURE Hidden (id: Id): INTEGER;
PROCEDURE Make (c: Creator; n: INTEGER): Id;
END A.
