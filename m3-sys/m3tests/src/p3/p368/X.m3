MODULE X;
REVEAL
  T = Public BRANDED "X.T" OBJECT
        z: INTEGER := 5;
      OVERRIDES
        get := Get;
        set := Set;
      END;
PROCEDURE Get (self: T): INTEGER = BEGIN RETURN self.z END Get;
PROCEDURE Set (self: T;  v: INTEGER) = BEGIN self.z := v END Set;
PROCEDURE New (): T = BEGIN RETURN NEW (T) END New;
BEGIN
END X.
