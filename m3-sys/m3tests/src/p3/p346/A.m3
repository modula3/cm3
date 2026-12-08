MODULE A;
REVEAL Id = Pub BRANDED OBJECT h1, h2: INTEGER OVERRIDES toText := ToText END;
PROCEDURE ToText (<*UNUSED*> id: Id): TEXT = BEGIN RETURN "id" END ToText;
PROCEDURE Make (c: Creator; n: INTEGER): Id =
  VAR id := c.new (n);
  BEGIN id.h1 := 100; id.h2 := 200; RETURN id END Make;
PROCEDURE Hidden (id: Id): INTEGER = BEGIN RETURN id.h1 * 1000 + id.h2 END Hidden;
BEGIN END A.
