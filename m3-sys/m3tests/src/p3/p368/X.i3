INTERFACE X;
TYPE
  T <: Public;
  Public = OBJECT METHODS get (): INTEGER;  set (v: INTEGER) END;
PROCEDURE New (): T;
END X.
