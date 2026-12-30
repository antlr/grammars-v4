GENERIC INTERFACE Table(Key, Value);

TYPE
  T <: Public;
  Public = OBJECT
  METHODS
    put(k: Key.T; v: Value.T);
    get(k: Key.T): Value.T RAISES {NotFound};
  END;

EXCEPTION NotFound;

END Table.
