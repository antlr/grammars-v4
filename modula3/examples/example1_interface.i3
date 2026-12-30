INTERFACE Stack;

TYPE
  T <: Public;
  Public = OBJECT
  METHODS
    push(x: INTEGER);
    pop(): INTEGER;
    isEmpty(): BOOLEAN;
  END;

EXCEPTION Empty;

PROCEDURE New(): T;

END Stack.
