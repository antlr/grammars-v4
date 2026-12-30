MODULE Opaque;

IMPORT Stack;

TYPE
  RefArray = REF ARRAY OF INTEGER;

REVEAL
  Stack.T <: Stack.Public BRANDED OBJECT
    data: RefArray;
    top: INTEGER := 0;
  END;

PROCEDURE New(): Stack.T =
  VAR
    s: Stack.T;
    a: RefArray;
  BEGIN
    a := NEW(RefArray, 16);
    s := NEW(Stack.T, data := a, top := 0);
    RETURN s;
  END New;

END Opaque.
