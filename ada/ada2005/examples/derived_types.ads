package derived_types is

   type Base_Int is range 1 .. 100;

   subtype Small_Int is Base_Int range 1 .. 10;

   type Derived_Int is new Base_Int;

   type Counter is private;

private

   type Counter is new Base_Int;

end derived_types;
