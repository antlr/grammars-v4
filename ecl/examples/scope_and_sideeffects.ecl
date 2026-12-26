ds := DATASET([1], {INTEGER SomeValue});

INTEGER SomeValue := 10;

myModule2(INTEGER SomeValue) := MODULE

  EXPORT anotherFunction(INTEGER SomeValue) := FUNCTION
    tbl := TABLE(ds, {SUM(GROUP, someValue),
                      SUM(GROUP, ^.someValue),
                      SUM(GROUP, ^^.someValue),
                      SUM(GROUP, ^^^.someValue),
                 0});
    RETURN tbl;
  END;

  EXPORT result := anotherFunction(84);
END;

OUTPUT(myModule2(42).result);

EXPORT customerNames := MODULE
  EXPORT Layout := RECORD
     STRING20 surname;
     STRING10 forename;
     INTEGER2 age := 25;
  END;
  Act := OUTPUT('customer file used by user <x>');
  EXPORT File := WHEN(DATASET([{'x', 'y', 22}], Layout), Act);
END;

BOOLEAN doIt := TRUE : STORED('doIt');
IF(doIt, OUTPUT(customerNames.File));
