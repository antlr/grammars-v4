myModule(INTEGER SomeValue) := MODULE

  EXPORT anotherFunction(INTEGER SomeValue) := FUNCTION
    tbl := TABLE(ds, {SUM(GROUP, someValue), 0});
    RETURN tbl;
  END;

  EXPORT result := anotherFunction(84);
END;

OUTPUT(myModule(42).result);

MyMod := MODULE
  SHARED x := 88;
  y := 42;
  EXPORT InMod := MODULE
     EXPORT Val1 := x + 10;
     EXPORT Val2 := y + 10;
  END;
END;

OUTPUT(MyMod.InMod.Val1);
OUTPUT(MyMod.InMod.Val2);

STRING73 CleanPerson73(STRING inputName) := FUNCTION
  suffix := [' 0', ' 1', ' J', ' JR'];
  InWords := Std.Str.CleanSpaces(inputName);
  HasSuffix := InWords[LENGTH(TRIM(InWords)) - 1 ..] IN suffix;
  STRING5 title := InWords[1..1];
  RETURN title + InWords + name_score;
END;
