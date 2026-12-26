MyFirstDefinition := 5; //defined as 5
MySecondDefinition := MyFirstDefinition + 5; //this is 10

IsBoolTrue := TRUE;
IsOldPerson := Person.Age >= 65;

ValueTrue := 1;
OldAgeSum := SUM(Person(Person.Age >= 65), Person.Age);

SetInts := [1, 2, 3, 4, 5];
SetReals := [1.5, 2.0, 3.3, 4.2, 5.0];
SetStatusCodes := ['A', 'B', 'C', 'D', 'E'];

SetExp := [1, 2 + 3, 45, SomeIntegerDefinition, 7 * 3];

MySet := [5, 4, 3, 2, 1];
ReverseNum := MySet[2];

MyString := 'ABCDE';
MySubString1 := MyString[2..4];
MySubString2 := MyString[..4];
MySubString3 := MyString[2..];

FloridaPersons := Person(Person.per_st = 'FL');
OldFloridaPersons := FloridaPersons(Person.Age >= 65);
