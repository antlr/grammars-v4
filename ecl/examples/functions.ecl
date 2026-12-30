ValueDefinition := 15;
FirstFunction(INTEGER x = 5) := x + 5;

SecondDefinition := FirstFunction(ValueDefinition);
ThirdDefinition := FirstFunction();

SET OF INTEGER1 SetValues := [5, 10, 15, 20];
IsInSetFunction(SET OF INTEGER1 x = SetValues, y) := y IN x;

OUTPUT(IsInSetFunction([1, 2, 3, 4], 5));
OUTPUT(IsInSetFunction(, 5));

outputRow(BOOLEAN showA = FALSE, BOOLEAN showB = FALSE, STRING aValue = 'abc') :=
  OUTPUT(IF(showA, ' a=' + aValue, ''));

outputRow();
outputRow(TRUE);
outputRow(NAMED showB := TRUE);
outputRow(TRUE, NAMED aValue := 'Changed value');
