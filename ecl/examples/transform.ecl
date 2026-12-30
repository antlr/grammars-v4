MyLayout := RECORD
  UNSIGNED Num;
  STRING Number;
END;

FirstRecSet := DATASET([{1, 'ONE'}, {2, 'Two'}], MyLayout);
SecondRecSet := DATASET([{5, 'FIVE'}, {6, 'SIX'}], MyLayout);

MyLayout DoubleIt(MyLayout L) := TRANSFORM
  SELF.Num := L.Num * 2;
  SELF := L;
END;

Doubled := PROJECT(FirstRecSet, DoubleIt(LEFT));

OUTPUT(Doubled);

WholeRecSet := FirstRecSet + SecondRecSet;
ResultSet := WholeRecSet - SecondRecSet;

OUTPUT(WholeRecSet);
OUTPUT(ResultSet);

RecType Trans(RecType L, RecType R) := TRANSFORM
     SELF.SetField := IF(NOT R.LinkId, 0, 1);
     SELF := L;
END;
