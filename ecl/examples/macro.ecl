DATASET CrossTab(File, X, Y) := MACRO
         TABLE(File, {X, Y, COUNT(GROUP)}, X, Y)
ENDMACRO;

OUTPUT(CrossTab(Person, person.per_st, Person.per_sex));

IsThere(OutFile, RecType, LeftFile, RightFile, LinkId, SetField) := MACRO
    RecType Trans(RecType L, RecType R) := TRANSFORM
         SELF.SetField := IF(NOT R.LinkId, 0, 1);
         SELF := L;
    END;
    OutFile := JOIN(LeftFile, RightFile, LEFT.LinkId = RIGHT.LinkId, Trans(LEFT, RIGHT));
ENDMACRO;

EXPORT Field_Population(infile, infield, compareval) := FUNCTIONMACRO
  c1 := COUNT(infile(infield = compareval));
  c2 := COUNT(infile);
  RETURN DATASET([{'Total Records', c2},
                  {'Population Pct', (INTEGER)(((c2 - c1) / c2) * 100.0)}],
                 {STRING15 valuetype, INTEGER val});
ENDMACRO;

ds1 := DATASET([{'M'}, {'M'}, {''}], {STRING1 Gender});

OUTPUT(Field_Population(ds1, Gender, ''));

AddOne(num) := FUNCTIONMACRO
  LOCAL numPlus := num + 1;
  RETURN numPlus;
ENDMACRO;

AddOne(5);
