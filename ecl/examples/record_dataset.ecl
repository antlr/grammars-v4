MyRec := {STRING1 Letter};

SomeFile := DATASET([{'A'}, {'B'}, {'C'}, {'D'}, {'E'}], MyRec);

FilteredDS(DATASET(MyRec) ds) := ds(Letter NOT IN ['A', 'C', 'E']);

OUTPUT(FilteredDS(SomeFile));

namesRecord := RECORD
  STRING20 surname;
  STRING10 forename;
  INTEGER2 age := 25;
END;

namesTable := DATASET([{'Halligan', 'Kevin', 31},
                       {'Halligan', 'Liz', 30},
                       {'Salter', 'Abi', 10}], namesRecord);

OUTPUT(namesTable);

R1 := {STRING1 F1, STRING1 F2, STRING1 F3, STRING1 F4, STRING1 F5};
R2 := {STRING1 F4, STRING1 F5, STRING1 F6};
R3 := {R1 AND R2};
R4 := {R1 OR R2};
R5 := {R1 AND NOT R2};
R6 := {R1 AND NOT F1};
R7 := {R1 AND NOT [F1, F2]};

rec := RECORD
  STRING10 color;
  UNSIGNED1 code;
  STRING10 name;
END;

Ds := DATASET([{'Black', 0, 'Fred'},
               {'Brown', 1, 'Seth'},
               {'Red', 2, 'Sue'},
               {'White', 3, 'Jo'}], rec);

DsDCT := DICTIONARY(DS, {color => DS});
