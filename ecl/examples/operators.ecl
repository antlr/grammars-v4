isCurrentRevolv := trades.trd_type = 'R' AND
          (trades.trd_rate = '0' OR trades.trd_rate = '1');

ABCset := ['A', 'B', 'C'];
IsABCStatus := Person.Status IN ABCset;

x := SET(SomeFile(Letter > 'C'), Letter);
y := 'A' IN x;
z := 'D' IN x;

CodeColorDCT := DICTIONARY(ColorCodes, {Code => Color});
OUTPUT(6 IN CodeColorDCT);

BOOLEAN XOR(BOOLEAN cond1, BOOLEAN cond2) :=
          (cond1 OR cond2) AND NOT (cond1 AND cond2);

a := 1 + 2 * 3 - 4 / 2;
b := 7 % 2;
c := 7 DIV 2;
d := a <=> b;
e := a <> b;
f := a != b;
g := 5 BETWEEN 1 AND 10;
h := ~TRUE;
i := 3 & 5;
j := 3 | 5;
k := 3 ^ 5;
l := 1 << 2;
m := 8 >> 2;

ds_1 := (+)(ds1, ds2);
