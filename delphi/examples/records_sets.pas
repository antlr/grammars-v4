program RecordsAndSets;

type
  TColor = (clRed, clGreen, clBlue);
  TColorSet = set of TColor;

  TPerson = record
    Name: string;
    Age: Integer;
    Active: Boolean;
  end;

var
  P: TPerson;
  Colors: TColorSet;
  Arr: array[1..5] of Integer;
  I: Integer;

begin
  P.Name := 'Alice';
  P.Age := 30;
  P.Active := True;

  Colors := [clRed, clBlue];

  if clRed in Colors then
    WriteLn('has red');

  for I := 1 to 5 do
    Arr[I] := I * I;

  with P do
  begin
    Age := Age + 1;
  end;
end.
