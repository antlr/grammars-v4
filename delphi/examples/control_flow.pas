program ControlFlow;

var
  I, Total: Integer;
  Flag: Boolean;

begin
  Total := 0;
  for I := 1 to 10 do
  begin
    if I mod 2 = 0 then
      Total := Total + I
    else
      Total := Total - I;
  end;

  I := 0;
  while I < 5 do
  begin
    Total := Total + I;
    I := I + 1;
  end;

  repeat
    Total := Total - 1;
  until Total <= 0;

  case I of
    0: WriteLn('zero');
    1, 2, 3: WriteLn('small');
    4..9: WriteLn('medium');
  else
    WriteLn('large');
  end;

  Flag := (Total > 0) and (I < 100) or not Flag;
end.
