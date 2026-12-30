program NestedProc;

function Factorial(N: Integer): Integer;

  function Helper(M: Integer; Acc: Integer): Integer;
  begin
    if M <= 1 then
      Helper := Acc
    else
      Helper := Helper(M - 1, Acc * M);
  end;

begin
  Factorial := Helper(N, 1);
end;

var
  Result1: Integer;

begin
  Result1 := Factorial(5);
  WriteLn(Result1);
end.
