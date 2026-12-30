program ExceptionDemo;

uses
  SysUtils;

var
  X, Y, Z: Integer;

procedure DoDivide(A, B: Integer);
begin
  try
    Z := A div B;
    WriteLn(Z);
  except
    on E: EDivByZero do
      WriteLn('Division by zero: ', E.Message);
    on E: Exception do
      WriteLn('Other error: ', E.Message);
  end;
end;

begin
  X := 10;
  Y := 0;
  try
    DoDivide(X, Y);
  finally
    WriteLn('Done');
  end;
  try
    raise Exception.Create('custom error');
  except
    on E: Exception do
      WriteLn(E.Message);
  end;
end.
