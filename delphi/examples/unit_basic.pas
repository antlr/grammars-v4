unit UnitBasic;

interface

uses
  SysUtils, Classes;

const
  MaxItems = 100;

type
  TIntArray = array[0..9] of Integer;

function Add(A, B: Integer): Integer;

implementation

function Add(A, B: Integer): Integer;
begin
  Result := A + B;
end;

end.
