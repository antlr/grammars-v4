unit InterfaceBasic;

interface

type
  IShape = interface
    ['{12345678-1234-1234-1234-123456789ABC}']
    function Area: Double;
    procedure Draw;
  end;

  TCircle = class(TObject, IShape)
  private
    FRadius: Double;
  public
    constructor Create(Radius: Double);
    function Area: Double;
    procedure Draw;
  end;

implementation

constructor TCircle.Create(Radius: Double);
begin
  FRadius := Radius;
end;

function TCircle.Area: Double;
begin
  Result := 3.14159 * FRadius * FRadius;
end;

procedure TCircle.Draw;
begin
  WriteLn('Drawing circle');
end;

end.
