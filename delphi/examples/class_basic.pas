unit ClassBasic;

interface

type
  TPoint = class
  private
    FX: Integer;
    FY: Integer;
    procedure SetX(Value: Integer);
  protected
    FTag: Integer;
  public
    constructor Create(X, Y: Integer);
    destructor Destroy; override;
    function Distance(Other: TPoint): Double;
    property X: Integer read FX write SetX;
    property Y: Integer read FY write FY;
  published
    property Tag: Integer read FTag write FTag default 0;
  end;

implementation

constructor TPoint.Create(X, Y: Integer);
begin
  inherited Create;
  FX := X;
  FY := Y;
end;

destructor TPoint.Destroy;
begin
  inherited Destroy;
end;

procedure TPoint.SetX(Value: Integer);
begin
  FX := Value;
end;

function TPoint.Distance(Other: TPoint): Double;
begin
  Result := 0.0;
end;

end.
