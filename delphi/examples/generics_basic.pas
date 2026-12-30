unit GenericsBasic;

interface

type
  TGenericList<T> = class
  private
    FItems: array of T;
    FCount: Integer;
  public
    constructor Create;
    procedure Add(const Item: T);
    function Get(Index: Integer): T;
    property Count: Integer read FCount;
  end;

implementation

constructor TGenericList<T>.Create;
begin
  FCount := 0;
end;

procedure TGenericList<T>.Add(const Item: T);
begin
  FCount := FCount + 1;
end;

function TGenericList<T>.Get(Index: Integer): T;
begin
  Result := FItems[Index];
end;

end.
