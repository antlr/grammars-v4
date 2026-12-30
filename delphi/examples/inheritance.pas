unit Inheritance;

interface

type
  TAnimal = class
  protected
    FName: string;
  public
    constructor Create(const AName: string);
    function Speak: string; virtual;
  end;

  TDog = class(TAnimal)
  public
    function Speak: string; override;
  end;

  TCat = class(TAnimal)
  public
    function Speak: string; override;
  end;

implementation

constructor TAnimal.Create(const AName: string);
begin
  FName := AName;
end;

function TAnimal.Speak: string;
begin
  Result := 'generic sound';
end;

function TDog.Speak: string;
begin
  Result := inherited Speak + ' plus Woof';
end;

function TCat.Speak: string;
begin
  Result := 'Meow';
end;

end.
