package ctrl is

    type Int_Array is array (1 .. 10) of Integer;

    type Point is
        record
            X : Integer;
            Y : Integer;
        end record;

    procedure Process (A : Int_Array);

end ctrl;
