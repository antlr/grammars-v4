package rec_disc is

    type Shape_Kind is (Circle, Square);

    type Shape (Kind : Shape_Kind) is
        record
            case Kind is
                when Circle =>
                    Radius : Integer;
                when Square =>
                    Side : Integer;
            end case;
        end record;

end rec_disc;
