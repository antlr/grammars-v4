package body ctrl is

    procedure Process (A : Int_Array) is
        Total : Integer := 0;
        I : Integer := 1;
    begin
        for J in 1 .. 10 loop
            Total := Total + A (J);
        end loop;

        while I <= 10 loop
            I := I + 1;
        end loop;

        loop
            exit when I = 0;
            I := I - 1;
        end loop;

        case Total is
            when 0 =>
                null;
            when others =>
                null;
        end case;
    end Process;

end ctrl;
