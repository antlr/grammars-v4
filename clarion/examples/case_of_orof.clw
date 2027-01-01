! Exercises CASE / OF / OROF / ELSE / END.
PROGRAM

MAP
END

DayNumber   BYTE
DayKind     STRING(9)

    CODE

    DayNumber = 6

    CASE DayNumber
    OF 1
    OROF 2
    OROF 3
    OROF 4
    OROF 5
        DayKind = 'Weekday'
    OF 6
    OROF 7
        DayKind = 'Weekend'
    ELSE
        DayKind = 'Unknown'
    END

    RETURN
