! Exercises a counted LOOP with TO/BY and a nested LOOP, based on the
! structure confirmed in docs/rosettacode_100doors_clarion.md.
PROGRAM

MAP
END

MAX_DOOR_NUMBER     EQUATE(100)
Doors               BYTE,DIM(MAX_DOOR_NUMBER)
Pass                BYTE
DoorNumber          BYTE

    CODE

    Doors :=: FALSE

    LOOP Pass = 1 TO MAX_DOOR_NUMBER
        LOOP DoorNumber = Pass TO MAX_DOOR_NUMBER BY Pass
            Doors[DoorNumber] = CHOOSE(Doors[DoorNumber], FALSE, TRUE)
        END
    END

    RETURN
