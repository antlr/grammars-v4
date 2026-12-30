! Exercises LOOP WHILE, LOOP UNTIL, bare LOOP with BREAK/CYCLE.
PROGRAM

MAP
END

Counter     LONG
Limit       LONG

    CODE

    Counter = 0
    Limit = 10

    LOOP WHILE Counter < Limit
        Counter = Counter + 1
        IF Counter = 5
            CYCLE
        END
    END

    LOOP UNTIL Counter >= Limit + 5
        Counter = Counter + 1
    END

    LOOP
        Counter = Counter - 1
        IF Counter <= 0
            BREAK
        END
    END

    RETURN
