! This whole-line comment, and the trailing ones below, start with '!'.
PROGRAM          ! program module

MAP              ! empty procedure map
END

Counter     LONG ! a plain counter

    CODE

    Counter = 0  ! initialise
    LOOP Counter = 1 TO 3  ! three iterations
        ! body intentionally does nothing but increment
        Counter = Counter + 1
    END

    RETURN       ! back to the OS/caller
