! Exercises the INCLUDE(...),ONCE directive, following the shape confirmed
! in docs/github_clarionclasses_readme_excerpt.md.
PROGRAM

INCLUDE('ConsoleSupport.inc'),ONCE

MAP
END

Console     ConsoleSupport

    CODE

    IF Console.Init()
        RETURN
    END

    RETURN
