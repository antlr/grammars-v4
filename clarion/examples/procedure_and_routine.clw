! Exercises PROCEDURE/FUNCTION declarations with their own DATA and CODE
! sections, plus a nested ROUTINE, following the GitHub ClarionClasses
! README shape (see docs/github_clarionclasses_readme_excerpt.md).
PROGRAM

MAP
    AddTwo(LONG,LONG),LONG
END

Result      LONG

    CODE

    Result = AddTwo(2, 3)
    MESSAGE(FORMAT(Result, @N4))

    RETURN

AddTwo PROCEDURE(LONG Param1, LONG Param2)
Sum     LONG

    CODE

    DO ComputeSum
    RETURN Sum

ComputeSum ROUTINE
    CODE
    Sum = Param1 + Param2
