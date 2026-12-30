! Exercises PROGRAM / MAP / MODULE / END structure with nested prototypes.
PROGRAM

MAP
    MODULE('UTIL.CLW')
        StrTrim(STRING),STRING
        StrPad(STRING,LONG),STRING
    END
    MODULE('MATH.CLW')
        AddTwo(LONG,LONG),LONG
    END
    MainRoutine()
END

Total       LONG

    CODE

    Total = AddTwo(1, 2)
    MESSAGE(StrTrim('  hi  '))

    RETURN
