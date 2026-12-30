! Exercises IF / ELSIF / ELSE / END and the one-line IF ... THEN stmt. form.
PROGRAM

MAP
END

Score       LONG
Grade       STRING(1)

    CODE

    Score = 82

    IF Score >= 90
        Grade = 'A'
    ELSIF Score >= 80
        Grade = 'B'
    ELSIF Score >= 70
        Grade = 'C'
    ELSE
        Grade = 'F'
    END

    IF Score = 0 THEN RETURN.

    IF Grade = 'B'
        MESSAGE('Good job')
    END

    RETURN
