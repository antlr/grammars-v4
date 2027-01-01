! Exercises a nested WINDOW structure declaration with positional
! (comma-separated, some omitted) attributes and an ACCEPT event loop,
! following docs/rosettacode_100doors_clarion.md.
PROGRAM

MAP
END

CRLF            EQUATE('<13,10>')
DisplayString   CSTRING(2000)

ResultWindow    WINDOW('Result'),AT(,,133,291),CENTER,DOUBLE,AUTO
                    PROMPT('Door states:'),AT(8,4),USE(?PromptTitle)
                    TEXT,AT(8,16,116,266),USE(DisplayString),BOXED,VSCROLL,READONLY
                END

    CODE

    DisplayString = 'All doors closed.' & CRLF
    OPEN(ResultWindow)
    ACCEPT
    END
    CLOSE(ResultWindow)

    RETURN
