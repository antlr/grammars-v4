# Source: Rosetta Code, "100 doors" task, Clarion section

Fetched from https://rosettacode.org/wiki/100_doors (section `==Clarion==`,
via the MediaWiki raw wikitext) on 2026-12-29. Rosetta Code publishes all
content under GFDL/CC-BY-SA with free, unauthenticated access, and this
code block is directly readable (not a login-walled preview) and
attributed to the page's own edit history.

This is one of the few freely-readable, verifiable, syntactically complete
Clarion program listings found while researching this grammar. It exercises
`PROGRAM`/`MAP`/`END`, an `EQUATE`, a `DIM`-declared array, `BYTE`/`CSTRING`
data declarations, a `WINDOW` structure with nested controls, the `CODE`
section, nested counted `LOOP ... END` structures with a `BY` step and a
`TO` range, the `:=:` "swap"/deep-assignment operator, `=` used as plain
assignment, `CHOOSE()`, `FORMAT()`, string concatenation with `&`, and the
`OPEN`/`ACCEPT`/`CLOSE`/`RETURN` window-handling idiom.

```clarion
    program

    map
    end

MAX_DOOR_NUMBER         equate(100)
CRLF                    equate('<13,10>')

Doors                   byte,dim(MAX_DOOR_NUMBER)
Pass                    byte
DoorNumber              byte
DisplayString           cstring(2000)

ResultWindow            window('Result'),at(,,133,291),center,double,auto
                            prompt('Door states:'),at(8,4),use(?PromptTitle)
                            text,at(8,16,116,266),use(DisplayString),boxed,vscroll,font('Courier New',,,,CHARSET:ANSI),readonly
                        end

    code

    Doors :=: false
    loop Pass = 1 to MAX_DOOR_NUMBER
        loop DoorNumber = Pass to MAX_DOOR_NUMBER by Pass
            Doors[DoorNumber] = choose(Doors[DoorNumber], false, true)
        end
    end

    clear(DisplayString)
    loop DoorNumber = 1 to MAX_DOOR_NUMBER
        DisplayString = DisplayString & format(DoorNumber, @n3) & ' is ' & choose(Doors[DoorNumber], 'opened', 'closed') & CRLF
    end
    open(ResultWindow)
    accept
    end
    close(ResultWindow)

    return
```
