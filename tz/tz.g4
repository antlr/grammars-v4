/*
BSD License

Grammar for the IANA Time Zone Database ("tz database" / "zoneinfo")
source file format, as consumed by the `zic` compiler. These are the
plain-text files (e.g. `africa`, `europe`, `northamerica`, `backward`)
that make up the tz database itself.

See tz/README.md for links to the authoritative specification.
*/

grammar tz;

tzFile
    : line* EOF
    ;

line
    : ruleLine
    | zoneLine
    | linkLine
    | leapLine
    | expiresLine
    | blankLine
    ;

ruleLine
    : RULE field+ NEWLINE?
    ;

zoneLine
    : ZONE field+ NEWLINE? zonePart*
    ;

zonePart
    : zoneContinuation
    | NEWLINE
    ;

zoneContinuation
    : field+ NEWLINE?
    ;

linkLine
    : LINK field+ NEWLINE?
    ;

leapLine
    : LEAP field+ NEWLINE?
    ;

expiresLine
    : EXPIRES field+ NEWLINE?
    ;

blankLine
    : NEWLINE
    ;

field
    : FIELD
    ;

RULE
    : 'Rule'
    ;

ZONE
    : 'Zone'
    ;

LINK
    : 'Link'
    ;

LEAP
    : 'Leap'
    ;

EXPIRES
    : 'Expires'
    ;

NEWLINE
    : [\r\n]+
    ;

WS
    : [ \t]+ -> skip
    ;

COMMENT
    : '#' ~[\r\n]* -> skip
    ;

FIELD
    : ~[ \t\r\n#]+
    ;
