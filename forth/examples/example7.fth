\ BEGIN ... UNTIL loop
: COUNTDOWN ( n -- )
  BEGIN
    DUP .
    1 -
    DUP 0 =
  UNTIL
  DROP ;

5 COUNTDOWN
