\ BEGIN ... AGAIN infinite loop guarded by an inner conditional EXIT
: FIRST-OVER-100 ( -- )
  1
  BEGIN
    DUP DUP * 100 > IF
      DUP .
      EXIT
    THEN
    1 +
  AGAIN ;

FIRST-OVER-100

\ An IMMEDIATE word definition
: [COMPILE-TIME-HELPER] ( -- ) ." compile time" ; IMMEDIATE
