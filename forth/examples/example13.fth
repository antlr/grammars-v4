\ Nested control structures, LEAVE, and EXIT
: FIND-FIRST-EVEN ( n -- )
  0 DO
    I 2 MOD 0 = IF
      I .
      LEAVE
    THEN
  LOOP ;

20 FIND-FIRST-EVEN

: SAFE-DIV ( a b -- a/b )
  DUP 0 = IF
    DROP DROP 0
    EXIT
  THEN
  / ;

10 2 SAFE-DIV .
10 0 SAFE-DIV .
