\ BEGIN ... WHILE ... REPEAT loop
: SUM-TO ( n -- sum )
  0 SWAP
  BEGIN
    DUP 0 >
  WHILE
    DUP ROT + SWAP
    1 -
  REPEAT
  DROP ;

10 SUM-TO .
