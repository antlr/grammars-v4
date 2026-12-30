: ABS-VALUE ( n -- |n| )
  DUP 0 < IF
    NEGATE
  THEN ;

-5 ABS-VALUE .
