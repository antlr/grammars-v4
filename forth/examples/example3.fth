: MAX2 ( a b -- max )
  2DUP < IF
    SWAP
  ELSE
    DROP
  THEN ;

3 7 MAX2 .
