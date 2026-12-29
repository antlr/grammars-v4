\ String printing with ." and .(
: GREET ( -- )
  ." Hello, Forth world!" CR ;

.( this prints immediately at compile time )
GREET
