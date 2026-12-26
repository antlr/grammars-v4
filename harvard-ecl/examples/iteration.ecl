BEGIN
DECL s:INT;
s <- 0;
FOR i FROM 1 BY 1 TO n DO s <- s + i;
FOR i TO n TILL f(x) DO x <- g(i,x);
FOR i TO n WHILE h(x) DO x <- g(i,x);
TO 5 DO x <- x + 1
END;
