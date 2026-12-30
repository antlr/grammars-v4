BEGIN
DECL a, b, c: INT;
DECL ok: BOOL;
a <- 2 + 3 * 4;
b <- (a - 1) / 2;
c <- a :: INT;
ok <- a GT b AND b LT c OR NOT ok;
ok <- a = b
END;
