apply <- EXPR(f:ROUTINE UNEVAL, args:ANY LISTED; ANY)(f(args));
makelist <- EXPR(n:INT SHARED; ANY)
BEGIN
DECL i: INT;
i <- n
END;
counter <- EXPR(start:INT LIKE; INT)(start + 1);
