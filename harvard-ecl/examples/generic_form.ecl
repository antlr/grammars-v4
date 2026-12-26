pick <- EXPR(a:ANY, b:ANY; ANY)
GENERIC(a:INT, b:REAL)
[c:INT] => a;
[c:INT] a LT b => b;
a => NOTHING
END;
