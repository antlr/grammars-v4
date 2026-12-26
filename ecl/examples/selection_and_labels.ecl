BEGIN
DECL s:INT;
kitchen.fuse.amps <- central.control[2].blown;
switch <- NOT switch IE 'Flip switch';
s <- 0;
loop: s <- s + 1;
GOTO loop
END;
