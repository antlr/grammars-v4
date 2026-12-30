-- Recursive-style definition using condition and composition together
-- (FP itself has no recursion operator here; this just names the base
-- and step cases as an ordinary conditional composition).
def fact = eq0 -> ~1; mul o [id, fact o sub1];
fact : 5;
