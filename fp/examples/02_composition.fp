-- Composition: apply tl, then hd.  (reads right to left, as in Backus's FP)
def second = hd o tl;
