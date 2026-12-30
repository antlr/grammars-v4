# labels, unconditional branch, and branch-if-substituted
:top
s/foo/bar/
t top
/x/b skip
s/x/y/
:skip
b
