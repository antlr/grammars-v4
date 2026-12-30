/ ":" at top level is already a global assignment; "::" inside a lambda
/ escapes to the enclosing/global scope instead of assigning a local.
f:{a::x+1;a}
f 10
