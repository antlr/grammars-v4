// if/then/else used as an expression inside a function body.
abs_value(x:integer) : integer ->
    if x < 0 (0 - x) else x

sign(x:integer) : integer ->
    if x > 0 1
    else if x < 0 (0 - 1)
    else 0
