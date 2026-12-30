; This entire script exercises line comments and operator words.
REBOL [
    Title: "Comments and operators"
]

a: 10          ; a comment after a statement
b: 3

sum: a + b
difference: a - b
product: a * b
quotient: a / b

is-equal: a = b
is-less: a < b
is-less-or-equal: a <= b
is-greater: a > b
is-greater-or-equal: a >= b
is-not-equal: a <> b

; nested blocks and parens together
expr: (a + b) * (a - b)
nested: [1 [2 3] [4 [5 6]]]

print sum
print difference
print product
print quotient
print expr
print nested
