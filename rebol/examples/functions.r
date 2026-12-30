REBOL [
    Title: "Function definitions"
]

square: func [n] [
    n * n
]

add-three: function [a b c] [
    a + b + c
]

result1: square 5
result2: add-three 1 2 3

print result1
print result2
