// case dispatch on the dynamic type of an expression, and a try/catch block.
(
    case shape (
        square (print("a square"))
        circle (print("a circle"))
    )
)

(
    try (risky_operation()) catch error (print("caught an error"))
)
