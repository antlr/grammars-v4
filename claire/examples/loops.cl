// for and while loops used as statements inside a parenthesized fragment.
(
    for i in list(1, 2, 3, 4, 5) (print(i))
)

(
    let total:integer := 0 in
    (
        while total < 10 (total := total + 1)
    )
)

(
    until done? (print("looping"))
)
