square <- function(x) x * x
add <- function(a, b = 1) a + b
greet <- function(name, ...) print(name)
result <- square(5)
sapply(1:10, square)
lapply(list(1, 2, 3), function(x) x + 1)
