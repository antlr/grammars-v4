# function definition with default argument values, classic S style
square <- function(x) x^2;
hypotenuse <- function(a, b = 0) {
    sqrt(a^2 + b^2)
};
result <- square(3) + hypotenuse(3, 4)
