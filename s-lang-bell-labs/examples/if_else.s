# if / else as an expression
grade <- function(score) {
    if (score >= 90) {
        "A"
    } else if (score >= 80) {
        "B"
    } else {
        "C"
    }
};
letter <- grade(85)
