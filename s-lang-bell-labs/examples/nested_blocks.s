# nested { } blocks combining several language features together
process <- function(data) {
    total <- 0;
    i <- 1;
    while (i <= length(data)) {
        item <- data[[i]];
        if (item < 0) {
            i <- i + 1;
            next
        };
        total <- total + item;
        i <- i + 1
    };
    total
};
numbers <- c(1, -2, 3, -4, 5);
answer <- process(numbers)
