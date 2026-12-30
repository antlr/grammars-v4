# for loop over a vector built with c(), using break and next
values <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
total <- 0;
for (v in values) {
    if (v == 7) {
        break
    };
    if (v %% 2 == 0) {
        next
    };
    total <- total + v
}
