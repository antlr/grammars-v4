// for loop and if/else statements building up a union of children
union() {
    for (i = [0 : 4]) {
        if (i % 2 == 0) {
            translate([i * 10, 0, 0]) cube(5);
        } else {
            translate([i * 10, 0, 0]) sphere(3);
        }
    }
}
