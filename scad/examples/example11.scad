// hull, minkowski, and intersection with multiple children, plus comments
intersection() {
    hull() {
        translate([0, 0, 0]) sphere(2);
        translate([10, 0, 0]) sphere(2);
    }
    minkowski() {
        cube([12, 4, 4], center = true);
        sphere(1);
    }
}

/*
 * block comment spanning
 * multiple lines
 */
echo("done");
