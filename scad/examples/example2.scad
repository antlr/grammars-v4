// transformations chained on a single child
translate([10, 0, 0])
    rotate([0, 0, 45])
        scale([1, 2, 1])
            cylinder(h = 15, r1 = 5, r2 = 2, center = false);
