// let expressions, the ternary operator, and special variables
module wheel(r) {
    n = $fn > 0 ? $fn : 32;
    let (a = r * 2, b = r / 2)
        cylinder(h = a, r1 = a, r2 = b, $fa = 2, $fs = 0.5);
}

wheel(10);
