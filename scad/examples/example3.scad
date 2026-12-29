// variables, a module definition, and multiple module calls
width = 10;
height = 20;
depth = 5;

module block(w, h, d = 1) {
    cube([w, h, d]);
}

block(width, height, depth);
block(w = width * 2, h = height, d = depth);
