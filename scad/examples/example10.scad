// nested module/function recursion, strings, and member/index access
function fact(n) = n <= 1 ? 1 : n * fact(n - 1);

module label(text, pos) {
    translate(pos) linear_extrude(height = 1) text(text, size = 4);
}

p = [1, 2, 3];
x_component = p[0];
y_component = p.y;

label(str("n! = ", fact(5)), [0, 0, 0]);
