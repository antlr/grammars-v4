var pattern = /^[a-zA-Z0-9_]+$/gi;
var another = /\d+\.\d*/;

function isValidName(name) {
    return pattern.test(name);
}

var a = 5, b = 10, c;
c = a << 2 | b >> 1;
c = c & 0xFF;
c ^= 0x0F;

var isTrue = (a < b) && (b <= 10) || !(a === b);
var ternary = isTrue ? "yes" : "no";

void isValidName;
typeof c;
delete another;
