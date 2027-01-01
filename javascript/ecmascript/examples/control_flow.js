function classify(n) {
    var result;
    switch (n % 3) {
        case 0:
            result = "fizz";
            break;
        case 1:
            result = "one";
            break;
        default:
            result = "other";
    }
    return result;
}

var i = 0;
while (i < 10) {
    if (i % 2 === 0) {
        document.write(i + " is even\n");
    } else {
        document.write(i + " is odd\n");
    }
    i++;
}

do {
    i--;
} while (i > 0);

outer:
for (var j = 0; j < 5; j++) {
    for (var k = 0; k < 5; k++) {
        if (k === 3) {
            continue outer;
        }
        if (j === 4) {
            break outer;
        }
    }
}
