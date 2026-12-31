function riskyDivide(a, b) {
    if (b === 0) {
        throw new Error("division by zero");
    }
    return a / b;
}

try {
    var result = riskyDivide(10, 0);
    document.write(result);
} catch (e) {
    document.write("caught: " + e);
} finally {
    document.write("done");
}

with (Math) {
    var area = PI * 4 * 4;
    document.write(area);
}
