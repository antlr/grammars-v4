function makeCounter() {
    var count = 0;
    return function () {
        count++;
        return count;
    };
}

var counter = makeCounter();
document.write(counter());
document.write(counter());

var add = function add(x, y) {
    return x + y;
};

(function () {
    var secret = 42;
    document.write(secret);
})();

new Array(1, 2, 3);
new Date();
