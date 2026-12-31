var obj = {
    a: 1,
    b: 2,
    c: 3
};

var key;
for (key in obj) {
    document.write(key + "=" + obj[key] + ";");
}

var arr = ["x", "y", "z"];
for (var idx in arr) {
    document.write(arr[idx]);
}

var str = "hello" + 'world' + "\t\n";
var hex = 0xFF;
var dec = 3.14e2;
