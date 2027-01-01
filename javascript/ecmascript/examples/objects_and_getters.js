var point = {
    x: 1,
    y: 2,
    get sum() {
        return this.x + this.y;
    },
    set sum(value) {
        this.x = value;
        this.y = 0;
    }
};

var list = [1, 2, 3, , 5];

function describe(obj) {
    return obj.x + "," + obj.y;
}

document.write(describe(point));
