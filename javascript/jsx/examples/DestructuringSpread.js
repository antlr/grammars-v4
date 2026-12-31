const point = { x: 1, y: 2, z: 3 };
const { x, y, ...rest } = point;

const numbers = [1, 2, 3, 4, 5];
const [first, second, ...others] = numbers;

function sum(...args) {
  return args.reduce((acc, n) => acc + n, 0);
}

const merged = { ...point, w: 4 };
const combined = [...numbers, 6, 7];

const config = {
  host: 'localhost',
  port: 8080
};

function connect({ host, port = 80 } = {}) {
  return `${host}:${port}`;
}

console.log(sum(...numbers), connect(config));
