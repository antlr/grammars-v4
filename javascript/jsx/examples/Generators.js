"use strict";

function* range(start, end) {
  let current = start;
  while (current < end) {
    yield current;
    current++;
  }
}

function* fibonacci() {
  let a = 0;
  let b = 1;
  for (;;) {
    yield a;
    const next = a + b;
    a = b;
    b = next;
  }
}

class Collection {
  constructor(items) {
    this.items = items;
  }

  *[Symbol.iterator]() {
    for (const item of this.items) {
      yield item;
    }
  }
}

for (const n of range(0, 5)) {
  console.log(n);
}
