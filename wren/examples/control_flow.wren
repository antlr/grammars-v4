var sum = 0
var i = 0
while (i < 10) {
  if (i % 2 == 0) {
    sum = sum + i
  } else if (i == 7) {
    break
  } else {
    sum = sum - 1
  }
  i = i + 1
}

for (n in 1..5) {
  if (n == 3) continue
  System.print(n)
}

var list = [1, 2, 3]
for (item in list) {
  System.print(item)
}

var map = {"a": 1, "b": 2}
for (entry in map) {
  System.print(entry.key)
}

System.print(sum)

class Shape {
  foreign area
}

foreign class Point {
  construct new(x, y) {}
  foreign x
  foreign y
}
