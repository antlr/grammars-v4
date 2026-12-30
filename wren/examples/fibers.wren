var fiber = Fiber.new {
  System.print("start")
  var value = Fiber.yield("yielded")
  System.print("resumed with %(value)")
  return "done"
}

System.print(fiber.call())
System.print(fiber.call("hello"))
System.print(fiber.isDone)

var counter = Fiber.new {
  var i = 0
  while (true) {
    Fiber.yield(i)
    i = i + 1
  }
}

for (n in 0...3) {
  System.print(counter.call())
}
