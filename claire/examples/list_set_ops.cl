// List and set literals, construction functions, and comprehensions.
numbers :: list(1, 2, 3, 4, 5)
colors :: set("red", "green", "blue")
evens :: list { x in numbers | x mod 2 = 0 }
any_even? :: exists(x in numbers | x mod 2 = 0)
all_positive? :: forall(x in numbers | x > 0)
