let add a b = a + b

let square x = x * x

let compose f g x = f (g x)

let apply_twice f x = f (f x)

let add_one = fun x -> x + 1

let make_adder n = fun x -> x + n
