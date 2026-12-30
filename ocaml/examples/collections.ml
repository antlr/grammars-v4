let numbers = [ 1; 2; 3; 4; 5 ]

let pair = (1, "one")

let triple = (1, 2, 3)

let matrix = [ [ 1; 2 ]; [ 3; 4 ] ]

let rec sum lst =
  match lst with
  | [] -> 0
  | head :: tail -> head + sum tail

let concatenated = [ 1; 2 ] @ [ 3; 4 ]

let joined = "foo" ^ "bar"
