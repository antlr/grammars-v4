let () =
  print_string "start";
  print_string "middle";
  print_string "end"

let compute x =
  let y = x + 1 in
  let z = y * 2 in
  z

let nested_let =
  let a = 1 in
  let b = let c = 2 in c + 1 in
  a + b
