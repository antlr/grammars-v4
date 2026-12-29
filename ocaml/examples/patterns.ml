let swap (a, b) = (b, a)

let rec zip l1 l2 =
  match (l1, l2) with
  | [], [] -> []
  | x :: xs, y :: ys -> (x, y) :: zip xs ys
  | _ -> []

let classify x =
  match x with
  | 0 | 1 -> "small"
  | n when n > 0 && n < 100 -> "medium"
  | _ -> "large"

let unwrap_as_named ((a, b) as pair) = a + b
