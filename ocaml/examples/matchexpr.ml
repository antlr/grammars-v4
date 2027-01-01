let describe n =
  match n with
  | 0 -> "zero"
  | 1 -> "one"
  | _ when n < 0 -> "negative"
  | _ -> "many"

let rec length lst =
  match lst with
  | [] -> 0
  | _ :: rest -> 1 + length rest

let first_or_default default opt =
  match opt with
  | Some x -> x
  | None -> default
