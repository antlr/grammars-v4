let max a b = if a > b then a else b

let min a b = if a < b then a else b

let sign n =
  if n > 0 then 1
  else if n < 0 then -1
  else 0

let abs_value n = if n < 0 then -n else n
