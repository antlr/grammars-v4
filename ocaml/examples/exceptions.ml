exception Not_found_custom

exception Invalid_argument_custom of string

let safe_div a b =
  try
    if b = 0 then raise Not_found_custom else a / b
  with
  | Not_found_custom -> 0

let check x =
  if x < 0 then raise (Invalid_argument_custom "negative")
  else x
