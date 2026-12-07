(module
  (type $numbers (array (mut i32)))
  (func $make (param i32) (result (ref $numbers))
    local.get 0
    array.new_default $numbers)
  (func $length (param (ref $numbers)) (result i32)
    local.get 0
    array.len))
