(module
  (type $pair (struct (field i32) (field (mut i32))))
  (func $make (param i32 i32) (result (ref $pair))
    local.get 0
    local.get 1
    struct.new $pair)
  (func $first (param (ref $pair)) (result i32)
    local.get 0
    struct.get $pair 0))
