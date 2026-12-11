(module
  (memory $left 1)
  (memory $right 1)
  (func $load (param i32) (result i32)
    local.get 0
    i32.load $right offset=4 align=4)
  (func $size (result i32)
    memory.size $right))
