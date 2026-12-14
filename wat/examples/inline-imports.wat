(module
  (func $host_sum (import "host" "sum") (param i32 i32) (result i32))
  (table $dispatch (import "host" "dispatch") 2 funcref)
  (memory $shared (import "host" "shared") 1 3)
  (global $origin (import "host" "origin") i32)
  (func (export "sum_plus_origin") (param i32 i32) (result i32)
    local.get 0
    local.get 1
    call $host_sum
    global.get $origin
    i32.add))
