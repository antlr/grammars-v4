(module $interfaces
  (type $binary (func (param i32 i32) (result i32)))
  (import "host" "log" (func $log (param i32)))
  (import "host" "memory" (memory 1 2))
  (import "host" "table" (table 1 funcref))
  (import "host" "seed" (global $seed i32))
  (global $counter (mut i32) (i32.const 0))
  (func $init
    global.get $seed
    global.set $counter)
  (start $init)
  (func $add (type $binary) (param i32 i32) (result i32)
    local.get 0
    local.get 1
    i32.add)
  (export "add" (func $add))
  (export "counter" (global $counter))
  (export "memory" (memory 0))
  (export "table" (table 0)))
