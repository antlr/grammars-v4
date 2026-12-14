(module
  (memory $heap 1 2)
  (data (i32.const 0) "hello, wasm!\00")
  (func $read (param $address i32) (result i32)
    local.get $address
    i32.load offset=4 align=4)
  (func $write (param $address i32) (param $value i32)
    local.get $address
    local.get $value
    i32.store offset=4 align=4)
  (func $grow (param i32) (result i32)
    local.get 0
    memory.grow)
  (func $size (result i32)
    memory.size)
  (export "read" (func $read))
  (export "write" (func $write))
  (export "grow" (func $grow))
  (export "size" (func $size)))
