(module
  (memory 1)
  (data "hello")
  (func $copy
    i32.const 0
    i32.const 1
    i32.const 4
    memory.copy)
  (func $fill
    i32.const 0
    i32.const 42
    i32.const 8
    memory.fill))
