(module
  (func $double (param $x i32) (result i32)
    local.get $x
    i32.const 2
    i32.mul)
  (table (export "functions") funcref (elem $double))
  (memory (export "bytes") (data "abc\00"))
  (global (export "answer") i32 (i32.const 42))
  (func (export "double") (param i32) (result i32)
    local.get 0
    call $double))
