(module
  (table 1 funcref)
  (func $identity (param i32) (result i32)
    local.get 0)
  (elem (i32.const 0) $identity)
  (func $call_flat (param i32) (result i32)
    local.get 0
    i32.const 0
    call_indirect (param i32) (result i32))
  (func $call_folded (param i32) (result i32)
    (call_indirect (param i32) (result i32)
      (local.get 0) (i32.const 0)))
  (export "call_flat" (func $call_flat))
  (export "call_folded" (func $call_folded)))
