(module
  (type $unary (func (param i32) (result i32)))
  (table 2 funcref)
  (func $inc (type $unary) (param i32) (result i32)
    local.get 0
    i32.const 1
    i32.add)
  (func $dec (type $unary) (param i32) (result i32)
    local.get 0
    i32.const 1
    i32.sub)
  (elem (i32.const 0) $inc $dec)
  (func $apply (param $value i32) (param $selector i32) (result i32)
    local.get $value
    local.get $selector
    call_indirect (type $unary))
  (export "apply" (func $apply)))
