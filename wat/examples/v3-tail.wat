(module
  (func $callee (param i32) (result i32)
    local.get 0)
  (func $caller (param i32) (result i32)
    local.get 0
    return_call $callee))
