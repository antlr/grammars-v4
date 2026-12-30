(module
  (tag $error (param i32))
  (func $fail (param i32)
    local.get 0
    throw $error))
