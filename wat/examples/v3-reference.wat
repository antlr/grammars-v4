(module
  (table 2 externref)
  (func $put (param externref)
    i32.const 0
    local.get 0
    table.set 0)
  (func $get (result externref)
    i32.const 0
    table.get 0)
  (func $empty (result externref)
    ref.null extern))
