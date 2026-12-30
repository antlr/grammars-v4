(module
  (memory $source i64 1)
  (memory $target i64 1)
  (func $copy
    i64.const 0
    i64.const 0
    i64.const 16
    memory.copy $target $source))
