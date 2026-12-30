(module
  (memory 1)
  (data (i32.const 0) "café ü §")
  (data (i32.const 16) "a\"b 'c' \t\n\r\'\\")
  (data (i32.const 32) "\00\c3\a9 \u{1F_600}"))
