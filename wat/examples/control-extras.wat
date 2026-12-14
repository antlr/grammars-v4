(module
  (func $branch (param $flag i32) (result i32)
    (local $answer i32)
    nop
    local.get $flag
    if (result i32)
      i32.const 10
    else
      i32.const 20
    end
    local.tee $answer
    drop
    block (result i32)
      local.get $answer
    end)
  (func $panic
    unreachable)
  (func $negate (param i64) (result i64)
    i64.const 0
    local.get 0
    i64.sub)
  (global $pi f64 (f64.const 3.14159))
  (export "branch" (func $branch))
  (export "pi" (global $pi)))
